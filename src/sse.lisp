(defpackage #:shiso/sse
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  (:shadow #:stream)
  (:export
   ;; Wire format
   #:format-event
   #:format-comment
   #:sse-response
   ;; Streams
   #:stream
   #:with-stream
   #:open-stream
   #:send-event
   #:send-raw
   #:send-comment
   #:close-stream
   #:stream-open-p
   #:stream-encoding
   #:wait-until-closed
   #:attach-writer
   ;; Topics
   #:broker
   #:make-broker
   #:*broker*
   #:subscribe
   #:subscribe-stream
   #:publish
   #:publish-event
   #:unsubscribe
   #:subscriber-count
   #:stream-count
   #:close-all-streams
   #:ping-all-streams
   ;; Hooks for later files
   #:capture-special
   #:register-encoder
   #:negotiate-encoding
   #:*encoding-preference*
   #:*env-function*))

(in-package #:shiso/sse)

;;;; Server-sent events: the wire format, streams on Hunchentoot and Woo, and
;;;; a broker that sends one event to every stream that subscribed to a
;;;; topic. Live reload, shiso/datastar and shiso/htmx all build on it.
;;;;
;;;; A stream queues what it sends. Who writes the queue to the socket
;;;; depends on the server:
;;;;
;;;; - Hunchentoot serves each request on a thread of its own. That thread
;;;;   waits, and writes what other threads queue (:HELD).
;;;; - Woo's sockets belong to an event loop. A stream hands its queue to the
;;;;   loop, which writes it without blocking (:ASYNC). This needs the
;;;;   cross-thread dispatch in Shiso's vendored Woo.
;;;; - With no socket in the request, as in tests, a send writes at once
;;;;   (:DIRECT).

;;; Settings and hooks

(defun setting-or (name default)
  "The value of setting NAME, or DEFAULT when settings aren't loaded."
  (handler-case (let ((value (settei:setting name)))
                  (if (null value) default value))
    (error () default)))

(defparameter *max-buffered-bytes* (* 1024 1024)
  "On Woo, the most bytes a stream may have waiting in its socket's buffer.
A stream over it belongs to a client that doesn't read fast enough, and is
closed.")

(defvar *env-function* nil
  "A function of no arguments that returns the current request's Clack env,
or NIL. Set by a later file, which knows SHISO:*REQUEST*.")

(defvar *captured-specials* '()
  "Special variables whose values a stream's body sees. A streaming response
runs after the request has returned, so their bindings are gone by then.")

(defun capture-special (symbol)
  "Have the body of each stream see SYMBOL's value from the request that
opened it."
  (pushnew symbol *captured-specials*)
  symbol)

(defun current-env ()
  (and *env-function* (funcall *env-function*)))

;;; Wire format

(defun split-lines (string)
  "STRING's lines, split at CRLF, LF and CR."
  (let ((lines '()) (start 0) (n (length string)))
    (loop for i from 0 below n
          for char = (char string i)
          do (cond ((char= char #\Linefeed)
                    (push (subseq string start i) lines)
                    (setf start (1+ i)))
                   ((char= char #\Return)
                    (push (subseq string start i) lines)
                    (when (and (< (1+ i) n) (char= (char string (1+ i)) #\Linefeed))
                      (incf i))
                    (setf start (1+ i)))))
    (push (subseq string start) lines)
    (nreverse lines)))

(defun single-line (value field)
  "VALUE as a string for FIELD, which may not hold a line break: one would
start a field or event of the client's choosing."
  (let ((string (princ-to-string value)))
    (when (find-if (lambda (char) (member char '(#\Linefeed #\Return #\Nul))) string)
      (error "An SSE ~A may not contain a line break or NUL: ~S" field string))
    string))

(defun format-event (&key data event id retry)
  "One server-sent event as a string. DATA becomes one data: line for each of
its lines, split at CRLF, LF and CR. EVENT names the event, ID sets the
client's last event ID, and RETRY is the reconnection delay in milliseconds.
EVENT and ID may not hold line breaks. A blank line ends the event."
  (with-output-to-string (out)
    (when event
      (format out "event: ~A~%" (single-line event "event")))
    (when id
      (format out "id: ~A~%" (single-line id "id")))
    (when retry
      (check-type retry (integer 0))
      (format out "retry: ~D~%" retry))
    (when data
      (dolist (line (split-lines (if (stringp data) data (princ-to-string data))))
        (format out "data: ~A~%" line)))
    (terpri out)))

(defun format-comment (text)
  "A comment line, which clients ignore: \": TEXT\". It keeps a quiet stream
open through proxies."
  (with-output-to-string (out)
    (dolist (line (split-lines (princ-to-string text)))
      (format out ": ~A~%" line))
    (terpri out)))

;;; Content encoding

(defvar *encoders* '()
  "An alist of encoding keyword to (TOKEN . MAKER). TOKEN is its name in
Accept-Encoding, such as \"br\". MAKER is a function of the window bits that
returns two functions: one that encodes octets and returns octets to send,
and one that returns the octets that end the encoded stream.")

(defun register-encoder (encoding token maker)
  "Make ENCODING, a keyword, available to streams. TOKEN is its
Content-Encoding name. MAKER makes an encoder: see *ENCODERS*."
  (setf *encoders* (cons (list* encoding token maker)
                         (remove encoding *encoders* :key #'first)))
  encoding)

(defparameter *encoding-preference* '(:zstd :brotli)
  "The order in which :AUTO picks an encoding that the client accepts.")

(defun accepted-encodings (env)
  "The Content-Encoding tokens ENV's Accept-Encoding accepts, lowercase,
without those it gives q=0."
  (let ((header (internal:env-header env "accept-encoding")))
    (when header
      (loop for part in (cl-ppcre:split "\\s*,\\s*" (string-downcase header))
            for pieces = (cl-ppcre:split "\\s*;\\s*" part)
            for token = (string-trim " " (first pieces))
            for q = (loop for p in (rest pieces)
                          when (and (> (length p) 2) (string= "q=" p :end2 2))
                            return (string-trim " " (subseq p 2)))
            unless (and q (every (lambda (c) (member c '(#\0 #\.))) q))
              collect token))))

(defun negotiate-encoding (env requested)
  "The encoding keyword to use for ENV, or NIL. REQUESTED is :AUTO (the
setting :sse/compression decides), :OFF or NIL (none), or an encoding such as
:ZSTD or :BROTLI. An encoding is used only when the client accepts it and it
is registered."
  (let* ((requested (if (eq requested :auto)
                        (setting-or :sse/compression :off)
                        requested))
         (accepted (and env (accepted-encodings env))))
    (flet ((usable (encoding)
             (let ((entry (assoc encoding *encoders*)))
               (and entry (member (second entry) accepted :test #'string=) encoding))))
      (case requested
        ((nil :off) nil)
        (:auto (some #'usable *encoding-preference*))
        (t (usable requested))))))

(defun encoding-token (encoding)
  (second (assoc encoding *encoders*)))

(defun make-encoder (encoding)
  "An encoder for ENCODING, as (ENCODE . FINISH), or NIL."
  (let ((entry (assoc encoding *encoders*)))
    (when entry
      (multiple-value-bind (encode finish)
          (funcall (cddr entry) (setting-or :sse/compression-window-bits 15))
        (cons encode finish)))))

;;; Headers

(defun stream-headers (encoding extra)
  "The headers of a stream of events: EXTRA, a plist, first, so that it
wins."
  (let ((headers (copy-list extra)))
    (flet ((default (name value)
             (unless (getf headers name)
               (setf headers (append headers (list name value))))))
      (default :content-type "text/event-stream; charset=utf-8")
      (default :cache-control "no-cache")
      (default :x-accel-buffering "no")
      (when encoding
        (setf (getf headers :content-encoding) (encoding-token encoding))
        (setf (getf headers :vary)
              (let ((vary (getf headers :vary)))
                (if (and vary (not (search "accept-encoding" (string-downcase vary))))
                    (format nil "~A, Accept-Encoding" vary)
                    (or vary "Accept-Encoding"))))))
    headers))

(defun events-string (events)
  (if (stringp events)
      events
      (format nil "~{~A~}" events)))

(defvar *one-shot-compressor* nil
  "A function of ENV and a string that returns (values body encoding) for a
one-shot response: octets and the encoding keyword, or the string and NIL.
Set by the compression file.")

(defun sse-response (events &key (code 200) headers (compression :auto))
  "A whole response of server-sent events: EVENTS, a string or a list of
strings from FORMAT-EVENT. The client reads them, then the response ends.
Hunchentoot, Woo and the test client all serve it like any other response."
  (let ((body (events-string events))
        (encoding nil))
    (when *one-shot-compressor*
      (multiple-value-setq (body encoding)
        (funcall *one-shot-compressor* (current-env) body compression)))
    (list code
          (stream-headers encoding headers)
          (if (stringp body) (list body) body))))

;;; Brokers

(defstruct (broker (:constructor make-broker (&optional name)))
  "Topics and the streams subscribed to each. Use the default, *BROKER*, or
make one of your own, for tests."
  name
  (lock (bt2:make-lock :name "Shiso SSE broker"))
  (topics (make-hash-table :test 'equal)))

(defvar *broker* (make-broker "default")
  "The broker that SUBSCRIBE and PUBLISH use unless you pass another.")

;;; Streams

(defstruct (stream (:constructor %make-stream)
                   (:copier nil)
                   (:predicate stream-p))
  "One open stream of events to one client."
  writer
  (mode :direct :type (member :direct :held :async))
  socket
  owner
  (lock (bt2:make-lock :name "Shiso SSE stream"))
  (wake (bt2:make-condition-variable :name "Shiso SSE stream"))
  ;; What waits to be written, newest first: strings or octets, and
  ;; (:CLOSE . final-chunk) last.
  (outbox '())
  (outbox-length 0 :type fixnum)
  (drain-scheduled nil)
  (state :open :type (member :open :closing :closed))
  encoding
  encoder
  (topics '())
  broker
  (on-close '())
  (max-queued 64 :type fixnum))

(defun stream-open-p (stream)
  "True while STREAM accepts events."
  (eq (stream-state stream) :open))

;;; Every open stream, for heartbeats and for SHISO:STOP

(defvar *streams* '())
(defvar *streams-lock* (bt2:make-lock :name "Shiso SSE streams"))
(defvar *heartbeat-thread* nil)

(defun register-stream (stream)
  (bt2:with-lock-held (*streams-lock*)
    (push stream *streams*)
    (unless (and *heartbeat-thread* (bt2:thread-alive-p *heartbeat-thread*))
      (setf *heartbeat-thread*
            (bt2:make-thread #'heartbeat-loop :name "Shiso SSE heartbeat"))))
  stream)

(defun forget-stream (stream)
  (bt2:with-lock-held (*streams-lock*)
    (setf *streams* (delete stream *streams*))))

(defun open-streams ()
  (bt2:with-lock-held (*streams-lock*)
    (copy-list *streams*)))

(defun ping-all-streams ()
  "Send a comment to every open stream. A stream whose client has gone fails,
and closes. Return how many streams were pinged."
  (let ((ping (format-comment "ping")))
    (count-if (lambda (stream) (send-raw stream ping)) (open-streams))))

(defun heartbeat-loop ()
  "Ping every stream each :sse/ping-seconds, until no stream is open."
  (loop
    (sleep (setting-or :sse/ping-seconds 15))
    (bt2:with-lock-held (*streams-lock*)
      (when (null *streams*)
        (setf *heartbeat-thread* nil)
        (return)))
    (ignore-errors (ping-all-streams))))

;;; Writing

(defun to-chunk (stream text)
  "TEXT as the stream writes it: octets when STREAM encodes, else TEXT.
Called with STREAM's lock held: the encoder keeps state between events."
  (let ((encoder (stream-encoder stream)))
    (if encoder
        (funcall (car encoder) (trivial-utf-8:string-to-utf-8-bytes text))
        text)))

(defun close-chunk-p (chunk)
  (and (consp chunk) (eq (car chunk) :close)))

(defun write-chunk (stream chunk)
  "Write CHUNK through STREAM's writer. True when written; NIL, with STREAM
finished, when the client has gone or the chunk ended the stream."
  (handler-case
      (if (close-chunk-p chunk)
          (progn
            (funcall (stream-writer stream) (or (cdr chunk) "") :close t)
            (finish-stream stream)
            nil)
          (progn
            (funcall (stream-writer stream) chunk)
            t))
    (error ()
      (finish-stream stream :broken t)
      nil)))

(defun take-outbox (stream)
  "STREAM's queued chunks, oldest first, now taken. Hold the lock."
  (prog1 (nreverse (stream-outbox stream))
    (setf (stream-outbox stream) '()
          (stream-outbox-length stream) 0)))

(defun write-chunks (stream chunks)
  (dolist (chunk chunks)
    (unless (write-chunk stream chunk)
      (return))))

(defun drain-async (stream)
  "On Woo's event loop: write what STREAM queued."
  (let ((chunks (bt2:with-lock-held ((stream-lock stream))
                  (setf (stream-drain-scheduled stream) nil)
                  (take-outbox stream)))
        (socket (stream-socket stream)))
    (write-chunks stream chunks)
    (when (and (stream-open-p stream)
               (> (woo-buffered-bytes socket) *max-buffered-bytes*))
      (evict stream))))

(defun schedule-async-drain (stream)
  (unless (woo-call-in-socket-loop (stream-socket stream)
                                   (lambda () (drain-async stream)))
    ;; The loop has stopped: the socket is going with it.
    (finish-stream stream :broken t)))

(defun enqueue (stream text &key close)
  "Queue TEXT for STREAM, or, with CLOSE, the end of the stream. Return true
when queued; NIL when STREAM is closed, or now evicted for falling behind."
  (let ((schedule nil) (direct-chunks nil) (overflow nil) (drain-here nil))
    (bt2:with-lock-held ((stream-lock stream))
      (cond
        ((not (eq (stream-state stream) :open))
         (return-from enqueue nil))
        ((and (not close)
              (not (eq (stream-mode stream) :direct))
              (>= (stream-outbox-length stream) (stream-max-queued stream)))
         (setf overflow t))
        (t
         (let ((chunk (if close
                          (cons :close (let ((encoder (stream-encoder stream)))
                                         (and encoder (funcall (cdr encoder)))))
                          (to-chunk stream text))))
           (when close
             (setf (stream-state stream) :closing))
           (ecase (stream-mode stream)
             (:direct
              ;; No other writer: write in order, under the lock.
              (setf direct-chunks (list chunk)))
             (:held
              (push chunk (stream-outbox stream))
              (incf (stream-outbox-length stream))
              (if (eq (bt2:current-thread) (stream-owner stream))
                  (setf drain-here t)
                  (bt2:condition-notify (stream-wake stream))))
             (:async
              (push chunk (stream-outbox stream))
              (incf (stream-outbox-length stream))
              (unless (stream-drain-scheduled stream)
                (setf (stream-drain-scheduled stream) t
                      schedule t))))
           (when direct-chunks
             (handler-case
                 (if close
                     (funcall (stream-writer stream) (or (cdr chunk) "") :close t)
                     (funcall (stream-writer stream) chunk))
               (error ()
                 (setf overflow :broken))))))))
    (cond
      ((eq overflow :broken)
       (finish-stream stream :broken t)
       nil)
      (overflow
       (evict stream)
       nil)
      (t
       (when schedule
         (schedule-async-drain stream))
       (when drain-here
         ;; The stream's own thread, running its body: write now.
         (write-chunks stream (bt2:with-lock-held ((stream-lock stream))
                                (take-outbox stream))))
       (when (and close (eq (stream-mode stream) :direct))
         (finish-stream stream))
       t))))

(defun evict (stream)
  "Close STREAM, whose client reads too slowly."
  (internal:write-log (format nil "~&[~a] SSE Closed a stream whose client fell behind.~%"
                              (internal:format-utc-timestamp)))
  (finish-stream stream :broken t)
  (when (and (eq (stream-mode stream) :async) (stream-socket stream))
    (ignore-errors (clack.socket:close-socket (stream-socket stream)))))

(defun finish-stream (stream &key broken)
  "Mark STREAM closed, forget it, and run its close callbacks once. Call it
once the stream is done: its end written, or, with BROKEN, its client gone,
so that what it still queued is dropped."
  (let ((callbacks nil) (finished nil))
    (bt2:with-lock-held ((stream-lock stream))
      (unless (eq (stream-state stream) :closed)
        (setf (stream-state stream) :closed
              finished t)
        (when broken
          (setf (stream-outbox stream) '()
                (stream-outbox-length stream) 0))
        (setf callbacks (stream-on-close stream)
              (stream-on-close stream) '()))
      (bt2:condition-broadcast (stream-wake stream)))
    (when finished
      (forget-stream stream)
      (remove-from-topics stream)
      (dolist (callback (reverse callbacks))
        (handler-case (funcall callback stream)
          (error (e)
            (internal:write-log (format nil "~&[~a] SSE A stream's close callback failed: ~a~%"
                                        (internal:format-utc-timestamp) e))))))))

(defun send-raw (stream text)
  "Send TEXT, already in the wire format, on STREAM. Return true when it was
queued or written, NIL when STREAM is closed."
  (enqueue stream text))

(defun send-event (stream &key data event id retry)
  "Send one event on STREAM. The arguments are FORMAT-EVENT's."
  (send-raw stream (format-event :data data :event event :id id :retry retry)))

(defun send-comment (stream text)
  "Send a comment on STREAM."
  (send-raw stream (format-comment text)))

(defun close-stream (stream)
  "End STREAM: write what it queued, then end the response. Return true when
STREAM was open."
  (enqueue stream nil :close t))

;;; Serving a stream

(defun serve-held (stream)
  "Hold this thread, the stream's own on Hunchentoot, and write what other
threads queue, until STREAM closes."
  (loop
    (let ((chunks (bt2:with-lock-held ((stream-lock stream))
                    (loop while (and (null (stream-outbox stream))
                                     (eq (stream-state stream) :open))
                          do (bt2:condition-wait (stream-wake stream) (stream-lock stream)
                                                 :timeout (setting-or :sse/ping-seconds 15)))
                    (take-outbox stream))))
      (write-chunks stream chunks)
      (when (eq (stream-state stream) :closed)
        (return)))))

(defun wait-until-closed (stream &optional timeout)
  "Wait until STREAM is closed, or TIMEOUT seconds. True when it is closed."
  (let ((deadline (and timeout (+ (get-internal-real-time)
                                  (* timeout internal-time-units-per-second)))))
    (bt2:with-lock-held ((stream-lock stream))
      (loop until (eq (stream-state stream) :closed)
            do (let ((left (and deadline
                                (/ (- deadline (get-internal-real-time))
                                   internal-time-units-per-second))))
                 (when (and left (<= left 0))
                   (return))
                 (bt2:condition-wait (stream-wake stream) (stream-lock stream)
                                     :timeout (if left (min left 1) 1))))
      (eq (stream-state stream) :closed))))

;;; Woo, through its cross-thread dispatch

(defun woo-function (name)
  (let ((symbol (and (find-package "WOO.EV") (find-symbol name "WOO.EV"))))
    (and symbol (fboundp symbol) (symbol-function symbol))))

(defun woo-dispatch-p ()
  "True when the loaded Woo can take writes from other threads: Shiso's
vendored Woo, or a Woo with the same patch."
  (and (woo-function "CALL-IN-SOCKET-LOOP") (woo-function "SOCKET-CLOSE-CB") t))

(defun woo-call-in-socket-loop (socket fn)
  (funcall (woo-function "CALL-IN-SOCKET-LOOP") socket fn))

(defun woo-buffered-bytes (socket)
  (let ((fn (woo-function "SOCKET-BUFFERED-BYTES")))
    (if fn (funcall fn socket) 0)))

(defun woo-on-close (socket fn)
  "Have Woo call FN when SOCKET closes, after any callback set already."
  (let* ((symbol (find-symbol "SOCKET-CLOSE-CB" "WOO.EV"))
         (previous (funcall symbol socket)))
    (funcall (fdefinition (list 'setf symbol))
             (lambda (s)
               ;; Woo's own callback deletes a request body's temporary
               ;; file, so it runs even when FN fails.
               (unwind-protect (funcall fn)
                 (when previous (funcall previous s))))
             socket)))

(defun woo-socket-open-p (socket)
  (let ((fn (woo-function "SOCKET-OPEN-P")))
    (or (null fn) (funcall fn socket))))

(defun woo-socket-p (io)
  (let ((class (and (find-package "WOO.EV.SOCKET")
                    (find-class (find-symbol "SOCKET" "WOO.EV.SOCKET") nil))))
    (and class (typep io class))))

(defun io-mode (io)
  ":DIRECT without a socket, :HELD for a blocking one such as Hunchentoot's,
:ASYNC for Woo's, and :UNSUPPORTED for another server's asynchronous one."
  (cond ((null io) :direct)
        ((not (clack.socket:socket-async-p io)) :held)
        ((and (woo-socket-p io) (woo-dispatch-p)) :async)
        (t :unsupported)))

;;; Opening a stream

(defun capture-specials ()
  (loop for symbol in *captured-specials*
        when (boundp symbol)
          collect symbol into symbols
          and collect (symbol-value symbol) into values
        finally (return (values symbols values))))

(defun make-stream-for (writer mode io encoding broker)
  (%make-stream :writer writer
                :mode mode
                :socket (and (eq mode :async) io)
                :owner (and (eq mode :held) (bt2:current-thread))
                :encoding encoding
                :encoder (and encoding (make-encoder encoding))
                :broker broker
                :max-queued (setting-or :sse/max-queued-events 64)))

(defun open-stream (fn &key headers (compression :auto) on-close env broker)
  "The response that opens a stream: a function of Clack's responder. It
sends the headers, then calls FN with the new stream. ON-CLOSE, when given,
is called with the stream once it closes, for any reason.

On Hunchentoot the response holds its thread until the stream closes. On Woo
it returns at once and never blocks the event loop, so FN must return
quickly there: run a long-lived producer in a thread of its own, or publish
to a topic. ENV defaults to the current request's."
  (let* ((env (or env (current-env)))
         (io (and env (getf env :clack.io)))
         (mode (io-mode io))
         (encoding (negotiate-encoding env compression))
         (broker (or broker *broker*)))
    (multiple-value-bind (symbols values) (capture-specials)
      (if (eq mode :unsupported)
          (progn
            (internal:write-log
             (format nil "~&[~a] SSE This Woo can't stream events: use Shiso's vendored Woo.~%"
                     (internal:format-utc-timestamp)))
            ;; 204 tells EventSource not to retry.
            (list 204 '() '()))
          (lambda (responder)
            (let* ((writer (funcall responder (list 200 (stream-headers encoding headers))))
                   (stream (make-stream-for writer mode io encoding broker)))
              (when on-close
                (push on-close (stream-on-close stream)))
              (register-stream stream)
              (when (eq mode :async)
                (woo-on-close io (lambda () (finish-stream stream :broken t)))
                ;; A socket that closed while the headers went out never calls
                ;; the callback set after it closed.
                (unless (woo-socket-open-p io)
                  (finish-stream stream :broken t)))
              (progv symbols values
                (handler-case (funcall fn stream)
                  (error (e)
                    (internal:write-log
                     (format nil "~&[~a] SSE A stream's body failed: ~a~%"
                             (internal:format-utc-timestamp) e))
                    (close-stream stream))))
              (when (eq mode :held)
                (serve-held stream))
              stream))))))

(defmacro with-stream ((var &key headers (compression :auto) on-close env broker)
                       &body body)
  "Return a response that opens a stream of events, and runs BODY with VAR
bound to it. Use SEND-EVENT, SEND-RAW, SEND-COMMENT and CLOSE-STREAM on it.
The stream stays open after BODY returns, until you close it, the client
goes, or the server stops.

BODY runs after the controller returns. It sees the request's
SHISO:*REQUEST* and locale, but a POST, PUT, PATCH or DELETE has already
committed its database transaction by then."
  `(open-stream (lambda (,var) (declare (ignorable ,var)) ,@body)
                :headers ,headers :compression ,compression :on-close ,on-close
                :env ,env :broker ,broker))

(defun attach-writer (writer &key topics broker)
  "Make a stream that writes through WRITER, a Clack writer, at once, and
subscribe it to TOPICS. For tests and tools: a request's stream comes from
OPEN-STREAM."
  (let ((stream (make-stream-for writer :direct nil nil (or broker *broker*))))
    (register-stream stream)
    (dolist (topic topics)
      (subscribe-stream stream topic))
    stream))

;;; Topics

(defun subscribe-stream (stream topic)
  "Subscribe STREAM to TOPIC, any value EQUAL compares, such as \"news\" or
(:board 7). Return STREAM, or NIL when STREAM is closed: a closed stream
joins no topic."
  (let ((broker (stream-broker stream)))
    ;; The broker's lock, then the stream's, as FINISH-STREAM takes them: a
    ;; stream that closes after this check leaves the topic again.
    (bt2:with-lock-held ((broker-lock broker))
      (bt2:with-lock-held ((stream-lock stream))
        (unless (eq (stream-state stream) :open)
          (return-from subscribe-stream nil))
        (pushnew topic (stream-topics stream) :test #'equal))
      (pushnew stream (gethash topic (broker-topics broker)))))
  stream)

(defun unsubscribe (stream &optional (topic nil topic-p))
  "Stop sending TOPIC's events to STREAM, or every topic's without TOPIC.
STREAM stays open."
  (let ((broker (stream-broker stream)))
    (bt2:with-lock-held ((broker-lock broker))
      (let ((topics (if topic-p
                        (list topic)
                        (bt2:with-lock-held ((stream-lock stream))
                          (copy-list (stream-topics stream))))))
        (dolist (topic topics)
          (let ((left (remove stream (gethash topic (broker-topics broker)))))
            (if left
                (setf (gethash topic (broker-topics broker)) left)
                (remhash topic (broker-topics broker)))))
        (bt2:with-lock-held ((stream-lock stream))
          (setf (stream-topics stream)
                (set-difference (stream-topics stream) topics :test #'equal))))))
  stream)

(defun remove-from-topics (stream)
  (when (stream-broker stream)
    (unsubscribe stream)))

(defun subscribe (topic &key headers (compression :auto) on-connect on-disconnect
                             initial-events broker env)
  "Return a response that opens a stream subscribed to TOPIC. It first sends
INITIAL-EVENTS, a list of strings in the wire format, then calls ON-CONNECT
with the stream. Every PUBLISH to TOPIC reaches it. ON-DISCONNECT is called
with the stream once it closes."
  (open-stream (lambda (stream)
                 (subscribe-stream stream topic)
                 (dolist (event initial-events)
                   (send-raw stream event))
                 (when on-connect
                   (funcall on-connect stream)))
               :headers headers :compression compression :on-close on-disconnect
               :env env :broker broker))

(defun topic-streams (topic broker)
  (bt2:with-lock-held ((broker-lock broker))
    (copy-list (gethash topic (broker-topics broker)))))

(defun publish (topic payload &key broker)
  "Send PAYLOAD, a string in the wire format, such as FORMAT-EVENT returns,
to every stream subscribed to TOPIC. Return how many streams took it."
  (count-if (lambda (stream) (send-raw stream payload))
            (topic-streams topic (or broker *broker*))))

(defun publish-event (topic &key data event id retry broker)
  "Send one event to every stream subscribed to TOPIC. The other arguments
are FORMAT-EVENT's. Return how many streams took it."
  (publish topic (format-event :data data :event event :id id :retry retry)
           :broker broker))

(defun subscriber-count (topic &key broker)
  "How many open streams are subscribed to TOPIC."
  (length (topic-streams topic (or broker *broker*))))

(defun stream-count (&key broker)
  "How many streams are open: those of BROKER, or every one."
  (let ((streams (open-streams)))
    (if broker
        (count broker streams :key #'stream-broker)
        (length streams))))

(defun close-all-streams (&key broker)
  "Close every open stream of BROKER, or every open stream at all. SHISO:STOP
calls it: a Hunchentoot server can't stop while a thread serves a stream.
Return how many streams were closed."
  (let ((streams (remove-if-not (lambda (stream)
                                  (or (null broker) (eq broker (stream-broker stream))))
                                (open-streams))))
    (dolist (stream streams)
      (unless (close-stream stream)
        (finish-stream stream :broken t)))
    (length streams)))
