(defpackage #:shiso/t/sse
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:sse #:shiso/sse)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/sse)

;;; Server-sent events: the wire format, streams, topics, and streams served
;;; by real Hunchentoot and Woo servers.

;;; Helpers -------------------------------------------------------------------

(defmacro with-broker ((var) &body body)
  "Run BODY with VAR bound to a fresh broker, and close its streams after."
  `(let ((,var (sse:make-broker "test")))
     (unwind-protect (progn ,@body)
       (sse:close-all-streams :broker ,var))))

(defun recording-writer ()
  "A Clack writer and a function that returns what it was given, oldest
first. :CLOSED stands for a close."
  (let* ((log '())
         (lock (bt2:make-lock))
         (writer (lambda (text &key close)
                   (bt2:with-lock-held (lock)
                     (push text log)
                     (when close (push :closed log))))))
    (values writer (lambda () (bt2:with-lock-held (lock) (reverse log))))))

(defun broken-writer ()
  (lambda (text &key close)
    (declare (ignore text close))
    (error "Broken pipe")))

(defun open-response (response &optional (writer (recording-writer)))
  "Call the streaming RESPONSE with a responder that hands back WRITER.
Return the head the responder was given and the stream."
  (let ((head nil))
    (let ((stream (funcall response (lambda (h) (setf head h) writer))))
      (values head stream))))

(defun env (&rest headers)
  (th:make-test-env "/events" :accept "text/event-stream" :headers headers))

;;; The wire format -----------------------------------------------------------

(define-test format-event-writes-each-field ()
  (assert-equal (format nil "event: tick~%id: 7~%retry: 2000~%data: hello~%~%")
                (sse:format-event :data "hello" :event "tick" :id 7 :retry 2000))
  (assert-equal (format nil "data: x~%~%") (sse:format-event :data "x"))
  (assert-equal (format nil "~%") (sse:format-event)))

(define-test format-event-splits-data-at-every-line-break ()
  (assert-equal (format nil "data: <ul>~%data:   <li>a</li>~%data: </ul>~%~%")
                (sse:format-event :data (format nil "<ul>~%  <li>a</li>~%</ul>")))
  (assert-equal (format nil "data: a~%data: b~%data: c~%data: ~%~%")
                (sse:format-event :data (format nil "a~C~Cb~Cc~C" #\Return #\Linefeed
                                                #\Return #\Linefeed))))

(define-test format-event-refuses-line-breaks-in-event-and-id ()
  (assert-error 'error (sse:format-event :event (format nil "tick~%data: forged")))
  (assert-error 'error (sse:format-event :id (format nil "1~Cevent: x" #\Return)))
  (assert-error 'error (sse:format-event :id (format nil "1~C" (code-char 0)))))

(define-test format-comment-is-a-comment-line ()
  (assert-equal (format nil ": ping~%~%") (sse:format-comment "ping"))
  (assert-equal (format nil ": a~%: b~%~%") (sse:format-comment (format nil "a~%b"))))

(define-test sse-response-is-a-whole-response ()
  (let ((response (sse:sse-response (list (sse:format-event :data "1")
                                          (sse:format-event :data "2"))
                                    :compression nil)))
    (assert-eql 200 (first response))
    (assert-equal "text/event-stream; charset=utf-8" (getf (second response) :content-type))
    (assert-equal "no-cache" (getf (second response) :cache-control))
    (assert-equal "no" (getf (second response) :x-accel-buffering))
    (assert-equal (format nil "data: 1~%~%data: 2~%~%") (th:response-body response))))

(define-test sse-response-headers-win ()
  (let ((response (sse:sse-response "" :code 201 :headers '(:cache-control "private")
                                       :compression nil)))
    (assert-eql 201 (first response))
    (assert-equal "private" (getf (second response) :cache-control))))

;;; Streams -------------------------------------------------------------------

(define-test with-stream-sends-headers-then-runs-its-body ()
  (with-broker (broker)
    (multiple-value-bind (writer log) (recording-writer)
      (multiple-value-bind (head stream)
          (open-response (sse:with-stream (s :env (env) :broker broker)
                           (sse:send-event s :data "hi" :event "greet")
                           (sse:send-comment s "note"))
                         writer)
        (assert-eql 200 (first head))
        (assert-equal "text/event-stream; charset=utf-8" (getf (second head) :content-type))
        (assert-true (sse:stream-open-p stream))
        (assert-equal (list (format nil "event: greet~%data: hi~%~%")
                            (format nil ": note~%~%"))
                      (funcall log))
        (assert-true (sse:close-stream stream))
        (assert-false (sse:stream-open-p stream))
        (assert-eql :closed (car (last (funcall log))))
        (assert-false (sse:send-raw stream "late") "a closed stream takes nothing")))))

(define-test a-stream-body-sees-the-request ()
  (with-broker (broker)
    (let* ((env (env))
           (seen nil)
           (response (th:with-request-env (env)
                       (sse:with-stream (s :broker broker)
                         (setf seen shiso:*request*)))))
      ;; The request has returned: its binding is gone.
      (assert-false shiso:*request*)
      (open-response response)
      (assert-true seen "the body sees the request that opened the stream"))))

(define-test a-failing-body-closes-the-stream ()
  (with-broker (broker)
    (multiple-value-bind (writer log) (recording-writer)
      (multiple-value-bind (head stream)
          (open-response (sse:with-stream (s :env (env) :broker broker)
                           (error "boom"))
                         writer)
        (declare (ignore head))
        (assert-false (sse:stream-open-p stream))
        (assert-equal '("" :closed) (funcall log))))))

(define-test on-close-runs-once-when-the-client-goes ()
  (with-broker (broker)
    (let ((closed 0))
      (multiple-value-bind (head stream)
          (open-response (sse:with-stream (s :env (env) :broker broker
                                             :on-close (lambda (stream)
                                                         (declare (ignore stream))
                                                         (incf closed))))
                         (broken-writer))
        (declare (ignore head))
        (assert-false (sse:send-event stream :data "x"))
        (assert-false (sse:send-event stream :data "y"))
        (assert-false (sse:stream-open-p stream))
        (assert-eql 1 closed)))))

;;; Topics --------------------------------------------------------------------

(define-test publish-reaches-every-subscriber ()
  (with-broker (broker)
    (multiple-value-bind (one one-log) (recording-writer)
      (multiple-value-bind (two two-log) (recording-writer)
        (open-response (sse:subscribe '(:board 1) :env (env) :broker broker) one)
        (open-response (sse:subscribe '(:board 1) :env (env) :broker broker) two)
        (open-response (sse:subscribe '(:board 2) :env (env) :broker broker))
        (assert-eql 2 (sse:subscriber-count '(:board 1) :broker broker))
        (assert-eql 2 (sse:publish-event '(:board 1) :data "moved" :event "card"
                                         :broker broker))
        (let ((event (format nil "event: card~%data: moved~%~%")))
          (assert-equal (list event) (funcall one-log))
          (assert-equal (list event) (funcall two-log)))
        (assert-eql 1 (sse:publish '(:board 2) (sse:format-event :data "x") :broker broker))
        (assert-eql 0 (sse:publish '(:board 3) (sse:format-event :data "x") :broker broker))))))

(define-test subscribe-sends-initial-events-then-calls-on-connect ()
  (with-broker (broker)
    (multiple-value-bind (writer log) (recording-writer)
      (let ((connected nil))
        (open-response (sse:subscribe "news" :env (env) :broker broker
                                             :initial-events (list (sse:format-event :data "first"))
                                             :on-connect (lambda (stream)
                                                           (setf connected stream)
                                                           (sse:send-comment stream "welcome")))
                       writer)
        (assert-true connected)
        (assert-equal (list (format nil "data: first~%~%") (format nil ": welcome~%~%"))
                      (funcall log))))))

(define-test unsubscribe-stops-a-topic-and-keeps-the-stream ()
  (with-broker (broker)
    (multiple-value-bind (head stream)
        (open-response (sse:subscribe "a" :env (env) :broker broker))
      (declare (ignore head))
      (sse:subscribe-stream stream "b")
      (assert-eql 1 (sse:subscriber-count "b" :broker broker))
      (sse:unsubscribe stream "a")
      (assert-eql 0 (sse:subscriber-count "a" :broker broker))
      (assert-eql 1 (sse:subscriber-count "b" :broker broker))
      (sse:unsubscribe stream)
      (assert-eql 0 (sse:subscriber-count "b" :broker broker))
      (assert-true (sse:stream-open-p stream)))))

(define-test a-closed-stream-leaves-its-topics ()
  (with-broker (broker)
    (let ((disconnected nil))
      (multiple-value-bind (head stream)
          (open-response (sse:subscribe "a" :env (env) :broker broker
                                            :on-disconnect (lambda (s) (setf disconnected s))))
        (declare (ignore head))
        (sse:close-stream stream)
        (assert-eql 0 (sse:subscriber-count "a" :broker broker))
        (assert-eq stream disconnected)))))

(define-test a-closed-stream-joins-no-topic ()
  (with-broker (broker)
    (multiple-value-bind (head stream)
        (open-response (sse:subscribe "a" :env (env) :broker broker))
      (declare (ignore head))
      (sse:close-stream stream)
      (assert-false (sse:subscribe-stream stream "b"))
      (assert-eql 0 (sse:subscriber-count "b" :broker broker))
      (assert-false (gethash "b" (sse::broker-topics broker)) "no dead entry is left"))))

(define-test a-slow-client-is-evicted ()
  ;; A stream that queues, as on Hunchentoot, whose thread is busy: once
  ;; :sse/max-queued-events wait, the next event closes it.
  (with-broker (broker)
    (shiso:with-settings (:sse/max-queued-events 3)
      (let* ((closed nil)
             (stream (sse::make-stream-for (recording-writer) :held nil nil broker)))
        (setf (sse::stream-owner stream) :another-thread)
        (push (lambda (s) (setf closed s)) (sse::stream-on-close stream))
        (sse::register-stream stream)
        (sse:subscribe-stream stream "busy")
        (let ((*error-output* (make-broadcast-stream)))
          (dotimes (i 3)
            (assert-eql 1 (sse:publish "busy" "x" :broker broker)))
          (assert-eql 0 (sse:publish "busy" "x" :broker broker) "the fourth is refused"))
        (assert-false (sse:stream-open-p stream))
        (assert-eq stream closed)
        (assert-eql 0 (sse:subscriber-count "busy" :broker broker))))))

(define-test close-all-streams-ends-each-stream ()
  (with-broker (broker)
    (multiple-value-bind (one one-log) (recording-writer)
      (open-response (sse:subscribe "a" :env (env) :broker broker) one)
      (open-response (sse:subscribe "b" :env (env) :broker broker) (broken-writer))
      (assert-eql 2 (sse:stream-count :broker broker))
      (assert-eql 2 (sse:close-all-streams :broker broker))
      (assert-equal '("" :closed) (funcall one-log))
      (assert-eql 0 (sse:stream-count :broker broker))
      (assert-eql 0 (sse:subscriber-count "a" :broker broker)))))

(define-test ping-reaches-every-open-stream ()
  (with-broker (broker)
    (multiple-value-bind (writer log) (recording-writer)
      (open-response (sse:subscribe "a" :env (env) :broker broker) writer)
      (sse:ping-all-streams)
      (assert-equal (list (format nil ": ping~%~%")) (funcall log)))))

(define-test the-settings-have-defaults ()
  (shiso:with-settings ()
    (assert-eql 15 (shiso:setting :sse/ping-seconds))
    (assert-eql 64 (shiso:setting :sse/max-queued-events))
    (assert-eql 15 (shiso:setting :sse/compression-window-bits))
    (assert-eql 256 (shiso:setting :sse/compression-min-bytes))
    (assert-true (member (shiso:setting :sse/compression) '(:auto :zstd :brotli :off)))))

;;; Content encoding ----------------------------------------------------------

(defun register-fake-encoder ()
  "An encoder that upcases, so that a test can see it ran."
  (sse:register-encoder :fake "fake"
                        (lambda (window-bits)
                          (declare (ignore window-bits))
                          (values (lambda (octets)
                                    (map '(vector (unsigned-byte 8))
                                         (lambda (b) (char-code (char-upcase (code-char b))))
                                         octets))
                                  (lambda () (map '(vector (unsigned-byte 8)) #'char-code "END"))))))

(define-test negotiate-encoding-honours-accept-encoding ()
  (register-fake-encoder)
  (unwind-protect
       (progn
         (assert-eq :fake (sse:negotiate-encoding (env "accept-encoding" "gzip, fake") :fake))
         (assert-false (sse:negotiate-encoding (env "accept-encoding" "gzip") :fake))
         (assert-false (sse:negotiate-encoding (env "accept-encoding" "fake;q=0") :fake))
         (assert-false (sse:negotiate-encoding (env "accept-encoding" "fake") nil))
         (assert-false (sse:negotiate-encoding (env "accept-encoding" "fake") :off))
         (let ((sse:*encoding-preference* '(:fake)))
           (shiso:with-settings (:sse/compression :auto)
             (assert-eq :fake (sse:negotiate-encoding (env "accept-encoding" "fake") :auto)
                        "AUTO reads the setting, here AUTO too"))
           (shiso:with-settings (:sse/compression :off)
             (assert-false (sse:negotiate-encoding (env "accept-encoding" "fake") :auto)
                           "AUTO reads the setting, here OFF"))))
    (setf sse::*encoders* (remove :fake sse::*encoders* :key #'first))))

(define-test an-encoded-stream-encodes-every-write ()
  (register-fake-encoder)
  (unwind-protect
       (with-broker (broker)
         (multiple-value-bind (writer log) (recording-writer)
           (multiple-value-bind (head stream)
               (open-response (sse:with-stream (s :env (env "accept-encoding" "fake")
                                                  :compression :fake :broker broker)
                                (sse:send-event s :data "hi"))
                              writer)
             (assert-equal "fake" (getf (second head) :content-encoding))
             (assert-equal "Accept-Encoding" (getf (second head) :vary))
             (sse:ping-all-streams)
             (sse:close-stream stream)
             (assert-equal (list (format nil "DATA: HI~%~%") (format nil ": PING~%~%") "END" :closed)
                           (mapcar (lambda (chunk)
                                     (if (vectorp chunk) (map 'string #'code-char chunk) chunk))
                                   (funcall log))
                           "the ping and the end go through the encoder too"))))
    (setf sse::*encoders* (remove :fake sse::*encoders* :key #'first))))

;;; Real servers ---------------------------------------------------------------

(defun random-port ()
  (+ 30000 (random 20000 (make-random-state t))))

(defun wait-for-port (port)
  (loop repeat 100
        do (handler-case
               (progn (usocket:socket-close (usocket:socket-connect "127.0.0.1" port))
                      (return t))
             (error () (sleep 0.05)))))

(defun call-with-server (function clackup-args)
  "Call FUNCTION with the port and broker of a server whose app subscribes
each request to the topic \"live\" of the broker."
  (let* ((port (random-port))
         (broker (sse:make-broker "live"))
         (handler (apply #'clack:clackup
                         (lambda (env)
                           (sse:subscribe "live" :env env :broker broker
                                                 :initial-events (list (sse:format-event :data "hello"))))
                         :port port :address "127.0.0.1" :silent t :debug nil
                         :use-default-middlewares nil
                         clackup-args)))
    (unwind-protect
         (progn (wait-for-port port)
                (funcall function port broker))
      (sse:close-all-streams :broker broker)
      (clack:stop handler))))

(defun connect (port)
  (let* ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket)))
    (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                         (format nil "GET /events HTTP/1.1~C~CHost: 127.0.0.1~C~C~C~C"
                                 #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed))
                    stream)
    (force-output stream)
    (cons socket (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))))

(defun read-until (client needle &key (timeout 5))
  "Read from CLIENT until it has read NEEDLE. True when it did within TIMEOUT
seconds."
  (destructuring-bind (socket . text) client
    (let ((stream (usocket:socket-stream socket))
          (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
      (loop
        (when (search needle text) (return t))
        (let ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
          (when (<= left 0) (return nil))
          (when (usocket:wait-for-input socket :timeout (min left 0.2) :ready-only t)
            (let ((byte (read-byte stream nil nil)))
              (unless byte (return (and (search needle text) t)))
              (vector-push-extend (code-char byte) text))))))))

(defun disconnect (client)
  (ignore-errors (usocket:socket-close (car client))))

(defun eventually (predicate &key (timeout 5) ping)
  "True once PREDICATE is, within TIMEOUT seconds. With PING, ping every
stream while waiting: Hunchentoot learns that a client has gone only when a
write fails."
  (loop repeat (* timeout 10)
        when (funcall predicate) do (return t)
        do (when ping (ignore-errors (sse:ping-all-streams)))
           (sleep 0.1)))

(defun check-live-server (&rest clackup-args)
  (let ((*error-output* (make-broadcast-stream)))
    (call-with-server
     (lambda (port broker)
       (let ((clients (loop repeat 3 collect (connect port))))
         (dolist (client clients)
           (assert-true (read-until client "data: hello") "each client gets the initial event"))
         (assert-true (eventually (lambda () (= 3 (sse:subscriber-count "live" :broker broker)))))
         ;; Publish from this thread, not the server's.
         (assert-eql 3 (sse:publish-event "live" :data (format nil "line one~%line two")
                                                 :event "news" :broker broker))
         (dolist (client clients)
           (assert-true (read-until client (format nil "event: news~%data: line one~%data: line two~%~%"))
                        "each client gets the published event"))
         ;; One client goes: its stream closes and leaves the topic.
         (disconnect (first clients))
         (assert-true (eventually (lambda () (= 2 (sse:subscriber-count "live" :broker broker)))
                                  :ping t)
                      "a client that disconnects leaves the topic")
         ;; Closing every stream ends the others' responses.
         (assert-eql 2 (sse:close-all-streams :broker broker))
         (dolist (client (rest clients))
           (assert-true (read-until client (format nil "0~C~C~C~C" #\Return #\Linefeed
                                                   #\Return #\Linefeed))
                        "closing ends the response")
           (disconnect client))))
     clackup-args)))

(define-test a-hunchentoot-server-streams-published-events ()
  (check-live-server :server :hunchentoot))

(define-test a-single-threaded-woo-server-streams-published-events ()
  (check-live-server :server :woo))

(define-test a-multi-worker-woo-server-streams-published-events ()
  (check-live-server :server :woo :worker-num 2))
