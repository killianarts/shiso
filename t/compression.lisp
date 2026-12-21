(defpackage #:shiso/t/compression
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:sse #:shiso/sse)
                    (#:ds #:shiso/datastar)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/compression)

;;; zstd and Brotli streams, flushed event by event. Each flushed prefix must
;;; decode, in the reference decoders, to exactly the events sent so far: a
;;; browser shows each event as it comes. The reference checks need the zstd
;;; command and Python's brotli module, and are skipped without them. The
;;; libraries' own decoders check every stream whole.

;;; Helpers -------------------------------------------------------------------

(defun octets (string) (trivial-utf-8:string-to-utf-8-bytes string))
(defun text (octets) (trivial-utf-8:utf-8-bytes-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun join-octets (chunks)
  (let ((out (make-array (reduce #'+ chunks :key #'length) :element-type '(unsigned-byte 8)))
        (at 0))
    (dolist (chunk chunks out)
      (replace out chunk :start1 at)
      (incf at (length chunk)))))

(defun patch-events (n)
  "N Datastar patches, alike as a page's updates are."
  (loop for i below n
        collect (ds:format-patch-elements
                 (format nil "<tr id=\"row-~D\"><td class=\"name\">Item ~D</td><td class=\"qty\">~D</td>~%<td><a href=\"/items/~D/edit\">Edit</a></td></tr>"
                         i i (* 37 i) i))))

(defun stream-chunks (encoding events)
  "EVENTS compressed with ENCODING's stream encoder, one flush each, then its
end. Return the flushed chunks and the end."
  (multiple-value-bind (encode finish)
      (funcall (cddr (assoc encoding sse::*encoders*)) 15)
    (values (mapcar (lambda (event) (funcall encode (octets event))) events)
            (funcall finish))))

(defun program-p (name)
  (ignore-errors
   (zerop (nth-value 2 (uiop:run-program (list "sh" "-c" (format nil "command -v ~A" name))
                                         :ignore-error-status t)))))

(defun python-brotli-p ()
  (ignore-errors
   (zerop (nth-value 2 (uiop:run-program '("python3" "-c" "import brotli")
                                         :ignore-error-status t :directory (uiop:temporary-directory))))))

(defun write-octets (path octets)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
    (write-sequence octets out)))

(defparameter +zstd-empty-last-block+
  (coerce #(1 0 0) '(simple-array (unsigned-byte 8) (*)))
  "A zstd block that is last, raw and empty: it adds no data.")

(defun zstd-decode-prefix (octets)
  "What the zstd command decodes from OCTETS, the start of a stream, once an
empty last block ends it. The block adds nothing, so the result is what the
flushed blocks hold, decoded with no more input. (zstd -dc on a stream cut
short drops up to 128 KiB of output when it stops at the error.)"
  (th:with-temp-dir (dir)
    (let ((path (merge-pathnames "prefix.zst" dir)))
      (write-octets path (join-octets (list octets +zstd-empty-last-block+)))
      (uiop:run-program (list "zstd" "-dcq" (uiop:native-namestring path))
                        :output '(:string :stripped nil) :ignore-error-status t
                        :error-output nil))))

(defparameter *python-brotli*
  "import brotli, sys
d = brotli.Decompressor()
out = b''
for path in sys.argv[1:]:
    out += d.process(open(path, 'rb').read())
    # The decoder may hold back output it has; empty input drains it.
    while True:
        more = d.process(b'')
        if not more:
            break
        out += more
    sys.stdout.write('%d\\n' % len(out))
")

(defun brotli-decoded-lengths (chunks)
  "How many bytes Python's brotli has decoded after each of CHUNKS."
  (th:with-temp-dir (dir)
    (let ((paths (loop for chunk in chunks for i from 0
                       collect (let ((path (merge-pathnames (format nil "c~4,'0D" i) dir)))
                                 (write-octets path chunk)
                                 (uiop:native-namestring path)))))
      (mapcar #'parse-integer
              (uiop:run-program (list* "python3" "-c" *python-brotli* paths)
                                :output :lines :directory dir)))))

(defun prefix-lengths (events)
  (loop for event in events
        sum (length (octets event)) into total
        collect total))

;;; Streams -------------------------------------------------------------------

(define-test zstd-streams-decode-whole ()
  (let ((events (patch-events 30)))
    (multiple-value-bind (chunks end) (stream-chunks :zstd events)
      (assert-equal (format nil "~{~A~}" events)
                    (text (zstd-pure:decompress (join-octets (append chunks (list end)))))))))

(define-test brotli-streams-decode-whole ()
  (let ((events (append (list "x" (format nil "data: ~%~%")) (patch-events 30))))
    (multiple-value-bind (chunks end) (stream-chunks :brotli events)
      (assert-equal (format nil "~{~A~}" events)
                    (text (brotli-pure:decompress (join-octets (append chunks (list end)))))))))

(define-test each-zstd-flush-decodes-at-once ()
  (if (not (program-p "zstd"))
      (format t "~&  (skipped: no zstd command)~%")
      (let* ((events (patch-events 12))
             (chunks (stream-chunks :zstd events)))
        (loop for k from 1 to (length events)
              do (assert-equal (format nil "~{~A~}" (subseq events 0 k))
                               (zstd-decode-prefix (join-octets (subseq chunks 0 k)))
                               k)))))

(define-test each-brotli-flush-decodes-at-once ()
  (if (not (python-brotli-p))
      (format t "~&  (skipped: no Python brotli module)~%")
      (let ((events (patch-events 12)))
        (multiple-value-bind (chunks end) (stream-chunks :brotli events)
          (assert-equal (append (prefix-lengths events) (last (prefix-lengths events)))
                        (brotli-decoded-lengths (append chunks (list end))))))))

(define-test later-events-compress-against-earlier-ones ()
  (dolist (encoding '(:zstd :brotli))
    (let* ((events (patch-events 30))
           (raw (reduce #'+ events :key (lambda (e) (length (octets e)))))
           (chunks (stream-chunks encoding events)))
      (assert-true (< (reduce #'+ chunks :key #'length) (* 0.4 raw))
                   encoding "a stream of alike patches shrinks well")
      (assert-true (< (length (car (last chunks))) (* 0.5 (length (octets (car (last events))))))
                   encoding "a late event is small: it matches the ones before"))))

(define-test window-bits-bound-the-matches ()
  ;; A 1 KiB window still decodes: matches stay inside it.
  (let ((events (patch-events 40)))
    (dolist (encoding '(:zstd :brotli))
      (multiple-value-bind (encode finish) (funcall (cddr (assoc encoding sse::*encoders*)) 10)
        (let ((stream (join-octets (append (mapcar (lambda (e) (funcall encode (octets e))) events)
                                           (list (funcall finish))))))
          (assert-equal (format nil "~{~A~}" events)
                        (text (if (eq encoding :zstd)
                                  (zstd-pure:decompress stream)
                                  (brotli-pure:decompress stream)))
                        encoding))))))

(defun fuzz-events (seed)
  "Events of low-entropy text from SEED: short ones over 2 to 4 letters,
empty ones, and a few of 40-70 KiB, which split into several blocks."
  (let ((state (sb-ext:seed-random-state seed)))
    (flet ((text (length alphabet)
             (let ((s (make-string length)))
               (dotimes (i length s)
                 (setf (char s i) (char alphabet (random (length alphabet) state)))))))
      (loop for k below 40
            collect (case (random 10 state)
                      (0 "")
                      (1 (text (+ 40000 (random 30000 state)) "ab"))
                      (t (text (random 400 state)
                               (subseq "abcd" 0 (+ 2 (random 3 state))))))))))

(defun decode-whole (encoding octets)
  (text (if (eq encoding :zstd)
            (zstd-pure:decompress octets)
            (brotli-pure:decompress octets))))

(defun check-stream (encoding events window-bits)
  "EVENTS through ENCODING's stream encoder decode whole in the library's
decoder and, when the reference decoder is here, prefix by prefix."
  (multiple-value-bind (encode finish) (funcall (cddr (assoc encoding sse::*encoders*)) window-bits)
    (let* ((chunks (mapcar (lambda (e) (funcall encode (octets e))) events))
           (end (funcall finish)))
      (assert-equal (format nil "~{~A~}" events)
                    (decode-whole encoding (join-octets (append chunks (list end))))
                    encoding window-bits)
      (case encoding
        (:zstd
         (when (program-p "zstd")
           (loop for k from 1 to (length events)
                 do (assert-equal (format nil "~{~A~}" (subseq events 0 k))
                                  (zstd-decode-prefix (join-octets (subseq chunks 0 k)))
                                  encoding window-bits k))))
        (:brotli
         (when (python-brotli-p)
           (assert-equal (append (prefix-lengths events) (last (prefix-lengths events)))
                         (brotli-decoded-lengths (append chunks (list end)))
                         encoding window-bits)))))))

(define-test random-low-entropy-streams-decode ()
  (dolist (seed '(1 2 3))
    (let ((events (fuzz-events seed)))
      (dolist (encoding '(:zstd :brotli))
        (dolist (window-bits '(15 10))
          (check-stream encoding events window-bits))))))

(define-test matches-at-short-distances-across-flushes ()
  ;; A short distance in one flush, then another at the start of the next:
  ;; the decoder keeps its distance state from flush to flush.
  (dolist (encoding '(:zstd :brotli))
    (check-stream encoding '("abcdeabcde" "wxyzwxyzwxyz" "abcdefghabcdefgh" "abcdeabcde") 15)
    (check-stream encoding (list (make-string 70000 :initial-element #\a) "aaaa" "abab") 10)))

;;; In shiso/sse ----------------------------------------------------------------

(defun env (accept-encoding)
  (th:make-test-env "/events" :accept "text/event-stream"
                              :headers (list "accept-encoding" accept-encoding)))

(define-test a-stream-negotiates-and-compresses-its-events ()
  (let ((broker (sse:make-broker "compression"))
        (log '()))
    (unwind-protect
         (dolist (case '((:zstd "zstd" "gzip, zstd") (:brotli "br" "gzip, br")))
           (destructuring-bind (encoding token accept) case
             (setf log '())
             (let* ((head nil)
                    (stream (funcall (sse:with-stream (s :env (env accept) :broker broker
                                                         :compression encoding)
                                       (ds:patch-elements s "<p id=\"a\">one</p>")
                                       (ds:patch-elements s "<p id=\"a\">two</p>"))
                                     (lambda (h)
                                       (setf head h)
                                       (lambda (chunk &key close)
                                         (declare (ignore close))
                                         (push chunk log))))))
               (assert-equal token (getf (second head) :content-encoding))
               (assert-true (search "Accept-Encoding" (getf (second head) :vary)))
               (assert-eq encoding (sse:stream-encoding stream))
               (sse:close-stream stream)
               (let ((stream-octets (join-octets (reverse log))))
                 (assert-equal (concatenate 'string
                                            (ds:format-patch-elements "<p id=\"a\">one</p>")
                                            (ds:format-patch-elements "<p id=\"a\">two</p>"))
                               (text (if (eq encoding :zstd)
                                         (zstd-pure:decompress stream-octets)
                                         (brotli-pure:decompress stream-octets))))))))
      (sse:close-all-streams :broker broker))))

(define-test a-stream-without-a-shared-encoding-is-plain ()
  (let ((broker (sse:make-broker "compression")))
    (unwind-protect
         (let* ((head nil)
                (stream (funcall (sse:with-stream (s :env (env "gzip") :broker broker
                                                     :compression :zstd))
                                 (lambda (h) (setf head h) (lambda (&rest args) (declare (ignore args)))))))
           (assert-false (getf (second head) :content-encoding))
           (assert-false (sse:stream-encoding stream)))
      (sse:close-all-streams :broker broker))))

(define-test a-whole-response-is-compressed-when-big-enough ()
  (let* ((events (patch-events 10))
         (response (shiso:with-settings (:sse/compression :auto)
                     (th:with-request-env ((env "br"))
                       (sse:sse-response events)))))
    (assert-equal "br" (getf (second response) :content-encoding))
    (assert-equal (format nil "~{~A~}" events)
                  (text (brotli-pure:decompress (third response)))))
  (let ((response (th:with-request-env ((env "zstd"))
                    (sse:sse-response (list (sse:format-event :data "small")) :compression :zstd))))
    (assert-false (getf (second response) :content-encoding)
                  "under :sse/compression-min-bytes, it isn't worth it"))
  (let ((response (th:with-request-env ((env "zstd"))
                    (shiso:with-settings (:sse/compression :off)
                      (sse:sse-response (patch-events 10))))))
    (assert-false (getf (second response) :content-encoding) "OFF means off")))

;;; Real servers ----------------------------------------------------------------

(defun random-port () (+ 30000 (random 20000 (make-random-state t))))

(defun dechunk (octets)
  "The body of a chunked HTTP response, OCTETS from its status line on."
  (let* ((end (search #(13 10 13 10) octets))
         (pos (+ end 4))
         (chunks '()))
    (loop
      (let* ((line-end (search #(13 10) octets :start2 pos))
             (size (parse-integer (map 'string #'code-char (subseq octets pos line-end)) :radix 16)))
        (when (zerop size) (return))
        (push (subseq octets (+ line-end 2) (+ line-end 2 size)) chunks)
        (setf pos (+ line-end 2 size 2))))
    (join-octets (nreverse chunks))))

(defun read-response (socket &key (timeout 10))
  "Every byte SOCKET sends until the chunked response ends."
  (let ((stream (usocket:socket-stream socket))
        (bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop
      (when (and (> (length bytes) 5)
                 (search #(48 13 10 13 10) bytes :start2 (max 0 (- (length bytes) 5))))
        (return))
      (when (> (get-internal-real-time) deadline) (return))
      (when (usocket:wait-for-input socket :timeout 0.2 :ready-only t)
        (let ((byte (read-byte stream nil nil)))
          (unless byte (return))
          (vector-push-extend byte bytes))))
    (coerce bytes '(simple-array (unsigned-byte 8) (*)))))

(defun without-pings (text)
  "TEXT without the heartbeat's \": ping\" comments.  Earlier tests may leave
the heartbeat running, and a ping can land in any stream."
  (let ((ping (format nil ": ping~%~%")))
    (loop for at = (search ping text)
          while at
          do (setf text (concatenate 'string (subseq text 0 at) (subseq text (+ at (length ping))))))
    text))

(defun check-compressed-live-server (server &rest args)
  (let* ((*error-output* (make-broadcast-stream))
         (port (random-port))
         (broker (sse:make-broker "live-compressed"))
         (handler (apply #'clack:clackup
                         (lambda (env)
                           (sse:subscribe "live" :env env :broker broker :compression :zstd
                                                 :initial-events (patch-events 2)))
                         :server server :port port :address "127.0.0.1" :silent t :debug nil
                         :use-default-middlewares nil args)))
    (unwind-protect
         (progn
           (loop repeat 100
                 until (ignore-errors (usocket:socket-close (usocket:socket-connect "127.0.0.1" port)) t)
                 do (sleep 0.05))
           (let* ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
                  (out (usocket:socket-stream socket)))
             (write-sequence (octets (format nil "GET / HTTP/1.1~C~CHost: x~C~CAccept-Encoding: zstd~C~C~C~C"
                                             #\Return #\Linefeed #\Return #\Linefeed
                                             #\Return #\Linefeed #\Return #\Linefeed))
                             out)
             (force-output out)
             (loop repeat 50 until (= 1 (sse:subscriber-count "live" :broker broker)) do (sleep 0.1))
             (sse:publish "live" (first (patch-events 1)) :broker broker)
             (sleep 0.2)
             (sse:close-all-streams :broker broker)
             (let* ((response (read-response socket))
                    (head (map 'string #'code-char (subseq response 0 (search #(13 10 13 10) response)))))
               (assert-true (search "zstd" (string-downcase head)) server "Content-Encoding: zstd")
               (assert-equal (format nil "~{~A~}" (append (patch-events 2) (patch-events 1)))
                             (without-pings (text (zstd-pure:decompress (dechunk response))))
                             server))
             (usocket:socket-close socket)))
      (sse:close-all-streams :broker broker)
      (clack:stop handler))))

(define-test hunchentoot-serves-a-compressed-stream ()
  (check-compressed-live-server :hunchentoot))

(define-test woo-serves-a-compressed-stream ()
  (check-compressed-live-server :woo)
  (check-compressed-live-server :woo :worker-num 2))
