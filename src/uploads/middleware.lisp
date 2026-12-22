(defpackage #:shiso/uploads/middleware
  (:use #:cl)
  (:local-nicknames (#:errors #:shiso/errors)
                    (#:internal #:shiso/internal)
                    (#:settei #:almighty-settei))
  (:export
   #:wrap-uploads
   #:max-request-bytes))

(in-package #:shiso/uploads/middleware)

;;;; Multipart requests, read in pieces. Lack parses a multipart body into
;;;; memory the first time anything asks for a parameter, and CSRF does so
;;;; before a controller runs. WRAP-UPLOADS reads it first, in 64 KiB pieces.
;;;; A file part past 1 MiB goes to a temporary file. The middleware refuses
;;;; what is too big, and deletes the files when the request ends.
;;;;
;;;; It has its own reader of multipart data, since the one in fast-http
;;;; can't take a body in pieces: it fails when the headers of a part cross
;;;; the edge between two pieces.

(defconstant +chunk-size+ 65536)

(defconstant +memory-limit+ 1048576
  "A file part up to this many bytes stays in memory; past it, it goes to disk.
A field that isn't a file may not pass it.")

(defconstant +header-limit+ 16384
  "The most bytes of headers that a part may have.")

(defconstant +max-parts+ 1000
  "The most parts that a request may have. Each part that spills to disk holds
a file descriptor until the request ends.")

(defparameter *default-max-request-bytes* 10485760
  "The limit when the setting can't be read: 10 MiB.")

(defun max-request-bytes ()
  "The :uploads/max-request-bytes setting."
  (or (ignore-errors (settei:setting :uploads/max-request-bytes))
      *default-max-request-bytes*))

(defun too-large ()
  (errors:abort-with 413 :message "Upload exceeds the maximum allowed size."))

(defun bad-multipart (&optional (message "The request body is not valid multipart data."))
  (errors:abort-with 400 :message message))

(defun multipart-request-p (env)
  (let ((type (getf env :content-type)))
    (and (stringp type)
         (>= (length type) 19)
         (string-equal "multipart/form-data" type :end2 19)
         ;; Not multipart/form-data-foo.
         (or (= (length type) 19)
             (member (char type 19) '(#\; #\Space #\Tab))))))

;;; What the request has made, to delete when it ends.

(defstruct (upload-state (:constructor make-upload-state ()))
  ;; Where this request's parts spill to.
  (directory
   (merge-pathnames
    (format nil "shiso-upload-~A/"
            (ironclad:byte-array-to-hex-string (ironclad:random-data 8)))
    (uiop:temporary-directory)))
  ;; Every stream open on a file in the directory.
  (streams '()))

(defun clean-up (state)
  "Close the streams that STATE tracks and delete its directory. A failure
here must not turn a finished request into an error."
  (dolist (stream (upload-state-streams state))
    (ignore-errors (close stream :abort t)))
  (ignore-errors
   (uiop:delete-directory-tree (upload-state-directory state)
                               :validate t :if-does-not-exist :ignore)))

;;; The headers of a part

(defun octets-to-text (octets)
  "OCTETS as UTF-8 text. A byte that is not UTF-8 becomes U+FFFD."
  #+sbcl (sb-ext:octets-to-string octets
                                  :external-format `(:utf-8 :replacement ,(code-char #xFFFD)))
  #-sbcl (babel:octets-to-string octets :encoding :utf-8))

(defparameter *blanks* (list #\Space #\Tab))

(defun split-header-lines (text)
  "The lines of TEXT, a block of headers, as (name . value) with the name in
lower case. A line that starts with a space or a tab goes on the one before."
  (let ((lines '()))
    (dolist (line (uiop:split-string text :separator '(#\Newline)))
      (let ((line (string-right-trim '(#\Return) line)))
        (cond ((zerop (length line)))
              ((and (member (char line 0) *blanks*) lines)
               (setf (cdr (first lines))
                     (concatenate 'string (cdr (first lines)) " "
                                  (string-trim *blanks* line))))
              (t (let ((colon (position #\: line)))
                   (when colon
                     (push (cons (string-downcase (string-trim *blanks* (subseq line 0 colon)))
                                 (string-trim *blanks* (subseq line (1+ colon))))
                           lines)))))))
    (nreverse lines)))

(defun header-parameters (value)
  "The parameters of the header VALUE, such as form-data; name=\"a\", as an
alist of (name . value) with the name in lower case. A quoted value ends at the
next quote: browsers write a quote in a filename as %22."
  (let ((parameters '())
        (length (length value))
        (position 0))
    (setf position (or (position #\; value) length))
    (loop while (< position length)
          do (incf position)            ; past the ;
             (loop while (and (< position length) (member (char value position) *blanks*))
                   do (incf position))
             (let ((equals (position #\= value :start position))
                   (semicolon (position #\; value :start position)))
               (cond
                 ((or (null equals) (and semicolon (< semicolon equals)))
                  (setf position (or semicolon length)))
                 (t
                  (let ((name (string-downcase (string-trim *blanks* (subseq value position equals)))))
                    (setf position (1+ equals))
                    (loop while (and (< position length) (member (char value position) *blanks*))
                          do (incf position))
                    (if (and (< position length) (char= (char value position) #\"))
                        (let ((close (or (position #\" value :start (1+ position)) length)))
                          (push (cons name (subseq value (1+ position) close)) parameters)
                          (setf position (min length (1+ close))))
                        (let ((end (or (position #\; value :start position) length)))
                          (push (cons name (string-trim *blanks* (subseq value position end)))
                                parameters)
                          (setf position end))))))))
    (nreverse parameters)))

;;; One part

(defstruct (part (:constructor make-part (name filename content-type)))
  name
  ;; NIL for a field that isn't a file. "" for a file control no one used.
  filename
  content-type
  (size 0)
  (memory (flexi-streams:make-in-memory-output-stream))
  ;; Once the part is past +MEMORY-LIMIT+: where it goes, and the stream to it.
  path
  output)

(defun spill (state part)
  "Move the bytes of PART, so far in memory, to a file."
  (ensure-directories-exist (upload-state-directory state))
  (let* ((path (merge-pathnames (format nil "~A.part"
                                        (ironclad:byte-array-to-hex-string
                                         (ironclad:random-data 8)))
                                (upload-state-directory state)))
         (output (open path :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede)))
    (push output (upload-state-streams state))
    (write-sequence (flexi-streams:get-output-stream-sequence (part-memory part)) output)
    (setf (part-path part) path
          (part-output part) output
          (part-memory part) nil)))

(defun write-part (state part buffer start end)
  "Add the bytes of BUFFER from START to END to PART."
  (when (< start end)
    (incf (part-size part) (- end start))
    (cond ((part-output part)
           (write-sequence buffer (part-output part) :start start :end end))
          (t
           (write-sequence buffer (part-memory part) :start start :end end)
           (when (> (part-size part) +memory-limit+)
             (if (part-filename part)
                 (spill state part)
                 (too-large)))))))

(defun finish-part (state part)
  "The (name . value) that PART makes: for a file, the list (stream filename
content-type), as Lack makes it, and otherwise text."
  (cond
    ((null (part-filename part))
     (cons (part-name part)
           (octets-to-text (flexi-streams:get-output-stream-sequence (part-memory part)))))
    (t
     (let ((stream (if (part-output part)
                       (progn (close (part-output part))
                              (let ((input (open (part-path part)
                                                 :element-type '(unsigned-byte 8))))
                                (push input (upload-state-streams state))
                                input))
                       (flexi-streams:make-in-memory-input-stream
                        (flexi-streams:get-output-stream-sequence (part-memory part))))))
       (cons (part-name part)
             (list stream (part-filename part) (part-content-type part)))))))

(defun open-part (headers)
  "A PART for the HEADERS of a multipart part, or NIL when it has no name."
  (let* ((disposition (cdr (assoc "content-disposition" headers :test #'string=)))
         (parameters (and disposition (header-parameters disposition)))
         (name (cdr (assoc "name" parameters :test #'string=)))
         (filename (cdr (assoc "filename" parameters :test #'string=))))
    (and name
         (make-part name filename (cdr (assoc "content-type" headers :test #'string=))))))

;;; The body

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun octets-of (string)
  (map 'octets #'char-code string))

(defun find-octets (needle buffer start end)
  "The index in BUFFER, from START to END, where NEEDLE first occurs, or NIL."
  (declare (type octets needle buffer) (type fixnum start end))
  (let ((first (aref needle 0))
        (length (length needle)))
    (loop for i = (position first buffer :start start :end end)
            then (position first buffer :start (1+ i) :end end)
          while i
          when (and (<= (+ i length) end)
                    (loop for k of-type fixnum from 1 below length
                          always (= (aref buffer (+ i k)) (aref needle k))))
            return i)))

(defun valid-boundary-p (boundary)
  "True when BOUNDARY is 1 to 70 printable ASCII characters and does not end in
a space, as RFC 2046 section 5.1.1 requires. Anything else can't be sent in
a header that a client wrote, and would break the byte matching below."
  (and boundary
       (<= 1 (length boundary) 70)
       (every (lambda (char) (<= 32 (char-code char) 126)) boundary)
       (char/= (char boundary (1- (length boundary))) #\Space)))

(defun boundary-of (content-type)
  "The boundary that the multipart CONTENT-TYPE names, or NIL."
  (cl-ppcre:register-groups-bind (quoted plain)
      ("(?i);\\s*boundary\\s*=\\s*(?:\"([^\"]+)\"|([^\\s;]+))" content-type)
    (let ((boundary (or quoted plain)))
      (and (valid-boundary-p boundary) boundary))))

(defun parse-multipart (state content-type raw-body limit)
  "The parameters of the multipart body read from RAW-BODY, as an alist of
(name . value), in order. Signal 413 over LIMIT bytes, and 400 for a body that
isn't multipart."
  (let* ((boundary (or (boundary-of content-type) (bad-multipart)))
         (crlf (format nil "~C~C" #\Return #\Newline))
         (delimiter (octets-of (format nil "~A--~A" crlf boundary)))
         (header-end (octets-of (concatenate 'string crlf crlf)))
         ;; The bytes that the last piece left undecided. Every delimiter
         ;; starts with a line break, even the first: the reader begins as
         ;; if one came before the body.
         (carried (octets-of crlf))
         (mode :preamble)
         (part nil)
         (part-count 0)
         (params '())
         (total 0))
    (labels ((crlf-at-p (buffer position end)
               (and (<= (+ position 2) end)
                    (= (aref buffer position) 13)
                    (= (aref buffer (1+ position)) 10)))
             (hold (buffer position)
               (setf carried (subseq buffer position)))
             (step-through (buffer end)
               (declare (type octets buffer) (type fixnum end))
               (let ((position 0))
                 (declare (type fixnum position))
                 (loop
                   (ecase mode
                     (:preamble
                      (let ((at (find-octets delimiter buffer position end)))
                        (cond (at (setf position (+ at (length delimiter))
                                        mode :after-delimiter))
                              (t (return (hold buffer (max position
                                                           (- end (1- (length delimiter))))))))))
                     (:after-delimiter
                      (cond ((< (- end position) 2)
                             (return (hold buffer position)))
                            ((and (= (aref buffer position) 45)
                                  (= (aref buffer (1+ position)) 45))
                             (setf mode :done)
                             (return))
                            ((crlf-at-p buffer position end)
                             (incf position 2)
                             (setf mode :headers))
                            (t (bad-multipart))))
                     (:headers
                      (cond
                        ;; A part with no headers at all.
                        ((crlf-at-p buffer position end)
                         (when (> (incf part-count) +max-parts+)
                           (too-large))
                         (incf position 2)
                         (setf part nil
                               mode :body))
                        (t
                         (let ((at (find-octets header-end buffer position end)))
                           (cond
                             (at
                              (when (> (- at position) +header-limit+)
                                (bad-multipart))
                              (when (> (incf part-count) +max-parts+)
                                (too-large))
                              (setf part (open-part
                                          (split-header-lines
                                           (octets-to-text (subseq buffer position at))))
                                    position (+ at (length header-end))
                                    mode :body))
                             ((> (- end position) +header-limit+) (bad-multipart))
                             (t (return (hold buffer position))))))))
                     (:body
                      (let ((at (find-octets delimiter buffer position end)))
                        (cond (at
                               (when part
                                 (write-part state part buffer position at)
                                 (push (finish-part state part) params)
                                 (setf part nil))
                               (setf position (+ at (length delimiter))
                                     mode :after-delimiter))
                              (t
                               ;; All but the last bytes, which might start a delimiter.
                               (let ((safe (max position (- end (1- (length delimiter))))))
                                 (when part
                                   (write-part state part buffer position safe))
                                 (return (hold buffer safe)))))))
                     (:done (return)))))))
      (loop
        (let* ((chunk (make-array +chunk-size+ :element-type '(unsigned-byte 8)))
               (count (read-sequence chunk raw-body)))
          (when (zerop count)
            (return))
          (incf total count)
          (when (> total limit)
            (too-large))
          (let ((buffer (concatenate 'octets carried (subseq chunk 0 count))))
            (step-through buffer (length buffer)))
          ;; A short read is not the end: a stream may answer with what it has.
          (when (eq mode :done)
            (return)))))
    (unless (eq mode :done)
      (bad-multipart "The multipart body ended before its last boundary."))
    (nreverse params)))

(defun env-with-parameters (env params)
  "ENV with PARAMS as its :BODY-PARAMETERS. Lack parses the body only when
there are none, and the body is read already: with no parameters, an empty body
takes its place."
  (if params
      (list* :body-parameters params env)
      (list* :body-parameters nil
             :raw-body (flexi-streams:make-in-memory-input-stream
                        (make-array 0 :element-type '(unsigned-byte 8)))
             :content-length 0
             env)))

(defun check-content-length (env limit)
  (let ((length (getf env :content-length)))
    (when (and (integerp length) (> length limit))
      (too-large))))

;;; A body whose length the client doesn't tell -----------------------------------

(defun chunked-request-p (env)
  "True when ENV's body comes in chunks, without a Content-Length."
  (let ((encoding (internal:env-header env "transfer-encoding")))
    (and (stringp encoding)
         (search "chunked" encoding :test #'char-equal)
         (getf env :raw-body)
         t)))

(defun end-body-after-last-chunk (body)
  "Make the stream BODY end where its chunks do. Otherwise Hunchentoot's goes on
to read from the connection itself. There it waits for a client that has nothing
more to send, or takes the client's next request for a part of this one."
  (let ((stream (if (typep body 'flexi-streams:flexi-stream)
                    (flexi-streams:flexi-stream-stream body)
                    body)))
    (when (typep stream 'chunga:chunked-input-stream)
      (setf (chunga:chunked-input-stream-eof-after-last-chunk stream) t))))

(defun call-with-chunked-body (env limit function)
  "Read ENV's body, at most LIMIT bytes of it, and call FUNCTION with an env that
holds it and its length. Past 1 MiB, it is in a temporary file until FUNCTION
returns."
  (let* ((buffer (smart-buffer:make-smart-buffer :memory-limit (min limit +memory-limit+)
                                                 :disk-limit limit))
         (chunk (make-array +chunk-size+ :element-type '(unsigned-byte 8)))
         (length 0)
         (body nil))
    (unwind-protect
         (progn
           (loop for count = (read-sequence chunk (getf env :raw-body))
                 do (incf length count)
                    (when (> length limit)
                      (too-large))
                    ;; A short read is not the end: a stream may answer with
                    ;; what it has. See END-BODY-AFTER-LAST-CHUNK.
                 until (zerop count)
                 do (smart-buffer:write-to-buffer buffer (subseq chunk 0 count)))
           (setf body (smart-buffer:finalize-buffer buffer))
           (funcall function (list* :raw-body body :content-length length env)))
      (unless (smart-buffer:buffer-on-memory-p buffer)
        (ignore-errors
         (let ((body (or body (smart-buffer:finalize-buffer buffer))))
           (smart-buffer:delete-stream-file body)
           (close body)))))))

(defun wrap-uploads (app)
  "Middleware that keeps request bodies under a size limit.

A request with a Content-Length over :uploads/max-request-bytes gets a 413
before Shiso reads any of it. Shiso reads a multipart body in pieces, and a
body that grows past the limit gets a 413 too. So does any other body that comes
in chunks, without a Content-Length. Shiso deletes the temporary
files of the parts when the request ends. Parts stay as Lack makes them, so
that CSRF and controllers find them."
  (lambda (env)
    (let ((limit (max-request-bytes)))
      (check-content-length env limit)
      (when (chunked-request-p env)
        (end-body-after-last-chunk (getf env :raw-body)))
      (cond
        ((and (multipart-request-p env)
              (getf env :raw-body)
              (null (getf env :body-parameters)))
          (let ((state (make-upload-state)))
            (unwind-protect
                 (let ((params (parse-multipart state (getf env :content-type)
                                                (getf env :raw-body) limit)))
                   (funcall app (env-with-parameters env params)))
              (clean-up state))))
        ((chunked-request-p env)
         (call-with-chunked-body env limit app))
        (t (funcall app env))))))
