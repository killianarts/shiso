(defpackage #:shiso/t/uploads
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:th #:shiso/t/helpers)
                    (#:errors #:shiso/errors)
                    (#:req #:lack/request)
                    (#:cs #:shiso/changesets)
                    (#:val #:shiso/validators)))

(in-package #:shiso/t/uploads)

;;;; Uploads: the request layer, validators, storage, serving and the
;;;; model, changeset and admin integration.

;;; Helpers -------------------------------------------------------------------

(defun octets (&rest bytes)
  (coerce bytes '(simple-array (unsigned-byte 8) (*))))

(defun patterned-octets (count)
  "COUNT bytes that vary, the same on each call."
  (let ((vector (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count vector)
      (setf (aref vector i) (logand #xFF (+ i (ash i -8) (ash i -16)))))))

(defun jpeg-octets (&optional (size 100))
  (let ((vector (patterned-octets size)))
    (replace vector (octets #xFF #xD8 #xFF #xE0))
    vector))

(defun png-octets ()
  (concatenate '(simple-array (unsigned-byte 8) (*))
               (octets #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A)
               (patterned-octets 40)))

(defun text-octets (string)
  (flex:string-to-octets string :external-format :utf-8))

(defun multipart-env (parts &key (method :post) (path "/upload"))
  (multiple-value-bind (body type) (th:multipart-body parts)
    (th:make-test-env path :method method :body body :content-type type)))

(defun http-status-of (thunk)
  "The status of the HTTP error that THUNK signals, or NIL when it signals none."
  (handler-case (progn (funcall thunk) nil)
    (shiso:http-error (condition) (shiso:http-error-status condition))))

(defun run-uploads (env app &key (limit 10485760))
  "Call APP, wrapped in WRAP-UPLOADS with the request limit LIMIT, on ENV."
  (shiso:with-settings (:uploads/max-request-bytes limit)
    (funcall (shiso/uploads:wrap-uploads app) env)))

(defun echo-app (env)
  "An app that answers 200 and does nothing else."
  (declare (ignore env))
  '(200 () ("ok")))

;;; The uploaded file ---------------------------------------------------------

(define-test uploaded-file-describes-its-bytes ()
  (let ((upload (shiso:make-uploaded-file-from-octets
                 (jpeg-octets 100)
                 :filename "../../etc/My Photo.JPG"
                 :content-type "Image/JPEG; charset=binary")))
    (assert-equal "My Photo.JPG" (shiso:uploaded-file-filename upload))
    (assert-equal "../../etc/My Photo.JPG" (shiso:uploaded-file-original-filename upload))
    (assert-equal "jpg" (shiso:uploaded-file-extension upload))
    (assert-equal "image/jpeg" (shiso:uploaded-file-content-type upload))
    (assert-equal "image/jpeg" (shiso:uploaded-file-sniffed-type upload))
    (assert-equal 100 (shiso:uploaded-file-size upload))))

(define-test uploaded-file-has-no-extension-when-it-is-not-alphanumeric ()
  (flet ((extension (name)
           (shiso:uploaded-file-extension
            (shiso:make-uploaded-file-from-octets (octets 1) :filename name))))
    (assert-false (extension "README"))
    (assert-false (extension ".bashrc"))
    (assert-false (extension "photo."))
    (assert-false (extension "a.j pg"))
    (assert-equal "gz" (extension "archive.tar.GZ"))))

(define-test uploaded-file-strips-directories-and-control-characters ()
  (flet ((name (original)
           (shiso:uploaded-file-filename
            (shiso:make-uploaded-file-from-octets (octets 1) :filename original))))
    (assert-equal "a.txt" (name "C:\\Users\\me\\a.txt"))
    (assert-equal "a.txt" (name "/etc/passwd/../a.txt"))
    (assert-equal "ab.txt" (name (format nil "a~Cb.txt" (code-char 0))))
    (assert-equal "" (name nil))))

(define-test detect-content-type-reads-magic-bytes ()
  (flet ((detect (&rest bytes) (shiso:detect-content-type (apply #'octets bytes)))
         (text (string) (shiso:detect-content-type (text-octets string))))
    (assert-equal "image/jpeg" (detect #xFF #xD8 #xFF #xE0 0 0))
    (assert-equal "image/png" (detect #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A 0))
    (assert-equal "image/gif" (text "GIF89a......"))
    (assert-equal "image/gif" (text "GIF87a......"))
    (assert-equal "image/webp" (text "RIFF....WEBPVP8 "))
    (assert-equal "image/avif" (text "....ftypavif....avifmif1"))
    (assert-equal "image/avif" (text "....ftypmif1....avifmiaf"))
    (assert-equal "image/heif" (text "....ftypheic....mif1heic"))
    (assert-equal "image/tiff" (detect 73 73 42 0 8 0))
    (assert-equal "image/tiff" (detect 77 77 0 42 0 8))
    (assert-equal "application/pdf" (text "%PDF-1.7"))
    (assert-equal "application/zip" (detect 80 75 3 4 20 0))
    (assert-equal "image/svg+xml" (text "<svg xmlns=\"http://www.w3.org/2000/svg\"/>"))
    (assert-equal "image/svg+xml" (text (format nil "  ~C<?xml version=\"1.0\"?><svg/>" #\Newline)))
    (assert-equal "application/xml" (text "<?xml version=\"1.0\"?><feed/>"))
    (assert-false (text "just some text"))
    (assert-false (detect))
    (assert-false (detect #xFF #xD8))))

(define-test detect-content-type-rewinds-a-stream ()
  (let* ((stream (flex:make-in-memory-input-stream (png-octets)))
         (type (shiso:detect-content-type stream)))
    (assert-equal "image/png" type)
    (assert-equal 0 (file-position stream))))

(define-test empty-upload-is-a-control-nobody-used ()
  (assert-true (shiso:empty-upload-p nil))
  (assert-true (shiso:empty-upload-p (shiso:make-uploaded-file-from-octets (octets) :filename "")))
  (assert-false (shiso:empty-upload-p
                 (shiso:make-uploaded-file-from-octets (octets) :filename "empty.txt"))
                "A zero-byte file with a name is an upload")
  (assert-false (shiso:empty-upload-p
                 (shiso:make-uploaded-file-from-octets (octets 1) :filename ""))))

(define-test uploaded-file-octets-and-copy-rewind-the-stream ()
  (let* ((bytes (patterned-octets 200000))
         (upload (shiso:make-uploaded-file-from-octets bytes :filename "a.bin")))
    (assert-equalp bytes (shiso:uploaded-file-octets upload))
    (assert-equalp bytes (shiso:uploaded-file-octets upload) "A second read works")
    (let ((out (flex:make-in-memory-output-stream)))
      (shiso:copy-uploaded-file upload out)
      (assert-equalp bytes (flex:get-output-stream-sequence out)))
    (th:with-temp-dir (dir)
      (let ((target (merge-pathnames "copy.bin" dir)))
        (shiso:copy-uploaded-file upload target)
        (assert-equalp bytes
                       (with-open-file (in target :element-type '(unsigned-byte 8))
                         (let ((read (make-array (file-length in) :element-type '(unsigned-byte 8))))
                           (read-sequence read in)
                           read)))))
    (assert-equal 0 (file-position (shiso:uploaded-file-stream upload)))))

;;; The request ---------------------------------------------------------------

(define-test request-file-finds-an-upload-by-name ()
  (let ((env (multipart-env `(("title" . "Hello")
                              ("file" "a.txt" "text/plain" "alpha")))))
    (th:with-request-env (env)
      (let ((upload (shiso:request-file "file")))
        (assert-equal "a.txt" (shiso:uploaded-file-filename upload))
        (assert-equal "text/plain" (shiso:uploaded-file-content-type upload))
        (assert-equalp (text-octets "alpha") (shiso:uploaded-file-octets upload)))
      (assert-equal "a.txt" (shiso:uploaded-file-filename (shiso:request-file 'file))
                    "A symbol names it too, without regard to case")
      (assert-equal "a.txt" (shiso:uploaded-file-filename (shiso:request-file "FILE")))
      (assert-false (shiso:request-file "title") "A text field is no file")
      (assert-false (shiso:request-file "missing")))))

(define-test request-files-keeps-every-file-of-a-name-in-order ()
  (let ((env (multipart-env `(("photos" "one.jpg" "image/jpeg" "1")
                              ("photos" "two.jpg" "image/jpeg" "22")
                              ("photos" "three.jpg" "image/jpeg" "333")))))
    (th:with-request-env (env)
      (assert-equal '("one.jpg" "two.jpg" "three.jpg")
                    (mapcar #'shiso:uploaded-file-filename (shiso:request-files "photos")))
      (assert-equal "one.jpg" (shiso:uploaded-file-filename (shiso:request-file "photos")))
      (assert-equal '(1 2 3) (mapcar #'shiso:uploaded-file-size
                                     (shiso:request-files "photos"))))))

(define-test an-unused-file-control-is-no-upload ()
  (let ((env (multipart-env `(("title" . "x")
                              ("file" "" "application/octet-stream" "")))))
    (th:with-request-env (env)
      (assert-false (shiso:request-file "file"))
      (assert-equal nil (shiso:request-files "file")))))

(define-test an-unused-control-among-used-ones-is-skipped ()
  (let ((env (multipart-env `(("photos" "" "application/octet-stream" "")
                              ("photos" "real.jpg" "image/jpeg" "x")))))
    (th:with-request-env (env)
      (assert-equal '("real.jpg")
                    (mapcar #'shiso:uploaded-file-filename (shiso:request-files "photos"))))))

(define-test request-file-outside-a-request-is-an-error ()
  (let ((shiso:*request* nil))
    (assert-error 'error (shiso:request-file "file"))))

;;; WRAP-UPLOADS --------------------------------------------------------------

(define-test wrap-uploads-answers-413-before-reading-an-oversized-body ()
  (let ((env (multipart-env `(("file" "a.txt" "text/plain" "alpha")))))
    (setf (getf env :content-length) 5000)
    (assert-equal 413 (http-status-of
                       (lambda () (run-uploads env #'echo-app :limit 1000))))
    (assert-equal 0 (file-position (getf env :raw-body)) "Nothing was read")))

(define-test wrap-uploads-answers-413-when-a-body-outgrows-the-limit ()
  (let ((env (multipart-env `(("file" "a.bin" "application/octet-stream"
                                     ,(patterned-octets 200000))))))
    ;; No Content-Length: a chunked body, or one that misreports its size.
    (setf (getf env :content-length) nil)
    (assert-equal 413 (http-status-of
                       (lambda () (run-uploads env #'echo-app :limit 100000))))))

(defun chunked-env (body)
  (let ((env (th:make-test-env "/api" :method :post :body body
                                      :content-type "application/octet-stream"
                                      :headers '("transfer-encoding" "chunked"))))
    (setf (getf env :content-length) nil)
    env))

(define-test wrap-uploads-limits-a-chunked-body-of-any-type ()
  (flet ((seen (env)
           (let ((raw (getf env :raw-body))
                 (octets (make-array (getf env :content-length)
                                     :element-type '(unsigned-byte 8))))
             (list 200 (list :length (getf env :content-length)
                             :file (typep raw 'file-stream))
                   (list (read-sequence octets raw) octets)))))
    (dolist (size '(0 5 65536 65537 2000000))
      (let* ((body (patterned-octets size))
             (response (run-uploads (chunked-env body) #'seen :limit 2000000)))
        (assert-equal size (getf (second response) :length))
        ;; Past 1 MiB, the body is in a file.
        (assert-eq (> size 1048576) (getf (second response) :file) size)
        (assert-true (equalp body (second (third response))) size)))
    (assert-equal 413 (http-status-of
                       (lambda () (run-uploads (chunked-env (patterned-octets 2000001))
                                               #'seen :limit 2000000))))))

(defclass short-reading-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((octets :initarg :octets) (index :initform 0))
  (:documentation "A stream that answers each read with 1000 bytes at most."))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream short-reading-stream) sequence start end &key)
  (with-slots (octets index) stream
    (let ((count (min 1000 (- end start) (- (length octets) index))))
      (replace sequence octets :start1 start :start2 index :end2 (+ index count))
      (incf index count)
      (+ start count))))

(defun body-seen (env)
  "The body that an app inside WRAP-UPLOADS reads from ENV."
  (let ((seen nil))
    (run-uploads env (lambda (env)
                       (setf seen (make-array (getf env :content-length)
                                              :element-type '(unsigned-byte 8)))
                       (read-sequence seen (getf env :raw-body))
                       '(200 () ("ok"))))
    seen))

(define-test wrap-uploads-reads-on-after-a-short-read ()
  (let ((body (patterned-octets 100000))
        (env (chunked-env (octets))))
    (setf (getf env :raw-body) (make-instance 'short-reading-stream :octets body))
    (assert-true (equalp body (body-seen env)))))

(defun hunchentoot-body (&rest lines)
  "A body as Hunchentoot hands it over: LINES, each with a CRLF, from a
connection. Second value: the connection, to see what is left on it."
  (let* ((connection (flex:make-in-memory-input-stream
                      (text-octets (format nil "~{~A~C~C~}"
                                           (loop for line in lines
                                                 append (list line #\Return #\Newline))))))
         (chunked (chunga:make-chunked-stream connection)))
    (setf (chunga:chunked-stream-input-chunking-p chunked) t)
    (values (flex:make-flexi-stream chunked :external-format :latin-1) connection)))

(define-test wrap-uploads-stops-after-the-last-chunk ()
  (multiple-value-bind (body connection)
      (hunchentoot-body "5" "hello" "3" "abc" "0" "" "GET /next HTTP/1.1")
    (let ((env (chunked-env (octets))))
      (setf (getf env :raw-body) body)
      (assert-true (equalp (text-octets "helloabc") (body-seen env)))
      ;; The next request is still on the connection.
      (assert-eql (char-code #\G) (read-byte connection)))))

(define-test wrap-uploads-stops-after-the-last-chunk-of-an-unfinished-multipart-body ()
  (multiple-value-bind (body connection)
      (hunchentoot-body "5" "--abc" "0" "" "GET /next HTTP/1.1")
    (let ((env (chunked-env (octets))))
      (setf (getf env :raw-body) body
            (getf env :content-type) "multipart/form-data; boundary=abc")
      (assert-equal 400 (http-status-of (lambda () (run-uploads env #'echo-app))))
      (assert-eql (char-code #\G) (read-byte connection)))))

(define-test wrap-uploads-deletes-the-file-of-a-chunked-body ()
  (let ((path nil))
    (assert-error 'simple-error
                  (run-uploads (chunked-env (patterned-octets 1500000))
                               (lambda (env)
                                 (setf path (pathname (getf env :raw-body)))
                                 (error "The app fails"))
                               :limit 2000000))
    (assert-true path)
    (assert-false (probe-file path))))

(define-test wrap-uploads-lets-a-body-at-the-limit-through ()
  (let* ((env (multipart-env `(("file" "a.txt" "text/plain" "alpha"))))
         (length (getf env :content-length)))
    (assert-equal 200 (first (run-uploads env #'echo-app :limit length)))))

(define-test wrap-uploads-answers-400-to-malformed-multipart ()
  (flet ((status (body type)
           (http-status-of
            (lambda ()
              (run-uploads (th:make-test-env "/upload" :method :post :body body
                                                       :content-type type)
                           #'echo-app)))))
    (assert-equal 400 (status "this is not multipart" "multipart/form-data; boundary=xyz"))
    (assert-equal 400 (status "--xyz" "multipart/form-data"))
    (assert-equal 400 (status "garbage" "multipart/form-data; boundary=xyz"))))

(define-test wrap-uploads-answers-400-to-a-truncated-body ()
  (multiple-value-bind (body type)
      (th:multipart-body `(("file" "a.bin" "application/octet-stream" ,(patterned-octets 5000))))
    (let ((env (th:make-test-env "/upload" :method :post :content-type type
                                           :body (subseq body 0 3000))))
      (assert-equal 400 (http-status-of (lambda () (run-uploads env #'echo-app)))))))

(define-test wrap-uploads-leaves-other-requests-alone ()
  (let ((env (th:make-test-env "/form" :method :post :body "a=1&b=2")))
    (assert-equal 200 (first (run-uploads env #'echo-app))))
  (assert-equal 200 (first (run-uploads (th:make-test-env "/") #'echo-app))))

(define-test wrap-uploads-keeps-parts-intact-across-chunks ()
  ;; Parts that start and end in different 64 KiB chunks, in memory.
  (let* ((big (patterned-octets 150000))
         (other (jpeg-octets 70000))
         (env (multipart-env `(("a" . "first")
                               ("big" "big.bin" "application/octet-stream" ,big)
                               ("b" . "second")
                               ("other" "o.jpg" "image/jpeg" ,other))))
         (seen nil))
    (run-uploads env (lambda (env)
                       (th:with-request-env (env)
                         (flet ((param (name)
                                  (cdr (assoc name (req:request-body-parameters shiso:*request*)
                                              :test #'string=))))
                           (setf seen (list (param "a") (param "b")
                                            (shiso:uploaded-file-octets (shiso:request-file "big"))
                                            (shiso:uploaded-file-octets (shiso:request-file "other"))))))
                       '(200 () ("ok"))))
    (assert-equal "first" (first seen))
    (assert-equal "second" (second seen))
    (assert-equalp big (third seen))
    (assert-equalp other (fourth seen))))

(define-test wrap-uploads-spills-a-large-upload-to-disk-and-cleans-up ()
  (let* ((big (patterned-octets 2500000))
         (env (multipart-env `(("file" "big.bin" "application/octet-stream" ,big))))
         (path nil)
         (read nil))
    (run-uploads env
                 (lambda (env)
                   (th:with-request-env (env)
                     (let* ((upload (shiso:request-file "file"))
                            (stream (shiso:uploaded-file-stream upload)))
                       (setf path (and (typep stream 'file-stream) (pathname stream))
                             read (shiso:uploaded-file-octets upload))))
                   '(200 () ("ok")))
                 :limit 5000000)
    (assert-true path "A part over 1 MiB is a file")
    (assert-equalp big read)
    (assert-false (probe-file path) "The temporary file is gone")))

(define-test wrap-uploads-cleans-up-when-the-app-fails ()
  (let* ((env (multipart-env `(("file" "big.bin" "application/octet-stream"
                                      ,(patterned-octets 2500000)))))
         (path nil))
    (assert-error 'error
                  (run-uploads env
                               (lambda (env)
                                 (th:with-request-env (env)
                                   (setf path (pathname (shiso:uploaded-file-stream
                                                         (shiso:request-file "file")))))
                                 (error "boom"))
                               :limit 5000000))
    (assert-true path)
    (assert-false (probe-file path))))

(define-test wrap-uploads-cleans-up-when-the-limit-is-passed-midway ()
  (let ((env (multipart-env `(("a" "a.bin" "application/octet-stream" ,(patterned-octets 1500000))
                              ("b" "b.bin" "application/octet-stream" ,(patterned-octets 3000000))))))
    (setf (getf env :content-length) nil)
    (let ((before (directory (merge-pathnames "shiso-upload-*/" (uiop:temporary-directory)))))
      (assert-equal 413 (http-status-of
                         (lambda () (run-uploads env #'echo-app :limit 3000000))))
      (assert-equal (length before)
                    (length (directory (merge-pathnames "shiso-upload-*/"
                                                        (uiop:temporary-directory))))
                    "No temporary directory is left behind"))))

(define-test wrap-uploads-handles-a-multipart-body-with-no-parts ()
  (let ((env (th:make-test-env "/upload" :method :post
                                         :body (format nil "--b--~C~C" #\Return #\Newline)
                                         :content-type "multipart/form-data; boundary=b")))
    (assert-equal 200 (first (run-uploads env
                                          (lambda (env)
                                            (th:with-request-env (env)
                                              (assert-equal nil (shiso:request-files "file"))
                                              (assert-equal nil (req:request-body-parameters
                                                                 shiso:*request*)))
                                            '(200 () ("ok"))))))))

(define-test csrf-reads-the-token-of-a-multipart-body-after-wrap-uploads ()
  (let* ((session (make-hash-table :test 'equal))
         (token (setf (gethash "_csrf_token" session) "a-secret-token"))
         (app (funcall lack/middleware/csrf:*lack-middleware-csrf* #'echo-app))
         (wrapped (shiso/uploads:wrap-uploads app)))
    (flet ((post (csrf)
             (multiple-value-bind (body type)
                 (th:multipart-body `(("_csrf_token" . ,csrf)
                                      ("file" "a.txt" "text/plain" "alpha")))
               (let ((env (th:make-test-env "/upload" :method :post :body body
                                                      :content-type type
                                                      :session session)))
                 (shiso:with-settings (:uploads/max-request-bytes 100000)
                   (first (funcall wrapped env)))))))
      (assert-equal 200 (post token))
      (assert-equal 400 (post "wrong")))))

(define-test the-request-limit-is-a-setting ()
  (shiso:with-settings ()
    (assert-equal 10485760 (almighty-settei:setting :uploads/max-request-bytes))
    (assert-error 'error (setf (almighty-settei:setting :uploads/max-request-bytes) 0))
    (assert-error 'error (setf (almighty-settei:setting :uploads/url-prefix) "media/"))
    (assert-equal "https://cdn.example.com/m/"
                  (setf (almighty-settei:setting :uploads/url-prefix)
                        "https://cdn.example.com/m/"))))

;;; Validators ----------------------------------------------------------------

(defun check (validator upload)
  "The errors that the validator designator VALIDATOR finds in UPLOAD."
  (val:run-validators (list validator) upload))

(defun upload (bytes &key (filename "a.bin") content-type)
  (shiso:make-uploaded-file-from-octets bytes :filename filename :content-type content-type))

(define-test max-file-size-checks-the-length ()
  (assert-false (check '(shiso:max-file-size 10) (upload (patterned-octets 10))))
  (assert-equal 1 (length (check '(shiso:max-file-size 10) (upload (patterned-octets 11)))))
  (assert-false (check '(shiso:min-file-size 10) (upload (patterned-octets 10))))
  (assert-equal 1 (length (check '(shiso:min-file-size 10) (upload (patterned-octets 9))))))

(define-test file-size-messages-say-the-size-in-words ()
  (assert-equal "10 MB" (shiso/uploads:format-file-size (* 10 1024 1024)))
  (assert-equal "512 KB" (shiso/uploads:format-file-size (* 512 1024)))
  (assert-equal "1.5 KB" (shiso/uploads:format-file-size 1536))
  (assert-equal "100 bytes" (shiso/uploads:format-file-size 100))
  (assert-equal "1 byte" (shiso/uploads:format-file-size 1))
  (assert-equal "The file must be 10 MB or smaller."
                (first (check `(shiso:max-file-size ,(* 10 1024 1024))
                              (upload (make-array (1+ (* 10 1024 1024))
                                                  :element-type '(unsigned-byte 8)))))))

(define-test allowed-extensions-ignores-case-and-dots ()
  (let ((validator '(shiso:allowed-extensions ("PDF" ".txt"))))
    (assert-false (check validator (upload (octets 1) :filename "a.pdf")))
    (assert-false (check validator (upload (octets 1) :filename "A.PDF")))
    (assert-false (check validator (upload (octets 1) :filename "notes.TXT")))
    (assert-equal 1 (length (check validator (upload (octets 1) :filename "a.exe"))))
    (assert-equal 1 (length (check validator (upload (octets 1) :filename "noextension"))))
    (assert-equal "The file must be one of these types: pdf, txt."
                  (first (check validator (upload (octets 1) :filename "a.exe"))))))

(define-test allowed-content-types-matches-exact-types-and-wildcards ()
  (let ((exact '(shiso:allowed-content-types ("application/pdf" "text/plain")))
        (images '(shiso:allowed-content-types ("image/*"))))
    (assert-false (check exact (upload (text-octets "%PDF-1.4") :content-type "application/pdf")))
    (assert-false (check exact (upload (text-octets "hello") :content-type "text/plain")))
    (assert-equal 1 (length (check exact (upload (text-octets "hello") :content-type "text/csv"))))
    (assert-false (check images (upload (jpeg-octets) :content-type "image/jpeg")))
    (assert-false (check images (upload (png-octets) :content-type "image/png")))
    (assert-equal 1 (length (check images (upload (text-octets "hello") :content-type "text/plain"))))
    (assert-equal 1 (length (check images (upload (text-octets "hello")))) "No type at all")))

(define-test allowed-content-types-rejects-a-spoofed-header ()
  (let ((images '(shiso:allowed-content-types ("image/*")))
        (spoofed (upload (text-octets "%PDF-1.4 not an image") :content-type "image/png")))
    (assert-equal 1 (length (check images spoofed)))
    (assert-false (check '(shiso:allowed-content-types ("image/*") :sniff nil) spoofed)
                  "Without sniffing the header counts")
    (assert-false (check '(shiso:allowed-content-types ("application/pdf")) spoofed)
                  "The bytes say it is a PDF")))

(define-test allowed-content-types-trusts-the-header-for-container-formats ()
  (let ((docx '(shiso:allowed-content-types
                ("application/vnd.openxmlformats-officedocument.wordprocessingml.document")))
        (zip-bytes (octets 80 75 3 4 20 0 0 0)))
    (assert-false (check docx (upload zip-bytes
                                      :content-type "application/vnd.openxmlformats-officedocument.wordprocessingml.document")))
    (assert-equal 1 (length (check docx (upload zip-bytes :content-type "text/plain"))))))

(define-test valid-image-checks-the-first-bytes ()
  (assert-false (check '(shiso:valid-image) (upload (jpeg-octets) :filename "a.jpg")))
  (assert-false (check '(shiso:valid-image) (upload (png-octets) :filename "a.png")))
  (assert-false (check '(shiso:valid-image) (upload (text-octets "GIF89a......") :filename "a.gif")))
  (assert-false (check '(shiso:valid-image) (upload (text-octets "RIFF....WEBPVP8 ") :filename "a.webp")))
  (assert-equal 1 (length (check '(shiso:valid-image)
                                 (upload (text-octets "<svg xmlns=\"x\"/>") :filename "a.svg"
                                                                           :content-type "image/svg+xml"))))
  (assert-equal 1 (length (check '(shiso:valid-image)
                                 (upload (text-octets "plain text") :filename "a.jpg"
                                                                    :content-type "image/jpeg"))))
  (assert-false (check '(shiso:valid-image :formats (:svg))
                       (upload (text-octets "<svg xmlns=\"x\"/>") :filename "a.svg")))
  (assert-equal 1 (length (check '(shiso:valid-image :formats (:jpeg :png :webp :tiff))
                                 (upload (text-octets "GIF89a......") :filename "a.gif"))))
  (assert-error 'error (val:resolve-validator '(shiso:valid-image :formats (:bmp)))))

(define-test file-validators-take-their-own-message ()
  (assert-equal "Too big."
                (first (check '(shiso:max-file-size 1 :message "Too big.")
                              (upload (octets 1 2 3))))))

(define-test file-validators-pass-other-values-over ()
  ;; A validator of a type checks only values of it.
  (assert-false (check '(shiso:max-file-size 1) "a string"))
  (assert-false (check '(shiso:valid-image) nil)))

(define-test file-size-limits-that-contradict-are-an-error ()
  (assert-error 'val:validator-contradiction
                (val:check-bounds '(:a "model" :b)
                                  '((shiso:min-file-size 100) (shiso:max-file-size 10))))
  (assert-false (val:check-bounds '(:a "model" :b)
                                  '((shiso:min-file-size 10) (shiso:max-file-size 100)))))

(define-test file-validators-on-a-text-field-are-an-error ()
  (assert-error 'val:validator-contradiction
                (val:check-value-type '(:a "model" :b) '((shiso:max-file-size 100)) 'string))
  (assert-false (val:check-value-type '(:a "model" :b) '((shiso:max-file-size 100))
                                      'shiso:uploaded-file)))

;;; WRAP-UPLOADS: edges -------------------------------------------------------

(define-test wrap-uploads-reads-headers-that-cross-the-edge-of-a-chunk ()
  ;; The headers of the second part start at every offset around 64 KiB.
  (let ((failures '()))
    (loop for size from 65380 to 65540
          do (let ((env (multipart-env
                         `(("a" "a.bin" "application/octet-stream" ,(patterned-octets size))
                           ("b" "b.bin" "application/octet-stream" ,(jpeg-octets 100)))))
                   (sizes nil))
               (run-uploads env (lambda (env)
                                  (th:with-request-env (env)
                                    (setf sizes (list (shiso:uploaded-file-size
                                                       (shiso:request-file "a"))
                                                      (shiso:uploaded-file-size
                                                       (shiso:request-file "b")))))
                                  '(200 () ("ok"))))
               (unless (equal sizes (list size 100))
                 (push size failures))))
    (assert-equal nil failures)))

(define-test wrap-uploads-reads-filenames-with-semicolons-and-japanese ()
  (let ((env (multipart-env `(("file" "a;b=c.txt" "text/plain" "x")
                              ("other" ,(format nil "~C~C.jpg" (code-char #x5199) (code-char #x771F))
                                       "image/jpeg" "y"))))
        (names nil))
    (run-uploads env (lambda (env)
                       (th:with-request-env (env)
                         (setf names (list (shiso:uploaded-file-filename (shiso:request-file "file"))
                                           (shiso:uploaded-file-filename (shiso:request-file "other")))))
                       '(200 () ("ok"))))
    (assert-equal (list "a;b=c.txt" (format nil "~C~C.jpg" (code-char #x5199) (code-char #x771F)))
                  names)))

(define-test wrap-uploads-reads-text-fields-as-utf-8 ()
  (let ((env (multipart-env `(("title" . ,(format nil "~C~C" (code-char #x65E5) (code-char #x672C)))
                              ("empty" . "")
                              ("body" . ,(format nil "line one~C~Cline two" #\Return #\Newline)))))
        (params nil))
    (run-uploads env (lambda (env)
                       (th:with-request-env (env)
                         (setf params (req:request-body-parameters shiso:*request*)))
                       '(200 () ("ok"))))
    (assert-equal (format nil "~C~C" (code-char #x65E5) (code-char #x672C))
                  (cdr (assoc "title" params :test #'string=)))
    (assert-equal "" (cdr (assoc "empty" params :test #'string=)))
    (assert-equal (format nil "line one~C~Cline two" #\Return #\Newline)
                  (cdr (assoc "body" params :test #'string=)))))

(define-test wrap-uploads-keeps-a-file-that-contains-its-own-boundary-prefix ()
  (let* ((tricky (text-octets (format nil "abc~C~C--~C~C--shiso-test~C~C-- not the end"
                                      #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
         (env (multipart-env `(("file" "t.bin" "application/octet-stream" ,tricky))))
         (seen nil))
    (run-uploads env (lambda (env)
                       (th:with-request-env (env)
                         (setf seen (shiso:uploaded-file-octets (shiso:request-file "file"))))
                       '(200 () ("ok"))))
    (assert-equalp tricky seen)))

(define-test wrap-uploads-refuses-a-text-field-over-1-mib ()
  (let ((env (multipart-env `(("note" . ,(make-string 1100000 :initial-element #\a))))))
    (assert-equal 413 (http-status-of
                       (lambda () (run-uploads env #'echo-app :limit 5000000))))))

(define-test wrap-uploads-reads-an-upload-sent-in-pieces-from-a-file ()
  ;; A body that arrives as a file stream, as Woo hands over a big one.
  (th:with-temp-dir (dir)
    (multiple-value-bind (body type)
        (th:multipart-body `(("file" "big.bin" "application/octet-stream"
                                     ,(patterned-octets 300000))))
      (let ((path (merge-pathnames "body.raw" dir)))
        (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
          (write-sequence body out))
        (with-open-file (in path :element-type '(unsigned-byte 8))
          (let ((env (th:make-test-env "/upload" :method :post :content-type type)))
            (setf (getf env :raw-body) in
                  (getf env :content-length) (length body)
                  (getf env :content-type) type)
            (let ((size nil))
              (run-uploads env (lambda (env)
                                 (th:with-request-env (env)
                                   (setf size (shiso:uploaded-file-size (shiso:request-file "file"))))
                                 '(200 () ("ok"))))
              (assert-equal 300000 size))))))))

;;; Storage -------------------------------------------------------------------

(defmacro with-local-storage ((dir) &body body)
  "Run BODY with the LOCAL backend writing under the fresh directory DIR."
  `(th:with-temp-dir (,dir :prefix "shiso-uploads-test")
     (shiso:with-settings (:uploads/backend :local :uploads/root ,dir
                           :uploads/url-prefix "/media/")
       ,@body)))

(defmacro with-memory-storage (() &body body)
  "Run BODY with a fresh MEMORY backend."
  `(let ((shiso:*storage-backend* (make-instance 'shiso:memory-storage-backend)))
     ,@body))

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun stream-octets (stream)
  (let ((out (flex:make-in-memory-output-stream))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop for count = (read-sequence buffer stream)
          while (plusp count)
          do (write-sequence buffer out :end count))
    (flex:get-output-stream-sequence out)))

(define-test local-storage-writes-under-a-generated-key ()
  (with-local-storage (dir)
    (let* ((bytes (jpeg-octets 500))
           (key (shiso:store-upload (upload bytes :filename "Holiday.JPG") :prefix "photos/")))
      (assert-true (cl-ppcre:scan "^photos/[0-9]{4}/[0-9]{2}/[0-9a-f]{16}\\.jpg$" key)
                   key)
      (assert-true (shiso:upload-exists-p key))
      (assert-equalp bytes (read-file-octets (merge-pathnames key dir)))
      (assert-equalp bytes (read-file-octets (shiso:upload-pathname key)))
      (with-open-stream (in (shiso:open-upload key))
        (assert-equalp bytes (stream-octets in))))))

(define-test generated-keys-do-not-use-the-client-filename-and-do-not-repeat ()
  (with-memory-storage ()
    (let ((keys (loop repeat 50
                      collect (shiso:store-upload (upload (octets 1)
                                                          :filename "../../etc/passwd.txt")))))
      (assert-equal 50 (length (remove-duplicates keys :test #'string=)))
      (dolist (key keys)
        (assert-true (cl-ppcre:scan "^[0-9]{4}/[0-9]{2}/[0-9a-f]{16}\\.txt$" key) key)))
    (assert-true (cl-ppcre:scan "^[0-9]{4}/[0-9]{2}/[0-9a-f]{16}$"
                                (shiso:store-upload (upload (octets 1) :filename "README"))))))

(define-test store-upload-takes-any-source ()
  (with-local-storage (dir)
    (let ((bytes (patterned-octets 3000)))
      (flet ((stored (source &rest options)
               (read-file-octets (merge-pathnames
                                  (apply #'shiso:store-upload source options) dir))))
        (assert-equalp bytes (stored bytes :filename "a.bin"))
        (assert-equalp bytes (stored (flex:make-in-memory-input-stream bytes) :filename "a.bin"))
        (th:with-temp-dir (other)
          (let ((file (merge-pathnames "source.dat" other)))
            (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
              (write-sequence bytes out))
            (assert-equalp bytes (stored file))
            (assert-true (cl-ppcre:scan "\\.dat$" (shiso:store-upload file)))))))))

(define-test store-upload-accepts-a-key-or-a-function-for-one ()
  (with-local-storage (dir)
    (assert-equal "photos/42/original.jpg"
                  (shiso:store-upload (upload (jpeg-octets)) :key "photos/42/original.jpg"))
    (assert-true (probe-file (merge-pathnames "photos/42/original.jpg" dir)))
    (assert-equal "docs/a.txt-1"
                  (shiso:store-upload (upload (octets 1) :filename "a.txt")
                                      :key (lambda (upload)
                                             (format nil "docs/~A-1"
                                                     (shiso:uploaded-file-filename upload)))))
    ;; The same key replaces the file.
    (shiso:store-upload (upload (octets 9 9)) :key "photos/42/original.jpg")
    (assert-equalp (octets 9 9) (read-file-octets (merge-pathnames "photos/42/original.jpg" dir)))))

(define-test storage-rejects-keys-that-could-leave-the-root ()
  (with-local-storage (dir)
    (let ((outside (merge-pathnames "../outside.txt" dir)))
      (declare (ignorable outside))
      (dolist (key (list "../outside.txt" "a/../../outside.txt" "/etc/passwd" "~/x"
                         "a/~b" "a\\b" (format nil "a~Cb" (code-char 0)) "SYS:foo" "a*b"
                         "a?b" "a//b" "" "." ".." "a/./b" "a b" "a%2e%2e/b" "café"))
        (assert-error 'shiso:upload-invalid-key
                      (shiso:store-upload (upload (octets 1)) :key key) key)
        (assert-error 'shiso:upload-invalid-key (shiso:open-upload key) key)
        (assert-error 'shiso:upload-invalid-key (shiso:delete-upload key) key)
        (assert-error 'shiso:upload-invalid-key (shiso:upload-exists-p key) key)
        (assert-error 'shiso:upload-invalid-key (shiso:upload-pathname key) key)
        (assert-error 'shiso:upload-invalid-key (shiso:upload-url key) key))
      (assert-error 'shiso:upload-invalid-key
                    (shiso:store-upload (upload (octets 1)) :prefix "../up"))
      (assert-error 'shiso:upload-invalid-key
                    (shiso:store-upload (upload (octets 1)) :key (lambda (u) (declare (ignore u)) "../x")))
      (assert-false (probe-file (merge-pathnames "../outside.txt" dir))))))

(define-test local-storage-delete-removes-only-the-file ()
  (with-local-storage (dir)
    (let ((outside (merge-pathnames "keep.txt" (uiop:pathname-parent-directory-pathname dir))))
      (unwind-protect
           (progn
             (with-open-file (out outside :direction :output :if-exists :supersede)
               (write-string "keep" out))
             (let ((key (shiso:store-upload (upload (octets 1)) :prefix "x")))
               (assert-true (shiso:delete-upload key))
               (assert-false (shiso:upload-exists-p key))
               (assert-false (shiso:delete-upload key) "A second delete finds nothing")
               (assert-true (probe-file (merge-pathnames "x/" dir)) "The directory stays")
               (assert-error 'shiso:upload-invalid-key (shiso:delete-upload "../keep.txt"))
               (assert-true (probe-file outside))))
        (uiop:delete-file-if-exists outside)))))

(define-test local-storage-stays-inside-its-root ()
  (with-local-storage (dir)
    (th:with-temp-dir (outside)
      (with-open-file (out (merge-pathnames "secret.txt" outside) :direction :output)
        (write-string "secret" out))
      (ensure-directories-exist (merge-pathnames "a/" dir))
      (sb-posix:symlink (namestring (merge-pathnames "secret.txt" outside))
                        (namestring (merge-pathnames "a/link.txt" dir)))
      (sb-posix:symlink (namestring outside)
                        (string-right-trim "/" (namestring (merge-pathnames "b" dir))))
      (dolist (key '("a/link.txt" "b/secret.txt"))
        (assert-false (shiso/uploads:open-upload key) key)
        (assert-false (shiso/uploads:upload-pathname key) key)
        (assert-false (shiso/uploads:upload-exists-p key) key)
        (assert-false (shiso/uploads:delete-upload key) key))
      (assert-error 'error (shiso/uploads:store-upload (patterned-octets 5) :key "b/new.bin"))
      (assert-false (probe-file (merge-pathnames "new.bin" outside)))
      (assert-true (probe-file (merge-pathnames "secret.txt" outside)))
      ;; A link between two places inside is fine.
      (shiso/uploads:store-upload (patterned-octets 5) :key "c/new.bin")
      (sb-posix:symlink (namestring (merge-pathnames "c/new.bin" dir))
                        (namestring (merge-pathnames "a/inside.bin" dir)))
      (assert-true (shiso/uploads:upload-exists-p "a/inside.bin")))))

(define-test local-storage-write-is-atomic ()
  (with-local-storage (dir)
    (let ((key (shiso:store-upload (upload (octets 1 2 3)) :key "d/file.bin")))
      ;; A source that can't be read leaves the old file, and no temporary one.
      (assert-error 'shiso:upload-storage-error
                    (shiso:store-upload (merge-pathnames "no-such-source.dat" dir) :key key))
      (assert-equalp (octets 1 2 3) (read-file-octets (merge-pathnames key dir)))
      (assert-equal 1 (length (directory (merge-pathnames "d/*.*" dir)))
                    "Only the file itself is in the directory"))
    (shiso:store-upload (upload (octets 1)) :key "d/file2")
    (assert-equal '("file.bin" "file2")
                  (sort (mapcar #'file-namestring (directory (merge-pathnames "d/*.*" dir)))
                        #'string<)
                  "A key without an extension doesn't gain .tmp")))

(define-test local-storage-url-uses-the-prefix ()
  (with-local-storage (dir)
    (assert-equal "/media/photos/a.jpg" (shiso:upload-url "photos/a.jpg"))
    (shiso:with-settings (:uploads/url-prefix "https://cdn.example.com/m")
      (assert-equal "https://cdn.example.com/m/photos/a.jpg" (shiso:upload-url "photos/a.jpg")))))

(define-test open-upload-and-pathname-answer-nil-for-a-missing-file ()
  (with-local-storage (dir)
    (assert-false (shiso:open-upload "no/such.txt"))
    (assert-false (shiso:upload-pathname "no/such.txt"))
    (assert-false (shiso:upload-exists-p "no/such.txt"))))

(define-test memory-storage-keeps-bytes-and-type-by-key ()
  (with-memory-storage ()
    (let ((key (shiso:store-upload (upload (patterned-octets 20) :filename "a.pdf"
                                                                 :content-type "application/pdf"))))
      (assert-true (shiso:upload-exists-p key))
      (assert-false (shiso:upload-pathname key) "Memory keeps no file")
      (assert-equal "application/pdf" (shiso:storage-content-type (shiso:current-storage-backend) key))
      (assert-equalp (patterned-octets 20) (stream-octets (shiso:open-upload key)))
      (assert-equal (list key) (shiso:memory-storage-keys))
      (assert-true (shiso:delete-upload key))
      (assert-false (shiso:delete-upload key))
      (assert-false (shiso:upload-exists-p key))
      (shiso:store-upload (octets 1) :key "b/b.bin")
      (shiso:store-upload (octets 1) :key "a/a.bin")
      (assert-equal '("a/a.bin" "b/b.bin") (shiso:memory-storage-keys))
      (shiso:clear-memory-storage)
      (assert-equal nil (shiso:memory-storage-keys)))))

(define-test the-backend-follows-the-setting-and-can-be-overridden ()
  (let ((shiso:*storage-backend* nil))
    (shiso:with-settings (:uploads/backend :memory)
      (assert-true (typep (shiso:current-storage-backend) 'shiso:memory-storage-backend)))
    (shiso:with-settings (:uploads/backend :local)
      (assert-true (typep (shiso:current-storage-backend) 'shiso:local-storage-backend)))
    (let ((shiso:*storage-backend* (make-instance 'shiso:local-storage-backend)))
      (shiso:with-settings (:uploads/backend :memory)
        (assert-true (typep (shiso:current-storage-backend) 'shiso:local-storage-backend))))))

;;; Transactions --------------------------------------------------------------

(define-test an-upload-transaction-keeps-new-files-and-deletes-replaced-ones-on-return ()
  (with-memory-storage ()
    (let ((old (shiso:store-upload (octets 1) :key "old.bin"))
          (new nil))
      (shiso/uploads:call-with-upload-transaction
       (lambda ()
         (setf new (shiso:store-upload (octets 2) :key "new.bin"))
         (shiso:delete-upload old)
         (assert-true (shiso:upload-exists-p old) "The old file stays until the commit")
         (assert-true (shiso:upload-exists-p new) "The new one is written at once")))
      (assert-false (shiso:upload-exists-p old))
      (assert-true (shiso:upload-exists-p new)))))

(define-test an-upload-transaction-removes-new-files-and-keeps-old-ones-on-error ()
  (with-memory-storage ()
    (let ((old (shiso:store-upload (octets 1) :key "old.bin")))
      (assert-error 'error
                    (shiso/uploads:call-with-upload-transaction
                     (lambda ()
                       (shiso:store-upload (octets 2) :key "new.bin")
                       (shiso:delete-upload old)
                       (error "the request failed"))))
      (assert-true (shiso:upload-exists-p old))
      (assert-false (shiso:upload-exists-p "new.bin")))))

(define-test an-upload-transaction-treats-a-non-local-exit-as-a-rollback ()
  (with-memory-storage ()
    (block leave
      (shiso/uploads:call-with-upload-transaction
       (lambda ()
         (shiso:store-upload (octets 2) :key "new.bin")
         (return-from leave))))
    (assert-false (shiso:upload-exists-p "new.bin"))))

(define-test an-upload-transaction-survives-a-failed-delete-after-commit ()
  (with-memory-storage ()
    (shiso:store-upload (octets 1) :key "old.bin")
    (th:with-stubbed-functions ((shiso:storage-delete
                                 (lambda (&rest args) (declare (ignore args)) (error "disk gone"))))
      (let ((*error-output* (make-broadcast-stream)))
        (assert-equal :done
                      (shiso/uploads:call-with-upload-transaction
                       (lambda ()
                         (shiso:delete-upload "old.bin")
                         :done)))))))

(define-test uploads-outside-a-transaction-act-at-once ()
  (with-memory-storage ()
    (shiso:store-upload (octets 1) :key "a.bin")
    (assert-true (shiso:delete-upload "a.bin"))
    (assert-false (shiso:upload-exists-p "a.bin"))))

(defun post-env (path)
  (th:make-test-env path :method :post :body "x=1"))

(defun call-atomic (app env)
  (funcall (shiso/server::wrap-atomic-requests app) env))

(define-test a-failed-post-leaves-no-file-behind-and-keeps-the-old-one ()
  (with-memory-storage ()
    (th:with-memory-db ()
      (let ((old (shiso:store-upload (octets 1) :key "avatar/old.png")))
        (assert-error 'error
                      (call-atomic (lambda (env)
                                     (declare (ignore env))
                                     (shiso:store-upload (octets 2) :key "avatar/new.png")
                                     (shiso:delete-upload old)
                                     (error "boom"))
                                   (post-env "/profile")))
        (assert-equal (list old) (shiso:memory-storage-keys))))))

(define-test a-successful-post-keeps-the-new-file-and-drops-the-old-one ()
  (with-memory-storage ()
    (th:with-memory-db ()
      (let ((old (shiso:store-upload (octets 1) :key "avatar/old.png")))
        (call-atomic (lambda (env)
                       (declare (ignore env))
                       (shiso:store-upload (octets 2) :key "avatar/new.png")
                       (shiso:delete-upload old)
                       '(200 () ("ok")))
                     (post-env "/profile"))
        (assert-equal '("avatar/new.png") (shiso:memory-storage-keys))))))

(define-test a-get-request-stores-files-at-once ()
  (with-memory-storage ()
    (th:with-memory-db ()
      (call-atomic (lambda (env)
                     (declare (ignore env))
                     (shiso:store-upload (octets 2) :key "x.bin")
                     '(200 () ("ok")))
                   (th:make-test-env "/"))
      (assert-equal '("x.bin") (shiso:memory-storage-keys)))))

;;; Serving -------------------------------------------------------------------

(defun response-header-value (response name)
  (getf (second response) name))

(define-test file-response-sends-a-stored-file-safely ()
  (with-memory-storage ()
    (let* ((bytes (jpeg-octets 300))
           (key (shiso:store-upload (upload bytes :filename "a.jpg" :content-type "image/jpeg")))
           (response (shiso:file-response key)))
      (assert-equal 200 (first response))
      (assert-equal "image/jpeg" (response-header-value response :content-type))
      (assert-equal "nosniff" (response-header-value response :x-content-type-options))
      (assert-equal 300 (response-header-value response :content-length))
      (assert-false (response-header-value response :content-disposition))
      (assert-equalp bytes (third response)))))

(define-test file-response-takes-the-type-from-the-extension-when-none-is-stored ()
  (with-memory-storage ()
    (shiso:store-upload (octets 1 2) :key "docs/a.pdf")
    (shiso:store-upload (octets 1 2) :key "docs/b.txt")
    (shiso:store-upload (octets 1 2) :key "docs/c.unknownext")
    (assert-equal "application/pdf"
                  (response-header-value (shiso:file-response "docs/a.pdf") :content-type))
    (assert-equal "text/plain; charset=utf-8"
                  (response-header-value (shiso:file-response "docs/b.txt") :content-type))
    (assert-equal "application/octet-stream"
                  (response-header-value (shiso:file-response "docs/c.unknownext") :content-type))
    (assert-equal "text/csv; charset=utf-8"
                  (response-header-value (shiso:file-response "docs/a.pdf" :content-type "text/csv")
                                         :content-type))))

(define-test file-response-makes-active-types-downloads ()
  (with-memory-storage ()
    (dolist (key '("a.html" "b.svg" "c.js" "d.xhtml" "e.xml"))
      (shiso:store-upload (text-octets "<script>alert(1)</script>") :key key))
    (dolist (key '("a.html" "b.svg" "c.js" "e.xml"))
      (let ((response (shiso:file-response key)))
        (assert-equal "attachment" (response-header-value response :content-disposition) key)
        (assert-equal "nosniff" (response-header-value response :x-content-type-options))))
    (assert-equal "inline" (response-header-value (shiso:file-response "b.svg" :disposition :inline)
                                                  :content-disposition))
    (assert-equal "attachment"
                  (response-header-value (shiso:file-response "b.svg" :disposition :attachment)
                                         :content-disposition))))

(define-test file-response-cleans-the-filename-for-the-header ()
  (with-memory-storage ()
    (shiso:store-upload (octets 1) :key "a.pdf")
    (flet ((disposition (&rest options)
             (response-header-value (apply #'shiso:file-response "a.pdf" options)
                                    :content-disposition)))
      (assert-equal "attachment; filename=\"invoice-7.pdf\""
                    (disposition :disposition :attachment :filename "invoice-7.pdf"))
      (assert-equal "inline; filename=\"invoice-7.pdf\"" (disposition :filename "invoice-7.pdf")
                    "A name without a disposition is inline")
      (let ((header (disposition :disposition :attachment
                                 :filename (format nil "a~C~Cb\"c/d\\e.pdf" #\Return #\Newline))))
        (assert-equal "attachment; filename=\"abcde.pdf\"" header)
        (assert-false (find #\Return header))
        (assert-false (find #\Newline header)))
      (let ((header (disposition :disposition :attachment
                                 :filename (format nil "~C~C.pdf" (code-char #x8acb) (code-char #x6c42)))))
        (assert-true (search "filename=\"__.pdf\"" header))
        (assert-true (search "filename*=UTF-8''%E8%AB%8B%E6%B1%82.pdf" header) header)))))

(define-test file-response-sets-cache-control ()
  (with-memory-storage ()
    (shiso:store-upload (octets 1) :key "p.jpg")
    (assert-equal "public, max-age=31536000, immutable"
                  (response-header-value
                   (shiso:file-response "p.jpg" :cache-control "public, max-age=31536000, immutable")
                   :cache-control))))

(define-test file-response-refuses-bad-keys-and-reports-missing-files ()
  (with-memory-storage ()
    (dolist (key '("../etc/passwd" "/etc/passwd" "a/../b" "" "a\\b" "~root/x" "SYS:x"))
      (assert-equal 400 (http-status-of (lambda () (shiso:file-response key))) key))
    (assert-equal 404 (http-status-of (lambda () (shiso:file-response "no/such/file.jpg"))))))

(define-test file-response-sends-a-local-file-by-path ()
  (with-local-storage (dir)
    (let* ((bytes (patterned-octets 777))
           (key (shiso:store-upload (upload bytes :filename "a.png"))))
      (let ((response (shiso:file-response key :cache-control "max-age=60")))
        (assert-equal 200 (first response))
        (assert-equal "image/png" (response-header-value response :content-type))
        (assert-equal 777 (response-header-value response :content-length))
        (assert-equal "nosniff" (response-header-value response :x-content-type-options))
        (assert-true (response-header-value response :last-modified))
        (assert-true (pathnamep (third response)))
        (assert-equalp bytes (read-file-octets (third response))))
      (assert-equal 404 (http-status-of (lambda () (shiso:file-response "nope/x.png")))))))

(define-test file-response-answers-304-to-a-fresh-copy ()
  (with-local-storage (dir)
    (let ((key (shiso:store-upload (upload (octets 1 2 3) :filename "a.png"))))
      (let* ((first (shiso:file-response key))
             (env (th:make-test-env "/media/x" :headers (list "if-modified-since"
                                                              (response-header-value first :last-modified)))))
        (th:with-request-env (env)
          (let ((response (shiso:file-response key)))
            (assert-equal 304 (first response))
            (assert-equal "nosniff" (response-header-value response :x-content-type-options))))))))

(defun mounted-uploads (prefix)
  "The shiso-uploads module mounted at PREFIX, over an app that answers 418."
  (funcall (shiso/routing:make-module-mount-middleware prefix :shiso-uploads)
           (lambda (env) (declare (ignore env)) '(418 () ("not here")))))

(define-test the-shiso-uploads-module-serves-under-its-mount ()
  (with-memory-storage ()
    (shiso:store-upload (jpeg-octets 50) :key "photos/2026/12/abc.jpg")
    (let ((response (funcall (mounted-uploads "/media")
                             (th:make-test-env "/media/photos/2026/12/abc.jpg"))))
      (assert-equal 200 (first response))
      (assert-equal "image/jpeg" (response-header-value response :content-type))
      (assert-equal "nosniff" (response-header-value response :x-content-type-options)))
    (assert-equal 404 (http-status-of
                       (lambda () (funcall (mounted-uploads "/media")
                                           (th:make-test-env "/media/photos/missing.jpg")))))
    (assert-equal 400 (http-status-of
                       (lambda () (funcall (mounted-uploads "/media")
                                           (th:make-test-env "/media/a/../../secret")))))
    (assert-equal 418 (first (funcall (mounted-uploads "/media") (th:make-test-env "/other/x.jpg")))
                  "Paths outside the mount fall through")))

;;; File fields in models and changesets ----------------------------------------

(defmacro with-photo-model (&body body)
  "Define PHOTO-RECORD in a fresh registry, with the MEMORY backend and a
database. TITLE is text, PHOTO is a required file, ATTACHMENT an optional one."
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model photo-record
             ((title :field-type :char :max-length 40)
              (photo :field-type :file :upload-to "photos/"
                     :validators ((shiso:allowed-extensions '("jpg" "png"))
                                  (shiso:max-file-size 5120)))
              (attachment :field-type (or :file :null) :blankp t :upload-to "files"))))
     (th:with-memory-db (:tables (photo-record))
       (with-memory-storage ()
         ,@body))))

(cs:define-changeset photo-changeset ()
  (:model photo-record))

(defun save-photo (&key (title "Trip") (photo (upload (jpeg-octets 200) :filename "Beach.JPG"))
                        attachment instance extra)
  "Cast, validate and save a PHOTO-CHANGESET. Return the changeset and the record."
  (let ((changeset (cs:cast 'photo-changeset
                            :data (append (list (cons "title" title) (cons "photo" photo))
                                          (and attachment (list (cons "attachment" attachment)))
                                          extra)
                            :instance instance)))
    (if (cs:validate-changeset changeset)
        (values changeset (cs:save-changeset changeset))
        (values changeset nil))))

(define-test a-file-field-type-makes-a-varchar-column-and-a-file-widget ()
  (with-photo-model
    (let ((field (shiso:model-field 'photo-record 'photo)))
      (assert-equal '(:varchar 500) (shiso:field-col-type field))
      (assert-equal :file (shiso:field-widget field))
      (assert-equal "photos/" (shiso:field-upload-to field)))
    (assert-equal "files" (shiso:field-upload-to (shiso:model-field 'photo-record 'attachment)))
    (assert-true (shiso:field-blankp (shiso:model-field 'photo-record 'attachment)))
    (assert-false (shiso:field-upload-to (shiso:model-field 'photo-record 'title)))))

(define-test a-file-field-rejects-text-validators ()
  (th:with-isolated-registries (:models)
    (assert-error 'shiso:validator-contradiction
                  (eval '(shiso:define-model bad-file-record
                          ((photo :field-type :file :validators ((shiso:max-length 10)))))))))

(define-test saving-a-new-record-stores-the-upload-and-keeps-its-key ()
  (with-photo-model
    (multiple-value-bind (changeset record) (save-photo)
      (assert-true (cs:changeset-validp changeset))
      (let ((key (slot-value record (find-symbol "PHOTO" :shiso/t/uploads))))
        (assert-true (stringp key))
        (assert-true (cl-ppcre:scan "^photos/[0-9]{4}/[0-9]{2}/[0-9a-f]{16}\\.jpg$" key) key)
        (assert-true (shiso:upload-exists-p key))
        (assert-equal (list key) (shiso:memory-storage-keys))
        ;; What the database holds is the key.
        (let ((reloaded (mito:find-dao 'photo-record :id (mito:object-id record))))
          (assert-equal key (slot-value reloaded (find-symbol "PHOTO" :shiso/t/uploads))))))))

(define-test an-invalid-upload-stores-nothing ()
  (with-photo-model
    (multiple-value-bind (changeset record)
        (save-photo :photo (upload (octets 1 2 3) :filename "evil.exe"))
      (assert-false record)
      (assert-equal 1 (length (cs:field-errors changeset 'photo)))
      (assert-equal nil (shiso:memory-storage-keys)))
    (multiple-value-bind (changeset record)
        (save-photo :photo (upload (patterned-octets 6000) :filename "big.jpg"))
      (declare (ignore record))
      (assert-equal '("The file must be 5 KB or smaller.") (cs:field-errors changeset 'photo))
      (assert-equal nil (shiso:memory-storage-keys)))
    ;; Another field's error also stops the upload being stored.
    (multiple-value-bind (changeset record) (save-photo :title "")
      (assert-false record)
      (assert-true (cs:field-errors changeset 'title))
      (assert-equal nil (shiso:memory-storage-keys)))))

(define-test a-required-file-field-rejects-a-form-with-no-file ()
  (with-photo-model
    (dolist (photo (list nil (upload (octets) :filename "")
                         (list (flex:make-in-memory-input-stream (octets)) "" "application/octet-stream")))
      (multiple-value-bind (changeset record) (save-photo :photo photo)
        (assert-false record)
        (assert-equal 1 (length (cs:field-errors changeset 'photo)))
        (assert-equal nil (shiso:memory-storage-keys))))))

(define-test an-optional-file-field-may-stay-empty ()
  (with-photo-model
    (multiple-value-bind (changeset record) (save-photo :attachment nil)
      (assert-true (cs:changeset-validp changeset))
      (assert-false (slot-value record (find-symbol "ATTACHMENT" :shiso/t/uploads)))
      (assert-equal 1 (length (shiso:memory-storage-keys))))))

(define-test an-optional-file-field-uses-its-own-prefix ()
  (with-photo-model
    (multiple-value-bind (changeset record)
        (save-photo :attachment (upload (text-octets "hello") :filename "notes.txt"))
      (declare (ignore changeset))
      (assert-true (cl-ppcre:scan "^files/[0-9]{4}/[0-9]{2}/[0-9a-f]{16}\\.txt$"
                                  (slot-value record (find-symbol "ATTACHMENT" :shiso/t/uploads)))))))

(defun photo-slot (record name)
  (slot-value record (find-symbol name :shiso/t/uploads)))

(define-test editing-without-a-new-file-keeps-the-stored-one ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (key (photo-slot record "PHOTO")))
      (multiple-value-bind (changeset saved)
          (save-photo :title "Renamed" :photo nil :instance record)
        (assert-true (cs:changeset-validp changeset))
        (assert-equal key (photo-slot saved "PHOTO"))
        (assert-equal "Renamed" (photo-slot saved "TITLE"))
        (assert-equal (list key) (shiso:memory-storage-keys))
        (assert-equal key (photo-slot (mito:find-dao 'photo-record :id (mito:object-id saved))
                                      "PHOTO"))))))

(define-test editing-with-a-new-file-replaces-and-deletes-the-old-one ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (old (photo-slot record "PHOTO")))
      (multiple-value-bind (changeset saved)
          (save-photo :photo (upload (png-octets) :filename "new.png") :instance record)
        (assert-true (cs:changeset-validp changeset))
        (let ((new (photo-slot saved "PHOTO")))
          (assert-true (cl-ppcre:scan "\\.png$" new))
          (assert-false (equal old new))
          (assert-equal (list new) (shiso:memory-storage-keys)))))))

(define-test an-invalid-replacement-keeps-the-old-file ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (old (photo-slot record "PHOTO")))
      (multiple-value-bind (changeset saved)
          (save-photo :photo (upload (octets 1) :filename "x.exe") :instance record)
        (assert-false saved)
        (assert-true (cs:field-errors changeset 'photo))
        (assert-equal (list old) (shiso:memory-storage-keys))))))

(define-test the-clear-box-removes-an-optional-file ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo :attachment (upload (text-octets "x") :filename "a.txt"))))
           (old (photo-slot record "ATTACHMENT")))
      (assert-true old)
      (multiple-value-bind (changeset saved)
          (save-photo :photo nil :instance record :extra '(("attachment-clear" . "on")))
        (assert-true (cs:changeset-validp changeset))
        (assert-false (photo-slot saved "ATTACHMENT"))
        (assert-false (shiso:upload-exists-p old))
        (assert-equal 1 (length (shiso:memory-storage-keys)) "The photo stays")
        (assert-false (photo-slot (mito:find-dao 'photo-record :id (mito:object-id saved))
                                  "ATTACHMENT"))))))

(define-test the-clear-box-cannot-remove-a-required-file ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (old (photo-slot record "PHOTO")))
      (multiple-value-bind (changeset saved)
          (save-photo :photo nil :instance record :extra '(("photo-clear" . "on")))
        (assert-false saved)
        (assert-equal 1 (length (cs:field-errors changeset 'photo)))
        (assert-equal (list old) (shiso:memory-storage-keys))))))

(define-test a-new-file-wins-over-the-clear-box ()
  (with-photo-model
    (let ((record (nth-value 1 (save-photo :attachment (upload (text-octets "x") :filename "a.txt")))))
      (multiple-value-bind (changeset saved)
          (save-photo :photo nil :instance record
                      :attachment (upload (text-octets "y") :filename "b.txt")
                      :extra '(("attachment-clear" . "on")))
        (assert-true (cs:changeset-validp changeset))
        (assert-true (photo-slot saved "ATTACHMENT"))
        (assert-equal 2 (length (shiso:memory-storage-keys)))))))

(define-test the-cleaned-value-of-a-file-field-never-reaches-the-slot ()
  (with-photo-model
    (let ((record (nth-value 1 (save-photo :attachment (upload (text-octets "x") :filename "a.txt")))))
      (dolist (extra '(nil (("attachment-clear" . "on"))))
        (let ((saved (nth-value 1 (save-photo :photo nil :instance record :extra extra))))
          (assert-true (or (null (photo-slot saved "ATTACHMENT"))
                           (stringp (photo-slot saved "ATTACHMENT")))))))))

(define-test a-failed-save-deletes-the-files-it-stored ()
  (with-photo-model
    (let ((changeset (cs:cast 'photo-changeset
                              :data (list (cons "title" "T")
                                          (cons "photo" (upload (jpeg-octets 50) :filename "a.jpg"))))))
      (assert-true (cs:validate-changeset changeset))
      (th:with-stubbed-functions ((mito:save-dao (lambda (record)
                                                   (declare (ignore record))
                                                   (error "database is down"))))
        (assert-error 'error (cs:save-changeset changeset)))
      (assert-equal nil (shiso:memory-storage-keys)))))

(define-test a-failed-edit-keeps-the-old-file-and-drops-the-new-one ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (old (photo-slot record "PHOTO"))
           (changeset (cs:cast 'photo-changeset
                               :instance record
                               :data (list (cons "title" "T")
                                           (cons "photo" (upload (png-octets) :filename "n.png"))))))
      (assert-true (cs:validate-changeset changeset))
      (th:with-stubbed-functions ((mito:save-dao (lambda (record)
                                                   (declare (ignore record))
                                                   (error "database is down"))))
        (assert-error 'error (cs:save-changeset changeset)))
      (assert-equal (list old) (shiso:memory-storage-keys)))))

(define-test a-rollback-removes-the-file-of-a-saved-changeset ()
  (with-photo-model
    (assert-error 'error
                  (shiso/uploads:call-with-upload-transaction
                   (lambda ()
                     (save-photo)
                     (assert-equal 1 (length (shiso:memory-storage-keys)))
                     (error "later step failed"))))
    (assert-equal nil (shiso:memory-storage-keys))))

(define-test a-replaced-file-stays-when-the-transaction-rolls-back ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (old (photo-slot record "PHOTO")))
      (assert-error 'error
                    (shiso/uploads:call-with-upload-transaction
                     (lambda ()
                       (save-photo :photo (upload (png-octets) :filename "n.png") :instance record)
                       (error "later step failed"))))
      (assert-equal (list old) (shiso:memory-storage-keys)
                    "A rollback keeps the old file and drops the new one"))))

(define-test field-context-describes-a-file-field ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (key (photo-slot record "PHOTO"))
           (changeset (cs:cast 'photo-changeset :instance record))
           (context (shiso:field-context changeset 'photo)))
      (assert-equal :file (getf context :widget))
      (assert-equal "" (getf context :value))
      (assert-equal key (getf context :current-value))
      (assert-equal (format nil "/media/~A" key) (getf context :current-url))
      (assert-false (getf context :clear-name) "A required file can't be cleared")
      (assert-false (getf context :clear-checkedp))
      (assert-true (getf context :requiredp))
      (assert-true (shiso:changeset-multipart-p changeset)))
    (let ((context (shiso:field-context (cs:cast 'photo-changeset) 'photo)))
      (assert-false (getf context :current-value))
      (assert-false (getf context :current-url)))))

(define-test field-context-never-prefills-a-file-control-from-a-submission ()
  (with-photo-model
    (let ((changeset (cs:cast 'photo-changeset
                              :data (list (cons "title" "T")
                                          (cons "photo" (upload (octets 1) :filename "evil.exe"))
                                          (cons "attachment-clear" "on")))))
      (cs:validate-changeset changeset)
      (let ((context (shiso:field-context changeset 'photo)))
        (assert-equal "" (getf context :value))
        (assert-equal 1 (length (getf context :errors))))
      (assert-true (getf (shiso:field-context changeset 'attachment) :clear-checkedp)))))

(cs:define-changeset plain-upload-changeset
    ((name :type :string)))

(define-test a-changeset-without-file-fields-is-not-multipart ()
  (assert-false (shiso:changeset-multipart-p (cs:cast 'plain-upload-changeset))))

(cs:define-changeset avatar-form-changeset
    ((name :type :string)
     (avatar :type :file :validators ((shiso:max-file-size 1000)))))

(define-test a-changeset-field-of-type-file-gives-the-upload-itself ()
  (let ((changeset (cs:cast 'avatar-form-changeset
                            :data (list (cons "name" "A")
                                        (cons "avatar" (upload (jpeg-octets 100) :filename "me.jpg"))))))
    (assert-true (cs:validate-changeset changeset))
    (assert-true (typep (cs:cleaned-value changeset 'avatar) 'shiso:uploaded-file))
    (assert-true (shiso:changeset-multipart-p changeset)))
  (let ((changeset (cs:cast 'avatar-form-changeset
                            :data (list (cons "name" "A")
                                        (cons "avatar" (upload (patterned-octets 2000) :filename "me.jpg"))))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("The file must be 1000 bytes or smaller.") (cs:field-errors changeset 'avatar)))
  (let ((changeset (cs:cast 'avatar-form-changeset :data (list (cons "name" "A") (cons "avatar" "text")))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("Upload a valid file.") (cs:field-errors changeset 'avatar))))

(define-test request-params-turns-file-parts-into-uploads ()
  (multiple-value-bind (body type)
      (th:multipart-body `(("title" . "Trip")
                           ("photo" "a.jpg" "image/jpeg" ,(jpeg-octets 80))
                           ("attachment" "" "application/octet-stream" "")))
    (let ((params nil)
          (env (th:make-test-env "/x" :method :post :body body :content-type type)))
      (run-uploads env (lambda (env)
                         (th:with-request-env (env)
                           (setf params (cs:request-params)))
                         '(200 () ("ok"))))
      (assert-equal "Trip" (cdr (assoc "title" params :test #'string=)))
      (let ((photo (cdr (assoc "photo" params :test #'string=))))
        (assert-true (typep photo 'shiso:uploaded-file))
        (assert-equal "image/jpeg" (shiso:uploaded-file-sniffed-type photo))
        (assert-equal 80 (shiso:uploaded-file-size photo)))
      (assert-true (assoc "attachment" params :test #'string=))
      (assert-false (cdr (assoc "attachment" params :test #'string=))
                    "A file control no one used is NIL"))))

;;; The admin ----------------------------------------------------------------

(defclass upload-test-staff () ())
(defmethod shiso/auth/user:user-is-staff ((user upload-test-staff)) t)
(defmethod shiso/auth/user:user-is-active ((user upload-test-staff)) t)
(defmethod shiso/auth/user:user-password-hash ((u upload-test-staff)) "hash")

(defmacro with-photo-admin (&body body)
  "Run BODY as a staff user with PHOTO-RECORD in the admin."
  `(th:with-isolated-registries (:models :admin)
     (eval '(shiso:define-model photo-record
             ((title :field-type :char :max-length 40)
              (photo :field-type :file :upload-to "photos/"
                     :validators ((shiso:allowed-extensions '("jpg" "png"))))
              (attachment :field-type (or :file :null) :blankp t))))
     (eval '(shiso/admin:define-admin photo-record))
     (th:with-memory-db (:tables (photo-record))
       (with-memory-storage ()
         (th:with-stubbed-functions
             ((shiso/auth/user:find-user-by-id
               (lambda (id) (declare (ignore id)) (make-instance 'upload-test-staff))))
           ,@body)))))

(defun staff-session ()
  (let ((session (make-hash-table :test 'equal)))
    (th:sign-in session 1 (make-instance 'upload-test-staff))
    session))

(defun admin-multipart-post (form-path post-path parts)
  "GET FORM-PATH for its CSRF token, then POST PARTS to POST-PATH."
  (let* ((session (staff-session))
         (token (th:csrf-token-in (th:call-module :shiso-admin form-path session))))
    (th:call-module :shiso-admin post-path session
                    :method :POST
                    :multipart (cons (cons "_csrf_token" token) parts))))

(defun photo-parts (&key (title "Trip") (photo-name "Beach.jpg") (photo-bytes (jpeg-octets 300))
                         extra)
  (append `(("title" . ,title)
            ("photo" ,photo-name "image/jpeg" ,photo-bytes))
          extra))

(defun redirect-p (response)
  (member (first response) '(301 302 303 307)))

(define-test the-admin-form-for-a-model-with-a-file-is-multipart ()
  (with-photo-admin
    (let ((body (th:response-body (th:call-module :shiso-admin "/photo-record/build"
                                                  (staff-session)))))
      (assert-true (search "enctype=\"multipart/form-data\"" body) body)
      (assert-true (search "type=\"file\"" body))
      (assert-true (search "name=\"photo\"" body)))))

(define-test the-admin-form-for-a-model-without-files-is-not-multipart ()
  (th:with-isolated-registries (:models :admin)
    (eval '(shiso:define-model plain-admin-record ((title :field-type :char :max-length 40))))
    (eval '(shiso/admin:define-admin plain-admin-record))
    (th:with-memory-db (:tables (plain-admin-record))
      (th:with-stubbed-functions
          ((shiso/auth/user:find-user-by-id
            (lambda (id) (declare (ignore id)) (make-instance 'upload-test-staff))))
        (let ((body (th:response-body (th:call-module :shiso-admin "/plain-admin-record/build"
                                                      (staff-session)))))
          (assert-false (search "enctype" body))
          (assert-false (search "type=\"file\"" body)))))))

(define-test the-admin-creates-a-record-from-a-multipart-post ()
  (with-photo-admin
    (let ((response (admin-multipart-post "/photo-record/build" "/photo-record/persist"
                                          (photo-parts))))
      (assert-true (redirect-p response) response)
      (assert-equal 1 (mito:count-dao 'photo-record))
      (let ((key (photo-slot (first (mito:select-dao 'photo-record)) "PHOTO")))
        (assert-true (cl-ppcre:scan "^photos/.*\\.jpg$" key) key)
        (assert-equal (list key) (shiso:memory-storage-keys))))))

(define-test the-admin-shows-a-file-error-and-stores-nothing ()
  (with-photo-admin
    (let ((response (admin-multipart-post "/photo-record/build" "/photo-record/persist"
                                          (photo-parts :photo-name "run.exe"))))
      (assert-false (redirect-p response))
      (assert-equal 0 (mito:count-dao 'photo-record))
      (assert-equal nil (shiso:memory-storage-keys))
      (assert-true (search "must be one of these types" (th:response-body response))
                   (th:response-body response)))))

(define-test the-admin-edit-form-links-the-current-file-and-offers-to-clear-an-optional-one ()
  (with-photo-admin
    (admin-multipart-post "/photo-record/build" "/photo-record/persist"
                          (photo-parts :extra `(("attachment" "n.txt" "text/plain" "hi"))))
    (let* ((record (first (mito:select-dao 'photo-record)))
           (id (mito:object-id record))
           (body (th:response-body
                  (th:call-module :shiso-admin (format nil "/photo-record/~D" id) (staff-session)))))
      (assert-true (search (format nil "href=\"/media/~A\"" (photo-slot record "PHOTO")) body) body)
      (assert-true (search "name=\"attachment-clear\"" body))
      (assert-false (search "name=\"photo-clear\"" body) "A required file has no clear box"))))

(define-test the-admin-keeps-the-file-when-an-edit-sends-none ()
  (with-photo-admin
    (admin-multipart-post "/photo-record/build" "/photo-record/persist" (photo-parts))
    (let* ((record (first (mito:select-dao 'photo-record)))
           (id (mito:object-id record))
           (key (photo-slot record "PHOTO"))
           (path (format nil "/photo-record/~D" id)))
      (let ((response (admin-multipart-post
                       path path
                       '(("title" . "Renamed")
                         ("photo" "" "application/octet-stream" "")
                         ("attachment" "" "application/octet-stream" "")))))
        (assert-true (redirect-p response) (th:response-body response)))
      (let ((saved (first (mito:select-dao 'photo-record))))
        (assert-equal "Renamed" (photo-slot saved "TITLE"))
        (assert-equal key (photo-slot saved "PHOTO"))
        (assert-equal (list key) (shiso:memory-storage-keys))))))

(define-test the-admin-replaces-and-clears-files ()
  (with-photo-admin
    (admin-multipart-post "/photo-record/build" "/photo-record/persist"
                          (photo-parts :extra `(("attachment" "n.txt" "text/plain" "hi"))))
    (let* ((record (first (mito:select-dao 'photo-record)))
           (path (format nil "/photo-record/~D" (mito:object-id record)))
           (old-photo (photo-slot record "PHOTO")))
      (admin-multipart-post path path
                            `(("title" . "Trip")
                              ("photo" "new.png" "image/png" ,(png-octets))
                              ("attachment" "" "application/octet-stream" "")
                              ("attachment-clear" . "on")))
      (let* ((saved (first (mito:select-dao 'photo-record)))
             (new-photo (photo-slot saved "PHOTO")))
        (assert-false (equal old-photo new-photo))
        (assert-false (photo-slot saved "ATTACHMENT"))
        (assert-equal (list new-photo) (shiso:memory-storage-keys))))))

(define-test the-admin-refuses-a-multipart-post-with-a-bad-csrf-token ()
  (with-photo-admin
    (let ((response (th:call-module :shiso-admin "/photo-record/persist" (staff-session)
                                    :method :POST
                                    :multipart (cons '("_csrf_token" . "wrong") (photo-parts)))))
      (assert-equal 0 (mito:count-dao 'photo-record))
      (assert-equal nil (shiso:memory-storage-keys))
      (assert-true (member (first response) '(400 403)) response))))

;;; Serving through the whole stack ---------------------------------------------

(defmacro with-upload-app ((app) &body body)
  "Run BODY with APP, the shiso-uploads module mounted at /media with no
session, behind WRAP-APP: the layers a program serves it through."
  `(th:with-memory-db (:session-table t)
     (let ((,app (shiso/server::wrap-app
                  (symbol-value
                   (eval '(shiso:define-application upload-serving-app ()
                           (:modules ("/media" shiso-uploads :sessions nil))))))))
       ,@body)))

(defun media-request (app path &key headers)
  (funcall app (th:make-test-env path :headers headers)))

(define-test the-stack-serves-a-memory-file-with-a-byte-vector-body ()
  (with-memory-storage ()
    (with-upload-app (app)
      (let* ((bytes (jpeg-octets 321))
             (key (shiso:store-upload (upload bytes :filename "a.jpg" :content-type "image/jpeg")))
             (response (media-request app (format nil "/media/~A" key))))
        (assert-equal 200 (first response))
        (assert-equal "image/jpeg" (getf (second response) :content-type))
        (assert-equal "nosniff" (getf (second response) :x-content-type-options))
        (assert-equal 321 (getf (second response) :content-length))
        (assert-false (getf (second response) :set-cookie))
        (assert-equalp bytes (third response))
        (assert-true (typep (third response) '(vector (unsigned-byte 8))))))))

(define-test the-stack-serves-a-local-file-by-pathname ()
  (with-local-storage (dir)
    (with-upload-app (app)
      (let* ((bytes (patterned-octets 500))
             (key (shiso:store-upload (upload bytes :filename "a.png")))
             (response (media-request app (format nil "/media/~A" key))))
        (assert-equal 200 (first response))
        (assert-equal "image/png" (getf (second response) :content-type))
        (assert-equal 500 (getf (second response) :content-length))
        (assert-true (pathnamep (third response)))
        (assert-equalp bytes (read-file-octets (third response)))
        (let ((again (media-request app (format nil "/media/~A" key)
                                    :headers (list "if-modified-since"
                                                   (getf (second response) :last-modified)))))
          (assert-equal 304 (first again))
          (assert-equal "nosniff" (getf (second again) :x-content-type-options)))))))

(define-test the-stack-answers-404-and-400-for-bad-requests-on-media ()
  (with-memory-storage ()
    (with-upload-app (app)
      (assert-equal 404 (first (media-request app "/media/no/such/file.jpg")))
      (assert-true (member (first (media-request app "/media/a/../../secret"))
                           '(400 404))
                   "A traversal key is refused")
      (assert-true (member (first (media-request app "/media/a%2F..%2F..%2Fsecret"))
                           '(400 404))))))

(define-test the-stack-makes-active-types-downloads ()
  (with-memory-storage ()
    (with-upload-app (app)
      (shiso:store-upload (text-octets "<script>alert(1)</script>") :key "x/evil.html")
      (let ((response (media-request app "/media/x/evil.html")))
        (assert-equal 200 (first response))
        (assert-equal "attachment" (getf (second response) :content-disposition))
        (assert-equal "nosniff" (getf (second response) :x-content-type-options))))))

(define-test the-stack-reads-an-upload-sent-through-it ()
  ;; The whole path: WRAP-APP, the uploads layer, sessions and CSRF refusing a
  ;; post that has no token, and storing nothing.
  (with-memory-storage ()
    (th:with-memory-db (:session-table t)
      (let ((app (shiso/server::wrap-app
                  (lambda (env)
                    (th:with-request-env (env)
                      (shiso:store-upload (shiso:request-file "photo")))
                    '(200 (:content-type "text/plain") ("stored"))))))
        (multiple-value-bind (body type)
            (th:multipart-body `(("photo" "a.jpg" "image/jpeg" ,(jpeg-octets 100))))
          (let ((response (funcall app (th:make-test-env "/up" :method :post
                                                               :body body :content-type type))))
            (assert-true (member (first response) '(400 403)) response)
            (assert-equal nil (shiso:memory-storage-keys))))))))

;;; Plan details ---------------------------------------------------------------

(define-test cast-field-value-gives-nil-for-an-empty-upload ()
  (let ((field (make-instance 'shiso/changesets/fields:changeset-field :name 'f :type :file
                                                                       :requiredp nil)))
    (assert-false (shiso:cast-field-value :file (upload (octets) :filename "") field))
    (assert-false (shiso:cast-field-value
                   :file (list (flex:make-in-memory-input-stream (octets)) "" "text/plain") field))
    (let ((file (upload (octets 1) :filename "a.bin")))
      (assert-eq file (shiso:cast-field-value :file file field)))
    (assert-error 'cs:invalid-value-error (shiso:cast-field-value :file "text" field))))

(define-test field-context-offers-to-clear-only-an-optional-file-that-exists ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo :attachment (upload (text-octets "x") :filename "a.txt"))))
           (context (shiso:field-context (cs:cast 'photo-changeset :instance record) 'attachment)))
      (assert-equal "attachment-clear" (getf context :clear-name))
      (assert-true (getf context :current-value)))
    (let* ((record (nth-value 1 (save-photo)))
           (context (shiso:field-context (cs:cast 'photo-changeset :instance record) 'attachment)))
      (assert-false (getf context :clear-name) "Nothing to remove"))))

(define-test a-field-can-name-its-own-storage-backend ()
  (with-photo-model
    (let ((archive (make-instance 'shiso:memory-storage-backend)))
      (let ((changeset (cs:cast 'photo-changeset
                                :data (list (cons "title" "T")
                                            (cons "photo" (upload (jpeg-octets 50) :filename "a.jpg"))))))
        (setf (slot-value (cs:find-changeset-field changeset 'photo)
                          (find-symbol "STORAGE" :shiso/changesets/fields))
              archive)
        (assert-true (cs:validate-changeset changeset))
        (let ((record (cs:save-changeset changeset)))
          (assert-equal 0 (length (shiso/uploads:memory-storage-keys))
                        "The current backend holds none")
          (assert-true (shiso:upload-exists-p (photo-slot record "PHOTO") :backend archive)))))))

(define-test csrf-on-multipart-never-asks-http-body-to-parse ()
  (th:with-stubbed-functions ((http-body:parse (lambda (&rest args)
                                                  (declare (ignore args))
                                                  (error "http-body:parse ran"))))
    (let* ((session (make-hash-table :test 'equal))
           (token (setf (gethash "_csrf_token" session) "tok"))
           (app (shiso/uploads:wrap-uploads
                 (funcall lack/middleware/csrf:*lack-middleware-csrf* #'echo-app))))
      (declare (ignore token))
      (multiple-value-bind (body type)
          (th:multipart-body '(("_csrf_token" . "tok") ("file" "a.txt" "text/plain" "alpha")))
        (assert-equal 200 (first (funcall app (th:make-test-env "/u" :method :post :body body
                                                                     :content-type type
                                                                     :session session))))))))

;;; Review fixes ----------------------------------------------------------------

(defun raw-multipart-env (body &key (boundary "xyz")
                                    (type (format nil "multipart/form-data; boundary=~A" boundary)))
  "An env that posts BODY, a string or bytes, as TYPE."
  (th:make-test-env "/upload" :method :post :body body :content-type type))

(defun crlf-join (&rest lines)
  (format nil "~{~A~^~C~C~}" (loop for (line . more) on lines
                                   collect line
                                   when more collect #\Return and collect #\Newline)))

(defun one-field-body (&key (boundary "xyz") (headers "Content-Disposition: form-data; name=\"a\"")
                            (value "v"))
  (format nil "--~A~C~C~A~C~C~C~C~A~C~C--~A--~C~C" boundary #\Return #\Newline headers
          #\Return #\Newline #\Return #\Newline value #\Return #\Newline boundary
          #\Return #\Newline))

;;; 1. The boundary

(define-test a-boundary-that-is-not-ascii-is-a-400-not-a-500 ()
  (let* ((boundary (format nil "~C~C~C" (code-char #x3042) (code-char #x3044) (code-char #x3046)))
         (env (raw-multipart-env (one-field-body :boundary "xyz") :boundary boundary)))
    (assert-equal 400 (http-status-of (lambda () (run-uploads env #'echo-app))))))

(define-test a-boundary-must-follow-rfc-2046 ()
  (flet ((status (boundary)
           (http-status-of
            (lambda ()
              (run-uploads (raw-multipart-env (one-field-body :boundary "xyz")
                                              :type (format nil "multipart/form-data; boundary=~A"
                                                            boundary))
                           #'echo-app)))))
    (assert-equal 400 (status (make-string 71 :initial-element #\b)) "71 characters")
    (assert-equal 400 (status (format nil "\"abc~Cdef\"" (code-char 1))) "a control character")
    (assert-equal 400 (status "\"ends with space \"") "a trailing space")
    (assert-equal 400 (status (format nil "\"~C\"" (code-char 127))) "DEL")
    (assert-equal 400 (status "\"\"") "an empty boundary")))

(define-test a-boundary-of-70-characters-works ()
  (let ((boundary (make-string 70 :initial-element #\b)))
    (multiple-value-bind (body type) (th:multipart-body '(("a" . "v")) :boundary boundary)
      (assert-equal 200 (first (run-uploads (raw-multipart-env body :type type) #'echo-app))))))

(define-test a-quoted-boundary-may-hold-spaces-inside ()
  (let ((boundary "a b c"))
    (multiple-value-bind (body type) (th:multipart-body '(("a" . "v")) :boundary boundary)
      (assert-equal 200 (first (run-uploads
                                (raw-multipart-env
                                 body :type (format nil "multipart/form-data; boundary=\"~A\"" boundary)
                                      )
                                #'echo-app)))
      (assert-true type))))

;;; 2. Spoofed types

(defun zip-octets ()
  (coerce (append '(#x50 #x4B 3 4) (loop repeat 60 collect 0)) '(simple-array (unsigned-byte 8) (*))))

(defun pdf-octets ()
  (text-octets (format nil "%PDF-1.4~%1 0 obj << >> endobj")))

(defun declared (bytes type &optional (name "x.bin"))
  (upload bytes :filename name :content-type type))

(define-test sniffing-spots-html ()
  (assert-equal "text/html" (shiso:detect-content-type (text-octets "<!DOCTYPE html><html></html>")))
  (assert-equal "text/html" (shiso:detect-content-type (text-octets (format nil "  ~C<HTML><script>1</script>"
                                                                            #\Newline))))
  (assert-false (shiso:detect-content-type (text-octets "alert(1)")))
  (assert-equal "image/svg+xml" (shiso:detect-content-type (text-octets "<svg xmlns=\"x\"></svg>"))))

(define-test a-script-cannot-pass-as-a-pdf-or-an-image ()
  (dolist (type '("application/pdf" "image/jpeg" "image/png" "image/webp"))
    (dolist (script (list (text-octets "alert(1)")
                          (text-octets "<html><script>alert(1)</script></html>")
                          (text-octets "<!doctype html><script>1</script>")))
      (assert-equal 1 (length (check `(shiso:allowed-content-types ("application/pdf" "image/*"))
                                     (declared script type)))
                    type)))
  ;; The same bytes are fine for what they are, when you allow it.
  (assert-false (check '(shiso:allowed-content-types ("text/html"))
                       (declared (text-octets "<html>x</html>") "text/html")))
  (assert-false (check '(shiso:allowed-content-types ("text/plain"))
                       (declared (text-octets "just text") "text/plain"))))

(define-test a-zip-cannot-pass-as-a-pdf-or-an-image ()
  (dolist (type '("image/jpeg" "application/pdf" "image/png"))
    (assert-equal 1 (length (check '(shiso:allowed-content-types ("application/pdf" "image/*"))
                                   (declared (zip-octets) type)))
                  type)))

(define-test a-zip-based-format-still-passes-by-its-declared-type ()
  (let ((docx "application/vnd.openxmlformats-officedocument.wordprocessingml.document"))
    (assert-false (check `(shiso:allowed-content-types (,docx)) (declared (zip-octets) docx "a.docx")))
    (assert-false (check '(shiso:allowed-content-types ("application/zip"))
                         (declared (zip-octets) "application/zip")))
    (assert-equal 1 (length (check `(shiso:allowed-content-types (,docx))
                                   (declared (zip-octets) "text/plain"))))))

(define-test an-honest-file-passes-and-sniff-nil-trusts-the-header ()
  (assert-false (check '(shiso:allowed-content-types ("application/pdf"))
                       (declared (pdf-octets) "application/pdf")))
  (assert-false (check '(shiso:allowed-content-types ("image/*"))
                       (declared (jpeg-octets) "image/jpeg")))
  (assert-false (check '(shiso:allowed-content-types ("application/pdf") :sniff nil)
                       (declared (text-octets "alert(1)") "application/pdf"))))

(define-test svg-keeps-its-own-rule ()
  (let ((svg (text-octets "<svg xmlns=\"http://www.w3.org/2000/svg\"></svg>")))
    (assert-false (check '(shiso:allowed-content-types ("image/svg+xml")) (declared svg "image/svg+xml")))
    (assert-equal 1 (length (check '(shiso:allowed-content-types ("image/jpeg"))
                                   (declared svg "image/jpeg"))))))

;;; 3. The header limit, within one chunk

(define-test headers-over-the-limit-are-refused-even-inside-one-chunk ()
  (let* ((pad (make-string 60000 :initial-element #\a))
         (body (one-field-body :headers (crlf-join "Content-Disposition: form-data; name=\"a\""
                                                   (format nil "X-Pad: ~A" pad)))))
    (assert-true (< (length body) 65536) "The whole body fits in one chunk")
    (assert-equal 400 (http-status-of (lambda () (run-uploads (raw-multipart-env body) #'echo-app))))))

(define-test headers-under-the-limit-are-read ()
  (let ((body (one-field-body :headers (crlf-join "Content-Disposition: form-data; name=\"a\""
                                                  (format nil "X-Pad: ~A"
                                                          (make-string 8000 :initial-element #\a))))))
    (assert-equal 200 (first (run-uploads (raw-multipart-env body) #'echo-app)))))

;;; 4. Short reads

(defclass trickle-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((bytes :initarg :bytes :reader trickle-bytes)
   (position :initform 0 :accessor trickle-position)
   (limit :initarg :limit :reader trickle-limit))
  (:documentation "A binary stream that returns at most LIMIT bytes for each read, as a
network stream may, before it ends."))

(defmethod stream-element-type ((stream trickle-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-sequence ((stream trickle-stream) sequence start end
                                                      &key &allow-other-keys)
  (let* ((available (- (length (trickle-bytes stream)) (trickle-position stream)))
         (count (min (trickle-limit stream) available (- end start))))
    (replace sequence (trickle-bytes stream) :start1 start :end1 (+ start count)
                                             :start2 (trickle-position stream))
    (incf (trickle-position stream) count)
    (+ start count)))

(define-test a-stream-that-reads-short-before-its-end-is-read-to-its-end ()
  (multiple-value-bind (body type)
      (th:multipart-body `(("title" . "hello")
                           ("file" "a.bin" "application/octet-stream" ,(patterned-octets 200000))))
    (let ((env (raw-multipart-env body :type type))
          (seen nil))
      (setf (getf env :raw-body) (make-instance 'trickle-stream :bytes body :limit 1000))
      (run-uploads env (lambda (env)
                         (th:with-request-env (env)
                           (setf seen (list (shiso:uploaded-file-size (shiso:request-file "file"))
                                            (cdr (assoc "title" (req:request-body-parameters shiso:*request*)
                                                        :test #'string=)))))
                         '(200 () ("ok"))))
      (assert-equal (list 200000 "hello") seen))))

(define-test a-truncated-body-is-still-a-400-after-short-reads ()
  (multiple-value-bind (body type) (th:multipart-body '(("a" . "v")))
    (let ((env (raw-multipart-env body :type type))
          (cut (subseq body 0 (- (length body) 8))))
      (setf (getf env :raw-body) (make-instance 'trickle-stream :bytes cut :limit 7))
      (assert-equal 400 (http-status-of (lambda () (run-uploads env #'echo-app)))))))

;;; 5. The part limit

(define-test a-request-may-not-carry-more-than-1000-parts ()
  (flet ((status (count)
           (let ((env (multipart-env (loop for i below count collect (cons (format nil "f~D" i) "x")))))
             (or (http-status-of (lambda () (run-uploads env #'echo-app))) 200))))
    (assert-equal 200 (status 1000))
    (assert-equal 413 (status 1001))))

(define-test many-spilled-parts-leave-no-descriptor-or-file-behind ()
  ;; 1001 parts is refused before they pile up; the files of the ones read go.
  (let ((env (multipart-env (loop for i below 3
                                  collect (list (format nil "f~D" i) "a.bin" "application/octet-stream"
                                                (patterned-octets 1100000)))))
        (dirs-before (directory (merge-pathnames "shiso-upload-*/" (uiop:temporary-directory)))))
    (run-uploads env #'echo-app :limit 50000000)
    (assert-equal (length dirs-before)
                  (length (directory (merge-pathnames "shiso-upload-*/" (uiop:temporary-directory)))))))

;;; 6. Nested transactions

(define-test a-nested-upload-transaction-joins-the-outer-one ()
  (with-memory-storage ()
    (let ((old (shiso:store-upload (octets 1) :key "old.bin")))
      (shiso/uploads:call-with-upload-transaction
       (lambda ()
         (shiso/uploads:call-with-upload-transaction
          (lambda ()
            (shiso:store-upload (octets 2) :key "new.bin")
            (shiso:delete-upload old)))
         (assert-true (shiso:upload-exists-p old) "The outer transaction hasn't committed")))
      (assert-false (shiso:upload-exists-p old))
      (assert-true (shiso:upload-exists-p "new.bin")))))

(define-test a-nested-transaction-that-returns-is-undone-by-an-outer-error ()
  (with-memory-storage ()
    (assert-error 'error
                  (shiso/uploads:call-with-upload-transaction
                   (lambda ()
                     (shiso/uploads:call-with-upload-transaction
                      (lambda () (shiso:store-upload (octets 2) :key "new.bin")))
                     (error "later"))))
    (assert-false (shiso:upload-exists-p "new.bin"))))

;;; 7. Backend instances in threads

(define-test threads-share-one-backend-instance-per-name ()
  (let ((shiso:*storage-backend* nil)
        (results '())
        (lock (bt:make-lock)))
    (shiso/uploads:register-storage-backend :memory 'shiso:memory-storage-backend)
    (let ((threads (loop repeat 16
                         collect (bt:make-thread
                                  (lambda ()
                                    (shiso:with-settings (:uploads/backend :memory)
                                      (let ((backend (shiso:current-storage-backend)))
                                        (bt:with-lock-held (lock) (push backend results)))))))))
      (mapc #'bt:join-thread threads))
    (assert-equal 16 (length results))
    (assert-equal 1 (length (remove-duplicates results)))))

;;; Small edge cases

(define-test header-parameters-skip-blanks-around-the-equals-sign ()
  (let ((parameters (shiso/uploads/middleware::header-parameters
                     "form-data; name = \"file\"; filename =  \"a b.txt\" ; x=y")))
    (assert-equal "file" (cdr (assoc "name" parameters :test #'string=)))
    (assert-equal "a b.txt" (cdr (assoc "filename" parameters :test #'string=)))
    (assert-equal "y" (cdr (assoc "x" parameters :test #'string=)))))

(define-test a-part-with-blanks-around-equals-is-read ()
  (let ((env (raw-multipart-env
              (one-field-body :headers "Content-Disposition: form-data; name = \"a\"" :value "hi")))
        (seen nil))
    (run-uploads env (lambda (env)
                       (th:with-request-env (env)
                         (setf seen (cdr (assoc "a" (req:request-body-parameters shiso:*request*)
                                                :test #'string=))))
                       '(200 () ("ok"))))
    (assert-equal "hi" seen)))

(define-test only-multipart-form-data-is-read-as-multipart ()
  (flet ((multipart-p (type)
           (shiso/uploads/middleware::multipart-request-p (list :content-type type))))
    (assert-true (multipart-p "multipart/form-data"))
    (assert-true (multipart-p "multipart/form-data; boundary=x"))
    (assert-true (multipart-p "Multipart/Form-Data;boundary=x"))
    (assert-true (multipart-p "multipart/form-data ; boundary=x"))
    (assert-false (multipart-p "multipart/form-data-foo"))
    (assert-false (multipart-p "multipart/form-datax; boundary=x"))
    (assert-false (multipart-p "multipart/mixed; boundary=x"))
    (assert-false (multipart-p nil))))

(define-test a-look-alike-type-is-left-alone-and-not-parsed ()
  (let ((seen :unset))
    (run-uploads (raw-multipart-env (one-field-body) :type "multipart/form-data-foo; boundary=xyz")
                 (lambda (env) (setf seen (getf env :body-parameters)) '(200 () ("ok"))))
    (assert-equal nil seen)))

(defclass cdn-backend (shiso:memory-storage-backend) ())
(defmethod shiso:storage-url ((backend cdn-backend) key)
  (format nil "https://cdn.example.com/~A" key))

(define-test field-context-asks-the-fields-own-backend-for-the-url ()
  (with-photo-model
    (let* ((record (nth-value 1 (save-photo)))
           (key (photo-slot record "PHOTO"))
           (changeset (cs:cast 'photo-changeset :instance record)))
      (assert-equal (format nil "/media/~A" key)
                    (getf (shiso:field-context changeset 'photo) :current-url))
      (setf (slot-value (cs:find-changeset-field changeset 'photo)
                        (find-symbol "STORAGE" :shiso/changesets/fields))
            (make-instance 'cdn-backend))
      (assert-equal (format nil "https://cdn.example.com/~A" key)
                    (getf (shiso:field-context changeset 'photo) :current-url)))))

(defun ftyp-octets (size &rest brands)
  "A file that starts with an ftyp box of SIZE bytes, then BRANDS, one every 4 bytes."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace out (list 0 0 0 size))
    (replace out (map 'vector #'char-code "ftyp") :start1 4)
    (loop for brand in brands
          for at from 8 by 4
          do (replace out (map 'vector #'char-code brand) :start1 at))
    out))

(define-test ftyp-brands-stop-at-the-end-of-the-box ()
  ;; The major brand is at byte 8, the minor version at 12, and the compatible
  ;; brands follow from byte 16.
  (assert-equal "image/avif" (shiso:detect-content-type (ftyp-octets 20 "mif1" "0000" "avif"))
                "A compatible brand inside the box")
  (assert-equal "image/avif" (shiso:detect-content-type (ftyp-octets 24 "mif1" "0000" "avif")))
  ;; "avif" at byte 16 belongs to the next box when the box ends at 16.
  (assert-equal "image/heif" (shiso:detect-content-type (ftyp-octets 16 "mif1" "0000" "avif")))
  (assert-false (shiso:detect-content-type (ftyp-octets 16 "isom" "0000" "avif"))))

(define-test storage-pathname-answers-nil-for-a-directory ()
  (with-local-storage (dir)
    (ensure-directories-exist (merge-pathnames "adir/" dir))
    (shiso:store-upload (octets 1) :key "adir/file.bin")
    (assert-false (shiso:upload-pathname "adir"))
    (assert-false (shiso:open-upload "adir"))
    (assert-false (shiso:upload-exists-p "adir"))
    (assert-true (shiso:upload-pathname "adir/file.bin"))))
