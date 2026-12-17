(defpackage #:shiso/uploads/serve
  (:use #:cl)
  (:local-nicknames (#:errors #:shiso/errors)
                    (#:internal #:shiso/internal)
                    (#:requests #:shiso/requests)
                    (#:req #:lack/request)
                    (#:upload #:shiso/uploads/upload)
                    (#:storage #:shiso/uploads/storage))
  (:export
   #:file-response))

(in-package #:shiso/uploads/serve)

;;;; Sending a stored file to a browser, without letting it run.

(defparameter *active-types*
  '("text/html" "application/xhtml+xml" "image/svg+xml" "application/xml"
    "text/xml" "application/javascript" "text/javascript")
  "Types a browser may run as part of the site that served them. A file of one
is a download, not a page, unless the code that serves it says otherwise.")

(defun type-without-parameters (type)
  (string-downcase (string-trim " " (subseq type 0 (position #\; type)))))

(defun active-type-p (type)
  (and (member (type-without-parameters type) *active-types* :test #'string=) t))

(defun key-content-type (key)
  "The type that the extension of KEY stands for, else application/octet-stream."
  (let ((extension (pathname-type (uiop:parse-unix-namestring key))))
    (or (and extension
             (trivial-mimes:mime-lookup
              (make-pathname :type (string-downcase extension))))
        "application/octet-stream")))

(defun with-charset (type)
  (if (and (>= (length type) 5)
           (string-equal "text/" type :end2 5)
           (not (search "charset" type)))
      (concatenate 'string type "; charset=utf-8")
      type))

(defun clean-filename (filename)
  "FILENAME without what could end a header value or a quoted string."
  (string-trim " "
               (remove-if (lambda (char)
                            (or (< (char-code char) 32)
                                (= (char-code char) 127)
                                (find char "\"/\\")))
                          filename)))

(defun content-disposition (disposition filename)
  "The Content-Disposition value for DISPOSITION, :INLINE or :ATTACHMENT.
A FILENAME goes in twice: as an ASCII name, and as UTF-8 for browsers that read it."
  (let ((kind (string-downcase (symbol-name disposition)))
        (clean (and filename (clean-filename filename))))
    (if (and clean (plusp (length clean)))
        (let ((ascii (map 'string (lambda (char)
                                    (if (< (char-code char) 128) char #\_))
                          clean)))
          (format nil "~A; filename=\"~A\"~:[~;~:*; filename*=UTF-8''~A~]"
                  kind ascii
                  (and (string/= ascii clean)
                       (quri:url-encode clean :encoding :utf-8))))
        kind)))

(defun not-modified-p (modified-at)
  "True when the request says it has the file as of MODIFIED-AT already."
  (let* ((headers (and requests:*request* (req:request-headers requests:*request*)))
         (since (and (hash-table-p headers) (gethash "if-modified-since" headers))))
    (and since
         (let ((date (ignore-errors (trivial-rfc-1123:parse-date since))))
           (and date (<= modified-at date))))))

(defun file-response (key &key backend content-type disposition filename cache-control)
  "A response that sends the stored file KEY.

CONTENT-TYPE is the file's type. Without it, the backend's, and then the one
that the extension of KEY stands for. DISPOSITION is :INLINE or :ATTACHMENT, and
FILENAME the name a browser offers when it saves the file. A type a browser
could run, such as HTML or SVG, is an attachment unless you pass :DISPOSITION
:INLINE. CACHE-CONTROL is the header of that name. Every response carries
X-Content-Type-Options: nosniff.

An invalid key is a 400, and a key with no file a 404. A file on disk is sent
with its Content-Length and Last-Modified, and a request that already has it
gets a 304."
  (unless (storage:valid-key-p key)
    (errors:abort-with 400 :message "That is not a valid file name."))
  (let* ((backend (or backend (storage:current-storage-backend)))
         (path (storage:storage-pathname backend key)))
    (unless (or path (storage:storage-exists-p backend key))
      (errors:abort-with 404 :message "No such file."))
    (let* ((type (with-charset (or content-type
                                   (storage:storage-content-type backend key)
                                   (key-content-type key))))
           (disposition (or disposition
                            (and (active-type-p type) :attachment)
                            (and filename :inline)))
           (modified-at (and path (file-write-date path)))
           (headers (append
                     (list :content-type type
                           :x-content-type-options "nosniff")
                     (when disposition
                       (list :content-disposition
                             (content-disposition disposition filename)))
                     (when cache-control
                       (list :cache-control cache-control))
                     (when modified-at
                       (list :last-modified
                             (trivial-rfc-1123:as-rfc-1123 modified-at))))))
      (cond
        ((and path (not-modified-p modified-at))
         (list 304 (internal:plist-remove-key headers :content-type) '()))
        (path
         (list 200
               (list* :content-length
                      (with-open-file (in path :element-type '(unsigned-byte 8))
                        (file-length in))
                      headers)
               path))
        (t
         (let ((octets (let ((stream (storage:storage-open backend key)))
                         (unless stream
                           (errors:abort-with 404 :message "No such file."))
                         (unwind-protect (upload:read-octets stream)
                           (close stream)))))
           (list 200 (list* :content-length (length octets) headers) octets)))))))
