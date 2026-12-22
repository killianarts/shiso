(defpackage #:shiso/uploads/storage
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal)
                    (#:upload #:shiso/uploads/upload)
                    (#:bt #:bordeaux-threads))
  (:export
   ;; Conditions
   #:upload-error
   #:upload-error-cause
   #:upload-storage-error
   #:upload-invalid-key
   ;; Backends
   #:storage-backend
   #:local-storage-backend
   #:memory-storage-backend
   #:*storage-backend*
   #:current-storage-backend
   #:register-storage-backend
   #:storage-save
   #:storage-open
   #:storage-pathname
   #:storage-delete
   #:storage-exists-p
   #:storage-url
   #:storage-content-type
   ;; The usual way in
   #:store-upload
   #:open-upload
   #:upload-pathname
   #:delete-upload
   #:upload-exists-p
   #:upload-url
   ;; Keys
   #:valid-key-p
   #:generate-key
   ;; Requests
   #:call-with-upload-transaction
   ;; Tests
   #:clear-memory-storage
   #:memory-storage-keys))

(in-package #:shiso/uploads/storage)

;;;; Where uploaded files are kept. A backend stores, opens and deletes files
;;;; by KEY, a relative path such as "photos/2026/12/9f3a....jpg". Shiso
;;;; makes the key, never the client, so a filename cannot choose where a file
;;;; goes. The :uploads/ settings are in shiso/settings, since errors.lisp and
;;;; the middleware read them.

;;; Conditions

(define-condition upload-error (error) ()
  (:documentation "The base of the errors that storing a file signals."))

(define-condition upload-storage-error (upload-error)
  ((cause :initarg :cause :initform nil :reader upload-error-cause))
  (:report (lambda (condition stream)
             (format stream "The file could not be stored: ~A"
                     (upload-error-cause condition))))
  (:documentation "A backend could not read, write or delete a file."))

(define-condition upload-invalid-key (upload-error)
  ((key :initarg :key :reader invalid-key)
   (reason :initarg :reason :initform nil :reader invalid-key-reason))
  (:report (lambda (condition stream)
             (format stream "~S is not a valid upload key~@[: ~A~]. A key is ~
a relative path of letters, digits, \".\", \"-\", \"_\" and \"/\", with no empty, ~
\".\" or \"..\" segment."
                     (invalid-key condition) (invalid-key-reason condition)))))

;;; Keys

(defun key-char-p (char)
  (and (< (char-code char) 128)
       (or (alphanumericp char) (find char "._/-"))
       t))

(defun valid-key-p (key)
  "True when KEY can name a file: a relative path that stays inside the root,
of letters, digits and . _ - /. Wildcards and \"~\" never pass."
  (and (stringp key)
       (< 0 (length key) 1025)
       (every #'key-char-p key)
       (internal:safe-relative-path-p key)))

(defun check-key (key)
  "KEY, or signal UPLOAD-INVALID-KEY."
  (unless (valid-key-p key)
    (error 'upload-invalid-key :key key))
  key)

(defun normalize-prefix (prefix)
  "PREFIX without a leading or trailing slash, or NIL when nothing is left."
  (when prefix
    (let ((trimmed (string-trim "/" prefix)))
      (when (plusp (length trimmed))
        (unless (valid-key-p trimmed)
          (error 'upload-invalid-key :key prefix :reason "this is the prefix"))
        trimmed))))

(defun random-hex (bytes)
  "BYTES random bytes as hex. Not CL:RANDOM: every SBCL process starts with
the same random state, so names would repeat after a restart."
  (ironclad:byte-array-to-hex-string (ironclad:random-data bytes)))

(defun generate-key (prefix extension)
  "A new key: PREFIX/YYYY/MM/<16 hex digits>.EXTENSION. PREFIX and EXTENSION
may be NIL."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (get-universal-time) 0)
    (declare (ignore second minute hour day))
    (let ((prefix (normalize-prefix prefix)))
      (format nil "~@[~A/~]~4,'0D/~2,'0D/~A~@[.~A~]"
              prefix year month (random-hex 8) extension))))

(defun source-extension (source filename)
  (cond ((typep source 'upload:uploaded-file) (upload:uploaded-file-extension source))
        (filename (upload:filename-extension (upload-filename filename)))
        ((pathnamep source) (upload:filename-extension (file-namestring source)))))

(defun upload-filename (name)
  "NAME, a string, without directories."
  (let ((slash (position-if (lambda (char) (member char '(#\/ #\\))) name :from-end t)))
    (if slash (subseq name (1+ slash)) name)))

(defun resolve-key (source key prefix filename)
  "The key to store SOURCE under: KEY, a string or a function of SOURCE, or a
new one. Signal UPLOAD-INVALID-KEY when it is not valid."
  (let ((key (if (functionp key) (funcall key source) key)))
    (check-key (or key (generate-key prefix (source-extension source filename))))))

;;; Backends

(defclass storage-backend () ()
  (:documentation "Where uploaded files go. Define a subclass, and methods for
STORAGE-SAVE, STORAGE-OPEN, STORAGE-PATHNAME, STORAGE-DELETE, STORAGE-EXISTS-P
and STORAGE-URL."))

(defgeneric storage-save (backend source &key key prefix filename content-type)
  (:documentation "Store SOURCE and return its key. SOURCE is an UPLOADED-FILE, a
binary input stream, a vector of bytes or a pathname. Without KEY, make one under
PREFIX, ending in the extension of the upload or of FILENAME."))

(defgeneric storage-open (backend key)
  (:documentation "A binary input stream for KEY, or NIL when there is no such file.
The caller closes it."))

(defgeneric storage-pathname (backend key)
  (:documentation "The file KEY names on disk, or NIL when the backend keeps no file.
Use it to serve the file without a copy, or to pass it to a tool such as vips.")
  (:method ((backend storage-backend) key)
    (declare (ignore key))
    nil))

(defgeneric storage-delete (backend key)
  (:documentation "Delete KEY. True when there was a file."))

(defgeneric storage-exists-p (backend key)
  (:documentation "True when KEY names a stored file."))

(defgeneric storage-url (backend key)
  (:documentation "The URL that serves KEY."))

(defgeneric storage-content-type (backend key)
  (:documentation "The MIME type stored with KEY, or NIL when the backend keeps none.")
  (:method ((backend storage-backend) key)
    (declare (ignore key))
    nil))

(defmethod storage-url ((backend storage-backend) key)
  (let ((prefix (or (ignore-errors (settei:setting :uploads/url-prefix)) "/media/")))
    (concatenate 'string (string-right-trim "/" prefix) "/" (check-key key))))

(defun call-with-source-stream (source function)
  "Call FUNCTION with a binary input stream of SOURCE, at its start."
  (etypecase source
    (upload:uploaded-file
     (let ((stream (upload:uploaded-file-stream source)))
       (file-position stream 0)
       (unwind-protect (funcall function stream)
         (file-position stream 0))))
    (stream (funcall function source))
    (vector (flexi-streams:with-input-from-sequence
                (stream (coerce source '(simple-array (unsigned-byte 8) (*))))
              (funcall function stream)))
    (pathname (with-open-file (stream source :element-type '(unsigned-byte 8))
                (funcall function stream)))))

(defun copy-stream (in out)
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop for count = (read-sequence buffer in)
          while (plusp count)
          do (write-sequence buffer out :end count))))

(defun fail (cause)
  (error 'upload-storage-error :cause cause))

;;; The local file system

(defclass local-storage-backend (storage-backend)
  ((root :initarg :root :initform nil :reader backend-root
         :documentation "A directory, or NIL for :uploads/root."))
  (:documentation "Keeps files under a directory, :uploads/root unless given a
ROOT. Writes to a temporary file in the target's directory and renames it, so
that no one reads half a file."))

(defun root-directory (backend)
  "The absolute directory of BACKEND."
  (let ((root (or (backend-root backend)
                  (settei:setting :uploads/root))))
    (uiop:ensure-directory-pathname
     (uiop:merge-pathnames* (uiop:ensure-directory-pathname root) (uiop:getcwd)))))

(defun key-pathname (backend key)
  "The file for KEY under the root of BACKEND. KEY is checked first."
  (internal:file-under (check-key key) (root-directory backend)))

(defun existing-file (backend key)
  "The file stored for KEY, or NIL. A symbolic link that leads out of the root
of BACKEND isn't one."
  (let ((path (key-pathname backend key)))
    (and (uiop:file-exists-p path)
         (not (uiop:directory-pathname-p path))
         (internal:inside-directory-p path (root-directory backend))
         path)))

(defmethod storage-save ((backend local-storage-backend) source
                         &key key prefix filename content-type)
  (declare (ignore content-type))
  (let* ((key (resolve-key source key prefix filename))
         (target (key-pathname backend key))
         (temporary (make-pathname :name (format nil ".upload-~A" (random-hex 6))
                                   :type "tmp" :defaults target)))
    (handler-case
        (progn
          (ensure-directories-exist target)
          (unless (internal:inside-directory-p (uiop:pathname-directory-pathname target)
                                               (root-directory backend))
            (error "The directory of ~A is outside :uploads/root." target))
          (unwind-protect
               (progn
                 (call-with-source-stream
                  source
                  (lambda (in)
                    (with-open-file (out temporary :direction :output
                                                   :element-type '(unsigned-byte 8)
                                                   :if-exists :supersede)
                      (copy-stream in out))))
                 (uiop:rename-file-overwriting-target temporary target))
            (uiop:delete-file-if-exists temporary)))
      (upload-error (condition) (error condition))
      (error (condition) (fail condition)))
    key))

(defmethod storage-open ((backend local-storage-backend) key)
  (let ((path (existing-file backend key)))
    (when path
      (handler-case (open path :element-type '(unsigned-byte 8))
        (error (condition) (fail condition))))))

(defmethod storage-pathname ((backend local-storage-backend) key)
  (existing-file backend key))

(defmethod storage-delete ((backend local-storage-backend) key)
  (let ((path (existing-file backend key)))
    (handler-case (and path
                       (uiop:delete-file-if-exists path)
                       t)
      (error (condition) (fail condition)))))

(defmethod storage-exists-p ((backend local-storage-backend) key)
  (and (existing-file backend key) t))

;;; Memory

(defclass memory-storage-backend (storage-backend)
  ((store :initform (make-hash-table :test 'equal) :reader memory-store)
   (lock :initform (bt:make-lock "shiso uploads") :reader memory-lock))
  (:documentation "Keeps files in memory, as (octets . content-type) by key,
for tests."))

(defun source-octets (source)
  (typecase source
    (upload:uploaded-file (upload:uploaded-file-octets source))
    (vector (coerce source '(simple-array (unsigned-byte 8) (*))))
    (t (call-with-source-stream source #'upload:read-octets))))

(defmethod storage-save ((backend memory-storage-backend) source
                         &key key prefix filename content-type)
  (let* ((key (resolve-key source key prefix filename))
         (octets (handler-case (source-octets source)
                   (error (condition) (fail condition))))
         (type (or content-type
                   (and (typep source 'upload:uploaded-file)
                        (upload:uploaded-file-content-type source)))))
    (bt:with-lock-held ((memory-lock backend))
      (setf (gethash key (memory-store backend)) (cons octets type)))
    key))

(defun memory-entry (backend key)
  (bt:with-lock-held ((memory-lock backend))
    (gethash (check-key key) (memory-store backend))))

(defmethod storage-open ((backend memory-storage-backend) key)
  (let ((entry (memory-entry backend key)))
    (and entry (flexi-streams:make-in-memory-input-stream (car entry)))))

(defmethod storage-delete ((backend memory-storage-backend) key)
  (check-key key)
  (bt:with-lock-held ((memory-lock backend))
    (remhash key (memory-store backend))))

(defmethod storage-exists-p ((backend memory-storage-backend) key)
  (and (memory-entry backend key) t))

(defmethod storage-content-type ((backend memory-storage-backend) key)
  (cdr (memory-entry backend key)))

(defun memory-storage-octets (key &optional (backend (current-storage-backend)))
  "The bytes stored under KEY in the memory BACKEND, or NIL."
  (car (memory-entry backend key)))

(defun memory-storage-keys (&optional (backend (current-storage-backend)))
  "The keys in the memory BACKEND, sorted. For tests."
  (bt:with-lock-held ((memory-lock backend))
    (sort (loop for key being the hash-keys of (memory-store backend) collect key)
          #'string<)))

(defun clear-memory-storage (&optional (backend (current-storage-backend)))
  "Remove every file from the memory BACKEND. For tests."
  (bt:with-lock-held ((memory-lock backend))
    (clrhash (memory-store backend))))

;;; Choosing the backend

(internal:define-registry
  :var *storage-backends*
  :initial-contents '((:local . local-storage-backend)
                      (:memory . memory-storage-backend))
  :documentation "Each :uploads/backend value, and the class of its backend."
  :find-fn storage-backend-class)

(defvar *backend-instances* (make-hash-table :test 'eq)
  "A backend for each :uploads/backend value, made once. A backend keeps no
state apart from its files. *BACKEND-LOCK* guards the table.")

(defvar *backend-lock* (bt:make-lock "upload backends")
  "Requests run in several threads, and each may ask for a backend first.")

(defun register-storage-backend (name class-name)
  "Make NAME mean a backend of CLASS-NAME. To use it, bind or set
*STORAGE-BACKEND* to an instance, since :uploads/backend takes only :local and
:memory."
  (bt:with-lock-held (*backend-lock*)
    (remhash name *backend-instances*)
    (setf (gethash name *storage-backends*) class-name))
  name)

(defvar *storage-backend* nil
  "A backend to use in place of the one :uploads/backend names. Bind it to a
backend of your own, or to a MEMORY-STORAGE-BACKEND in a test.")

(defun current-storage-backend ()
  "*STORAGE-BACKEND* if set; otherwise the backend :uploads/backend names."
  (or *storage-backend*
      (let ((name (settei:setting :uploads/backend)))
        (bt:with-lock-held (*backend-lock*)
          (or (gethash name *backend-instances*)
              (setf (gethash name *backend-instances*)
                    (make-instance (or (storage-backend-class name)
                                       (error "No upload backend is registered for ~S."
                                              name)))))))))

;;; Files and the request's transaction. A request that changes the database
;;; runs in a transaction. A file written for it goes to disk at once, so
;;; that the row can hold its key and a failed write stops the request. If the
;;; transaction rolls back, those files are deleted. A file a request deletes
;;; is deleted once the transaction commits: until then the row may still need it.

(defvar *in-transaction* nil
  "True inside CALL-WITH-UPLOAD-TRANSACTION.")

(defvar *pending-saves* '()
  "The (backend . key) of each file stored in the current transaction.")

(defvar *pending-deletes* '()
  "The (backend . key) of each file deleted in the current transaction.")

(defun log-upload-problem (what condition)
  (internal:write-log
   (format nil "~&[~A] UPLOADS ~A: ~A~%" (internal:format-utc-timestamp) what condition)))

(defun call-with-upload-transaction (function)
  "Call FUNCTION. When it returns, delete the files that it deleted. When it
leaves any other way, delete the files that it stored and keep the ones it
deleted. A failure while deleting is logged, since it must not turn a saved
request into an error.

A call inside another one joins it: the outer call decides what happens to the
files, when its transaction ends."
  (if *in-transaction*
      (funcall function)
      (call-with-new-upload-transaction function)))

(defun call-with-new-upload-transaction (function)
  "The work of CALL-WITH-UPLOAD-TRANSACTION, for a call that is not nested."
  (let ((*in-transaction* t)
        (*pending-saves* '())
        (*pending-deletes* '())
        (committed nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (setf committed t))
      (if committed
          (dolist (entry (reverse *pending-deletes*))
            (handler-case (storage-delete (car entry) (cdr entry))
              (error (condition)
                (log-upload-problem (format nil "Could not delete ~A" (cdr entry))
                                    condition))))
          (dolist (entry *pending-saves*)
            (handler-case (storage-delete (car entry) (cdr entry))
              (error (condition)
                (log-upload-problem (format nil "Could not remove ~A after a rollback"
                                            (cdr entry))
                                    condition))))))))

;;; The usual way in

(defun store-upload (source &key key prefix filename content-type backend)
  "Store SOURCE, an UPLOADED-FILE, a binary input stream, a vector of bytes or
a pathname, and return its key. Without KEY, a new one is made under PREFIX. KEY
may be a string, or a function of SOURCE that returns one. FILENAME gives the
extension for a source that has no name of its own.

Inside a request's transaction, the file is deleted again if the transaction
rolls back."
  (let* ((backend (or backend (current-storage-backend)))
         (key (storage-save backend source :key key :prefix prefix
                                           :filename filename :content-type content-type)))
    (when *in-transaction*
      (push (cons backend key) *pending-saves*))
    key))

(defun open-upload (key &key backend)
  "A binary input stream for KEY, or NIL when there is no such file. Close it."
  (storage-open (or backend (current-storage-backend)) key))

(defun upload-pathname (key &key backend)
  "The file for KEY on disk, or NIL when it isn't there or the backend keeps
no files."
  (storage-pathname (or backend (current-storage-backend)) key))

(defun delete-upload (key &key backend)
  "Delete the file for KEY. Inside a request's transaction the file goes once
the transaction commits, and stays if it rolls back."
  (let ((backend (or backend (current-storage-backend))))
    (cond (*in-transaction*
           (check-key key)
           (pushnew (cons backend key) *pending-deletes* :test #'equal)
           t)
          (t (storage-delete backend key)))))

(defun upload-exists-p (key &key backend)
  "True when a file is stored under KEY."
  (storage-exists-p (or backend (current-storage-backend)) key))

(defun upload-url (key &key backend)
  "The URL that serves KEY: :uploads/url-prefix and the key."
  (storage-url (or backend (current-storage-backend)) key))
