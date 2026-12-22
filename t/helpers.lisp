(defpackage #:shiso/t/helpers
  (:use #:cl)
  (:local-nicknames (#:errors #:shiso/errors)
                    (#:fake #:almighty-smtp/t/server))
  (:export
   ;; HTTP test environments & responses
   #:make-test-env
   #:response-status
   #:response-header
   #:response-body
   #:form-body
   #:multipart-body
   #:with-request-env
   ;; CSRF-protected module requests
   #:call-module
   #:csrf-token-in
   #:sign-in
   ;; Filesystem & temp dirs
   #:write-text-file
   #:with-temp-dir
   ;; Database
   #:with-memory-db
   ;; Function stubbing
   #:with-stubbed-functions
   ;; Registry isolation
   #:with-isolated-registries
   ;; Fake SMTP
   #:smtp-accept))

(in-package #:shiso/t/helpers)

;; A hash of 19 MiB takes a quarter of a second. The tests' take none, except
;; where a test binds this to NIL.
(setf shiso/auth/password::*parameters* '(8 1))

;;; HTTP environments & responses ---------------------------------------------

(defun make-test-env (path &key (method :GET) (query nil query-p)
                                (accept "text/html") (host "localhost:5000")
                                hx headers (remote-addr "127.0.0.1")
                                body content-type session session-options)
  "Build a Lack request environment for PATH.

When PATH contains a query string (e.g. \"/hello?a=1\") and :QUERY is not
supplied, :path-info gets the path portion and :request-uri keeps the full
string. When :QUERY is supplied, :request-uri is PATH?QUERY.
HEADERS is a plist of lowercase header names and values. BODY is a string or a
vector of bytes. CONTENT-TYPE defaults to a URL-encoded form's."
  (let* ((qpos (position #\? path))
         (path-info (if qpos (subseq path 0 qpos) path))
         (request-uri (cond
                        ((and query-p query) (format nil "~A?~A" path query))
                        (t path)))
         (query-string (cond
                         (query-p query)
                         (qpos (subseq path (1+ qpos)))
                         (t "")))
         (h (make-hash-table :test 'equal))
         (octets (and body
                      (if (stringp body)
                          (flex:string-to-octets body :external-format :utf-8)
                          (coerce body '(simple-array (unsigned-byte 8) (*)))))))
    (when accept (setf (gethash "accept" h) accept))
    (when host (setf (gethash "host" h) host))
    (when hx (setf (gethash "hx-request" h) "true"))
    (loop for (name value) on headers by #'cddr
          do (setf (gethash name h) value))
    (append
     (list :request-method method
           :request-uri request-uri
           :path-info path-info
           :script-name ""
           :query-string query-string
           :server-name "localhost"
           :server-port 5000
           :server-protocol :http/1.1
           :url-scheme "http"
           :remote-addr remote-addr
           :remote-port 12345
           :headers h
           :content-type (and body (or content-type "application/x-www-form-urlencoded"))
           :content-length (and body (length octets))
           :raw-body (flex:make-in-memory-input-stream (or octets #()))
           :input (make-string-input-stream (if (stringp body) body "")))
     (when session
       (list :lack.session session
             :lack.session.options (or session-options (list :id "test-sid")))))))

(defun response-status (response)
  (first response))

(defun response-header (response name)
  (getf (second response) name))

(defun response-body (response)
  (let ((b (third response)))
    (if (listp b) (format nil "~{~A~}" b) b)))

(defun form-body (params)
  "PARAMS, an alist of strings, encoded as a URL-encoded form body."
  (quri:url-encode-params params))

(defun multipart-body (parts &key (boundary "----shiso-test-boundary"))
  "PARTS as a multipart/form-data body. Return the body's bytes and its
Content-Type. A part is (NAME . STRING) for a field, or (NAME FILENAME
CONTENT-TYPE DATA) for a file, where DATA is a string or a vector of bytes."
  (let ((out (flex:make-in-memory-output-stream))
        (crlf (coerce '(#\Return #\Newline) 'string)))
    (flet ((text (&rest strings)
             (write-sequence (flex:string-to-octets (apply #'concatenate 'string strings)
                                                    :external-format :utf-8)
                             out)))
      (dolist (part parts)
        (if (stringp (cdr part))
            (text "--" boundary crlf
                  "Content-Disposition: form-data; name=\"" (car part) "\"" crlf crlf
                  (cdr part) crlf)
            (destructuring-bind (name filename type data) part
              (text "--" boundary crlf
                    "Content-Disposition: form-data; name=\"" name "\"; filename=\""
                    filename "\"" crlf
                    "Content-Type: " type crlf crlf)
              (write-sequence (if (stringp data)
                                  (flex:string-to-octets data :external-format :utf-8)
                                  data)
                              out)
              (text crlf))))
      (text "--" boundary "--" crlf))
    (values (flex:get-output-stream-sequence out)
            (format nil "multipart/form-data; boundary=~A" boundary))))

(defmacro with-request-env ((env) &body body)
  "Run BODY with shiso:*request* bound to a request made from ENV."
  `(let ((shiso/requests:*request* (lack/request:make-request ,env)))
     ,@body))

(defun sign-in (session user-id user)
  "Make SESSION, a hash table, one that USER, whose ID is USER-ID, signed in to."
  (setf (gethash :user-id session) user-id
        (gethash :auth-hash session) (shiso/auth/session::session-auth-hash user))
  session)

(defun call-module (name path session &key (method :GET) params multipart)
  "Request PATH from the module NAME behind the CSRF middleware, as a
program serves it. PARAMS is an alist of strings, sent as the form body.
MULTIPART is a list of parts, as for MULTIPART-BODY, sent as a multipart
body through WRAP-UPLOADS, as a program reads it."
  (let* ((app (lambda (env)
                (lack/component:call (shiso:get-module name) env)))
         (guarded (shiso/server:wrap-csrf
                   app :block-app (lambda (env)
                                    (declare (ignore env))
                                    '(400 (:content-type "text/plain") ("Bad CSRF token"))))))
    (if multipart
        (multiple-value-bind (body type) (multipart-body multipart)
          (funcall (shiso/uploads:wrap-uploads guarded)
                   (make-test-env path :method method :session session
                                       :body body :content-type type)))
        (funcall guarded
                 (make-test-env path
                                :method method
                                :session session
                                :body (and params (form-body params)))))))

(defun csrf-token-in (response)
  "The CSRF token in RESPONSE's hidden input, or NIL."
  (let* ((body (response-body response))
         (marker "name=\"_csrf_token\" value=\"")
         (start (search marker body)))
    (when start
      (let ((from (+ start (length marker))))
        (subseq body from (position #\" body :start from))))))

;;; Filesystem & temporary directories ----------------------------------------

(defun write-text-file (path text)
  "Ensure parent directories of PATH exist and write TEXT to PATH."
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-string text out))
  path)

(defmacro with-temp-dir ((var &key (prefix "shiso-test") files) &body body)
  "Create a fresh temporary directory bound to VAR, optionally populate FILES
(a plist of relative-path content ...), run BODY, and delete the tree."
  `(let ((,var (uiop:ensure-directory-pathname
                (merge-pathnames
                 (format nil "~A-~D-~D/" ,prefix (get-universal-time) (random 1000000000))
                 (uiop:temporary-directory)))))
     (ensure-directories-exist ,var)
     (unwind-protect
          (progn
            ,@(when files
                `((loop for (name content) on (list ,@files) by #'cddr
                        do (write-text-file (merge-pathnames name ,var) content))))
            ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

;;; In-memory SQLite database -------------------------------------------------

(defmacro with-memory-db ((&key tables (silence-logger t) session-table) &body body)
  "Run BODY with mito:*connection* bound to a fresh SQLite :memory: database,
optionally creating TABLES and the session table, disconnecting on exit."
  (let ((saved (gensym "SAVED-CONN")))
    `(let ((,saved mito:*connection*))
       (unwind-protect
            (progn
              (setf mito:*connection* (dbi:connect :sqlite3 :database-name ":memory:"))
              (let (,@(when silence-logger '((mito:*mito-logger-stream* nil))))
                ,@(when session-table '((shiso:ensure-session-table)))
                ,@(loop for tbl in tables
                        collect `(mito:ensure-table-exists ',tbl))
                ,@body))
         (ignore-errors (dbi:disconnect mito:*connection*))
         (setf mito:*connection* ,saved)))))

;;; Function stubbing ---------------------------------------------------------

(defmacro with-stubbed-functions ((&rest bindings) &body body)
  "Temporarily replace global fdefinitions for the dynamic extent of BODY.
Each entry in BINDINGS is (FUNCTION-NAME REPLACEMENT-FN-FORM)."
  (let ((entries (loop for (fn expr) in bindings
                       collect (list (gensym "SAVED-FN") fn expr))))
    `(let ,(loop for (var fn nil) in entries
                 collect `(,var (fdefinition ',fn)))
       (unwind-protect
            (progn
              ,@(loop for (nil fn expr) in entries
                      collect `(setf (fdefinition ',fn) ,expr))
              ,@body)
         ,@(loop for (var fn nil) in entries
                 collect `(setf (fdefinition ',fn) ,var))))))

;;; Registry isolation --------------------------------------------------------

(defmacro with-isolated-registries ((&rest specs) &body body)
  "Execute BODY with dynamically isolated global registries/state.
Each spec in SPECS may be:
  :routes                    — fresh shiso:*routes*
  :modules                   — fresh empty shiso:*module-registry*
  (:modules :keep (kw ...))  — fresh shiso:*module-registry* keeping listed entries
  :models                    — fresh *model-registry* and *model-name-index*
  :admin                     — fresh shiso/admin:*admin-registry*
  :sitemaps                  — fresh shiso:*sitemap-registry*
  :error-pages               — fresh shiso/errors:*error-pages*
  :static                    — fresh manifest/warned/project-static-root specials
  :cache-policies            — fresh table of named cache policies
  :rate-limits               — a copy of the named rate limits, and a fresh
                               memory store"
  (let ((pre-bindings '())
        (bindings '())
        (setup-forms '()))
    (dolist (spec specs)
      (let ((kind (if (consp spec) (car spec) spec))
            (opts (if (consp spec) (cdr spec) nil)))
        (ecase kind
          (:routes
           (push `(shiso:*routes* (make-instance 'shiso:routes :mapper (myway:make-mapper)))
                 bindings))
          (:modules
           (let ((keep (getf opts :keep)))
             (if keep
                 (let ((outer (gensym "OUTER-MODULES"))
                       (k (gensym "KEY"))
                       (v (gensym "VAL"))
                       (p (gensym "PRESENT")))
                   (push `(,outer shiso:*module-registry*) pre-bindings)
                   (push `(shiso:*module-registry* (make-hash-table :test 'eq)) bindings)
                   (push `(dolist (,k ',keep)
                            (multiple-value-bind (,v ,p) (gethash ,k ,outer)
                              (when ,p
                                (setf (gethash ,k shiso:*module-registry*) ,v))))
                         setup-forms))
                 (push `(shiso:*module-registry* (make-hash-table :test 'eq)) bindings))))
          (:models
           (push `(shiso/models:*model-registry* (make-hash-table :test 'eq)) bindings)
           (push `(shiso/models/registry::*model-name-index* (make-hash-table :test 'equal)) bindings))
          (:admin
           (push `(shiso/admin:*admin-registry* (make-hash-table :test 'eq)) bindings))
          (:sitemaps
           (push `(shiso:*sitemap-registry* (make-hash-table :test 'equal)) bindings))
          (:error-pages
           (push `(errors:*error-pages* (make-hash-table :test 'eql)) bindings))
          (:cache-policies
           (push `(shiso/cache:*cache-policies* (make-hash-table :test 'eq)) bindings))
          (:rate-limits
           ;; A copy, so that Shiso's own policies, such as :auth-signup,
           ;; are still defined.
           (push `(shiso/rate-limit:*rate-limits*
                   (let ((copy (make-hash-table :test 'eq)))
                     (maphash (lambda (k v) (setf (gethash k copy) v))
                              shiso/rate-limit:*rate-limits*)
                     copy))
                 bindings)
           (push `(shiso/rate-limit:*login-rate-limit-store*
                   (make-instance 'shiso/rate-limit:memory-rate-limit-store))
                 bindings)
           (push `(shiso/rate-limit:*rate-limit-store*
                   (make-instance 'shiso/rate-limit:memory-rate-limit-store))
                 bindings))
          (:static
           (push `(shiso/static::*static-manifest* :absent) bindings)
           (push `(shiso/static::*static-manifest-path* nil) bindings)
           (push `(shiso/static::*cached-static-warned* (make-hash-table :test #'equal)) bindings)
           (push `(shiso/static:*project-static-root* nil) bindings)))))
    `(let ,(nreverse pre-bindings)
       (let ,(nreverse bindings)
         ,@(nreverse setup-forms)
         ,@body))))

;;; Fake SMTP helpers ---------------------------------------------------------

(defun smtp-accept (server &rest replies)
  "Accept one message on fake SMTP SERVER, answering each RCPT TO with the
next of REPLIES. Return the message data."
  (fake:expect server "MAIL FROM:")
  (fake:say server "250 ok")
  (dolist (reply (or replies '("250 ok")))
    (fake:expect server "RCPT TO:")
    (fake:say server reply))
  (fake:expect server "DATA")
  (fake:say server "354 go on")
  (prog1 (fake:hear-data server)
    (fake:say server "250 queued")))
