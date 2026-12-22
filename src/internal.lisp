(defpackage #:shiso/internal
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei))
  (:export
   ;; Plists
   #:plist-remove-keys
   #:plist-remove-key
   ;; Clack env
   #:env-header
   #:env-request-path
   ;; URLs
   #:url-host
   #:safe-local-path-p
   #:host-allowed-p
   #:valid-host-p
   ;; JSON
   #:write-json-escaped
   #:write-json-string
   #:json-escape
   #:to-json
   ;; Formatting & timestamps
   #:format-utc-timestamp
   #:format-datetime-local
   #:humanize-symbol
   ;; Numbers
   #:exact-number
   #:format-decimal
   ;; Logging
   #:write-log
   ;; Settings
   #:setting-value
   ;; Registries
   #:define-registry
   ;; Directories and paths
   #:resolve-existing-directory
   #:safe-relative-path-p
   #:file-under
   #:inside-directory-p))

(in-package #:shiso/internal)

;;;; Small internal utilities shared across Shiso's subsystems. Loaded first so
;;;; early modules (settings, static, errors, timing, mail) can call them
;;;; without circular dependencies or copy-pasted helpers.

;;; Registries ----------------------------------------------------------------

(defmacro define-registry (&key var (test 'eq) parameter initial-contents
                             key-normalizer documentation
                             register-fn find-fn remove-fn list-fn
                             not-found-message)
  "Define VAR, a hash table with TEST, and the functions that use it.

VAR is defined with DEFVAR, or with DEFPARAMETER when PARAMETER is true.
INITIAL-CONTENTS is a form that returns an alist of (key . value) to start
with. KEY-NORMALIZER, a function name, is applied to the key that each
generated function receives.

REGISTER-FN, FIND-FN, REMOVE-FN and LIST-FN each name a function to define:
NAME or (NAME DOCSTRING). Omit one to define no such function.

  REGISTER-FN (key value)  stores VALUE under KEY and returns VALUE.
  FIND-FN     (key)        returns the value, or NIL. With NOT-FOUND-MESSAGE,
                           a format control that receives KEY, it signals an
                           error instead of returning NIL.
  REMOVE-FN   (key)        removes KEY and returns true if it was there.
  LIST-FN     ()           returns the keys."
  (flet ((fn-name (spec) (if (consp spec) (first spec) spec))
         (fn-doc (spec) (when (consp spec) (list (second spec))))
         (key-form (form) (if key-normalizer `(,key-normalizer ,form) form)))
    `(progn
       (,(if parameter 'defparameter 'defvar) ,var
         ,(if initial-contents
              `(let ((table (make-hash-table :test ',test)))
                 (loop for (key . value) in ,initial-contents
                       do (setf (gethash key table) value))
                 table)
              `(make-hash-table :test ',test))
         ,@(when documentation (list documentation)))
       ,@(when register-fn
           `((defun ,(fn-name register-fn) (name value)
               ,@(fn-doc register-fn)
               (setf (gethash ,(key-form 'name) ,var) value))))
       ,@(when find-fn
           `((defun ,(fn-name find-fn) (name)
               ,@(fn-doc find-fn)
               ,(if not-found-message
                    `(or (gethash ,(key-form 'name) ,var)
                         (error ,not-found-message name))
                    `(values (gethash ,(key-form 'name) ,var))))))
       ,@(when remove-fn
           `((defun ,(fn-name remove-fn) (name)
               ,@(fn-doc remove-fn)
               (remhash ,(key-form 'name) ,var))))
       ,@(when list-fn
           `((defun ,(fn-name list-fn) ()
               ,@(fn-doc list-fn)
               (loop for key being the hash-keys of ,var collect key)))))))

;;; Directories ---------------------------------------------------------------

(defun resolve-existing-directory (baked &optional relative)
  "The directory BAKED, a path recorded when the program was compiled, if it
exists. Otherwise RELATIVE under the current directory, if that exists, as on a
machine the program was copied to. Otherwise NIL."
  (flet ((existing (directory)
           (and directory
                (uiop:directory-exists-p directory)
                (uiop:ensure-directory-pathname directory))))
    (or (existing baked)
        (and relative
             (existing (merge-pathnames relative (uiop:getcwd)))))))

(defun safe-relative-path-p (path)
  "True when PATH, which may come from a request, can only name a file inside
the directory it is merged with. It has no empty, \".\" or \"..\" segment, so it
isn't absolute. No segment starts with \"~\", which would name a home
directory, and there is no backslash, which would escape a character."
  (and (notany (lambda (char) (member char '(#\\ #\Nul))) path)
       (loop for segment in (uiop:split-string path :separator "/")
             never (or (member segment '("" "." "..") :test #'string=)
                       (char= (char segment 0) #\~)))))

(defun file-under (relative-path directory)
  "The pathname of RELATIVE-PATH, written with \"/\", under DIRECTORY. It isn't
read as a Lisp namestring, in which \"SYS:\" would name a logical host and so
lead anywhere."
  (uiop:merge-pathnames* (uiop:parse-unix-namestring relative-path) directory))

(defun inside-directory-p (file directory)
  "True when FILE exists, and is in DIRECTORY once every symbolic link is
followed. DIRECTORY may be a link itself."
  (let ((file (ignore-errors (truename file)))
        (directory (ignore-errors (truename directory))))
    (and file directory (uiop:subpathp file directory) t)))

;;; Plists --------------------------------------------------------------------

(defun plist-remove-keys (plist keys)
  "Return a fresh plist like PLIST without any pair whose key is in KEYS."
  (loop for (k v) on plist by #'cddr
        unless (member k keys :test #'eq)
          collect k and collect v))

(defun plist-remove-key (plist key)
  "Return a fresh plist like PLIST without any pair whose key is EQ to KEY."
  (loop for (k v) on plist by #'cddr
        unless (eq k key)
          collect k and collect v))

;;; Clack env -----------------------------------------------------------------

(defun env-header (env name)
  "Return request header NAME (a lowercase string, e.g. \"cookie\") from Clack
ENV, or NIL. Handles both hash-table and plist :headers representations."
  (let ((headers (and env (getf env :headers))))
    (cond
      ((null headers) nil)
      ((hash-table-p headers)
       (or (gethash name headers)
           (let ((kw (find-symbol (string-upcase name) :keyword)))
             (and kw (gethash kw headers)))))
      ((listp headers)
       (let ((kw (find-symbol (string-upcase name) :keyword)))
         (and kw (getf headers kw)))))))

(defun env-request-path (env)
  "Return the request path from ENV without its query string."
  (let* ((uri (or (getf env :request-uri) (getf env :path-info) "/"))
         (end (position #\? uri)))
    (subseq uri 0 end)))

;;; URLs ----------------------------------------------------------------------

(defun url-host (url)
  "Return the host (and optional port) of URL without scheme or path:
\"almightylisp.com\" for \"https://almightylisp.com/path\"."
  (let* ((start (let ((scheme (search "://" url)))
                  (if scheme (+ scheme 3) 0)))
         (end (position #\/ url :start start)))
    (subseq url start end)))

;; Browsers read "\" as "/", and drop tabs and newlines from a URL. So
;; "/\evil.com" and "/<Tab>/evil.com" both lead to evil.com.
(defun safe-local-path-p (url)
  "True when URL, which may come from a request, can only lead to this site. It
starts with one \"/\", and holds no backslash and no control character."
  (and (stringp url)
       (plusp (length url))
       (char= (char url 0) #\/)
       (not (and (> (length url) 1) (char= (char url 1) #\/)))
       (notany (lambda (char)
                 (or (char= char #\\)
                     (< (char-code char) 32)
                     (= (char-code char) 127)))
               url)))

(defun split-host (host)
  "The name in HOST, and what follows its \":\", or NIL: \"localhost\" and
\"5000\" for \"localhost:5000\". An IPv6 name keeps its brackets."
  (let* ((bracket (position #\] host))
         (colon (position #\: host :start (or bracket 0))))
    (values (subseq host 0 colon)
            (and colon (subseq host (1+ colon))))))

(defun valid-host-p (host &key wildcard-port)
  "True when HOST is written as a Host header is: a name or an address, and
perhaps a port. With WILDCARD-PORT, the port may be \"*\"."
  (and (stringp host)
       (multiple-value-bind (name port) (split-host host)
         (flet ((ascii-alphanumeric-p (char)
                  (and (< (char-code char) 128) (alphanumericp char))))
           (and (plusp (length name))
                (if (char= (char name 0) #\[)
                    (and (> (length name) 2)
                         (char= (char name (1- (length name))) #\])
                         (every (lambda (char)
                                  (or (digit-char-p char 16) (find char ":.")))
                                (subseq name 1 (1- (length name)))))
                    (every (lambda (char)
                             (or (ascii-alphanumeric-p char) (find char "-._")))
                           name))
                (or (null port)
                    (and wildcard-port (string= port "*"))
                    (and (<= 1 (length port) 5)
                         (every (lambda (char) (char<= #\0 char #\9)) port))))))))

(defun host-allowed-p (host allowed)
  "True when HOST is one of ALLOWED, a list of hosts. An entry that ends in
\":*\" allows its name with any port, or with none."
  (and (valid-host-p host)
       (let ((name (split-host host)))
         (some (lambda (entry)
                 (multiple-value-bind (entry-name entry-port) (split-host entry)
                   (if (equal entry-port "*")
                       (string-equal name entry-name)
                       (string-equal host entry))))
               allowed))))

;;; JSON ----------------------------------------------------------------------

(defun write-json-escaped (string stream)
  "Write STRING to STREAM with JSON special and control characters escaped
(without surrounding quotes)."
  (loop for ch across string
        do (case ch
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return (write-string "\\r" stream))
             (#\Tab (write-string "\\t" stream))
             (t (if (< (char-code ch) 32)
                    (format stream "\\u~4,'0X" (char-code ch))
                    (write-char ch stream))))))

(defun write-json-string (string stream)
  "Write STRING to STREAM as a quoted JSON string literal."
  (write-char #\" stream)
  (write-json-escaped string stream)
  (write-char #\" stream))

;;; Lisp data as JSON, for Datastar signals and HTMX triggers

(defun camel-case (name)
  "\"user-name\" as \"userName\"."
  (let ((parts (uiop:split-string name :separator "-")))
    (format nil "~A~{~:(~A~)~}" (first parts) (rest parts))))

(defun json-plist-p (list)
  "True when LIST is a proper list of keyword keys and values."
  (and (consp list)
       (do ((tail list (cddr tail)))
           ((atom tail) (null tail))
         (unless (and (keywordp (car tail)) (consp (cdr tail)))
           (return nil)))))

(defun json-alist-p (list)
  (and (consp list)
       (null (cdr (last list)))
       (every (lambda (entry)
                (and (consp entry)
                     (or (stringp (car entry)) (keywordp (car entry)))))
              list)))

(defun to-json (value &key (key-case :camel))
  "VALUE as a JSON string. A hash table, plist or alist is an object; another
list or a vector is an array. T is true, NIL is false and :NULL is null.
Strings and numbers are themselves. A keyword key, or a keyword value, is
written in KEY-CASE: :CAMEL makes :USER-NAME \"userName\", and :LOWER makes it
\"user-name\"."
  (labels ((key (key)
             (etypecase key
               (string key)
               (symbol (let ((name (string-downcase (symbol-name key))))
                         (if (eq key-case :camel) (camel-case name) name)))
               (integer (princ-to-string key))))
           (object (pairs)
             (let ((table (make-hash-table :test 'equal)))
               (loop for (k . v) in pairs
                     do (setf (gethash (key k) table) (convert v)))
               table))
           (convert (value)
             (cond
               ((eq value t) 'yason:true)
               ((null value) 'yason:false)
               ((eq value :null) :null)
               ((hash-table-p value)
                (let ((pairs '()))
                  (maphash (lambda (k v) (push (cons k v) pairs)) value)
                  (object pairs)))
               ((json-plist-p value)
                (object (loop for (k v) on value by #'cddr collect (cons k v))))
               ((json-alist-p value) (object value))
               ((consp value) (map 'vector #'convert value))
               ((and (vectorp value) (not (stringp value))) (map 'vector #'convert value))
               ((keywordp value) (key value))
               (t value))))
    (yason:with-output-to-string* ()
      (yason:encode (convert value)))))

(defun json-escape (string)
  "Return STRING with JSON special and control characters escaped."
  (with-output-to-string (out)
    (write-json-escaped string out)))

;;; Formatting & timestamps ---------------------------------------------------

(defun format-utc-timestamp (&optional (universal-time (get-universal-time))
                                       &key (separator #\Space))
  "Format UNIVERSAL-TIME in UTC as YYYY-MM-DD<SEPARATOR>HH:MM:SSZ."
  (multiple-value-bind (s m h d mo y)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0D~C~2,'0D:~2,'0D:~2,'0DZ"
            y mo d separator h m s)))

(defun format-datetime-local (timestamp)
  "Format a local-time:timestamp for HTML datetime-local input (no timezone offset)."
  (local-time:format-timestring
   nil timestamp
   :format '(:year "-" (:month 2) "-" (:day 2) "T" (:hour 2) ":" (:min 2) ":" (:sec 2))))

(defun humanize-symbol (symbol)
  "Turn a Lisp symbol such as CREATED-AT into \"Created At\"."
  (string-capitalize
   (substitute #\Space #\-
               (string-downcase (symbol-name symbol)))))

;;; Numbers -------------------------------------------------------------------

(defun exact-number (number)
  "NUMBER as the rational that its digits spell: a float such as 9.99 becomes
999/100. An infinity or a NaN, and any other number, is returned as it is."
  (or (and (floatp number)
           (ignore-errors
            (and (<= (- most-positive-double-float) number most-positive-double-float)
                 (rationalize number))))
      number))

(defun format-ratio (number)
  "The rational NUMBER in plain decimal notation. A fraction that never ends
stops after 30 digits."
  (multiple-value-bind (whole fraction) (truncate (abs number))
    (with-output-to-string (out)
      (when (minusp number)
        (write-char #\- out))
      (format out "~D" whole)
      (unless (zerop fraction)
        (write-char #\. out)
        (loop repeat 30
              until (zerop fraction)
              do (multiple-value-bind (digit rest) (truncate (* fraction 10))
                   (format out "~D" digit)
                   (setf fraction rest)))))))

(defun format-decimal (number)
  "The real NUMBER in plain decimal notation, such as \"12.5\". A float gets
the fewest digits that read back as the same float."
  (cond ((not (floatp number)) (format-ratio number))
        ;; An infinity or a NaN has no digits.
        ((not (rationalp (exact-number number))) (princ-to-string number))
        (t (let ((text (format nil "~F" number)))
             (if (find #\. text)
                 (string-right-trim "." (string-right-trim "0" text))
                 text)))))

;;; Settings ------------------------------------------------------------------

(defun setting-value (name default)
  "The value of setting NAME, or DEFAULT when settings can't be read, as in a
test that loaded none. An explicit NIL or 0 is kept."
  (handler-case (settei:setting name)
    (error () default)))

;;; Logging -------------------------------------------------------------------

(defun write-log (text)
  "Write TEXT to *ERROR-OUTPUT* (journald under systemd), with secret
settings' values masked."
  (ignore-errors
   (write-string (or (ignore-errors (settei:redact text)) text) *error-output*)
   (force-output *error-output*)))
