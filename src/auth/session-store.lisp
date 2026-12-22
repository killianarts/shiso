(defpackage #:shiso/auth/session-store
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal)
                    (#:lack-store #:lack/middleware/session/store)
                    (#:req #:lack/request))
  (:export
   #:ensure-session-table
   #:session-store
   #:make-store
   #:wrap-session
   #:clear-expired-sessions
   #:unix-now))

(in-package #:shiso/auth/session-store)

;;;; Sessions, kept in the shiso_session table, and the middleware that finds
;;;; a request's session by its cookie.
;;;;
;;;; The middleware puts in the env what Lack's session middleware does, so
;;;; that Lack's CSRF functions and code written for Lack still work:
;;;; :lack.session, a hash table, and :lack.session.options, a plist of :id,
;;;; :new-session, :change-id and :expire. It differs in that a session ID is
;;;; always one the server made, and that a session ends.

(settei:define-setting :session/idle-timeout settei:integer-setting
  "How long a session lasts without a request, in seconds. By default, 14
days. 0 turns this limit off."
  :minimum 0
  :default 1209600)

(settei:define-setting :session/absolute-timeout settei:integer-setting
  "How long a session lasts in all, in seconds, from the sign-in or the
first visit. By default, 30 days. 0 turns this limit off."
  :minimum 0
  :default 2592000)

(defun idle-timeout ()
  (internal:setting-value :session/idle-timeout 1209600))

(defun absolute-timeout ()
  (internal:setting-value :session/absolute-timeout 2592000))

(defun unix-now ()
  "The time in seconds since 1970, UTC."
  (- (get-universal-time) 2208988800))

;;; The table ----------------------------------------------------------------

(defparameter *table* "shiso_session")

(defun table-columns (connection)
  "The names of the session table's columns, or NIL when there's no table."
  (when (mito.db:table-exists-p connection *table*)
    (mapcar #'first (mito.db:column-definitions connection *table*))))

(defun ensure-session-table (&key (connection mito:*connection*))
  "Make the session table, shiso_session, if it isn't there. SHISO:START
and SHISO:MIGRATE call this.

A table from Shiso 1.0 has no times in it, so its sessions can't expire. This
replaces such a table with an empty one, and everyone signs in again."
  (unless connection
    (error "No active database connection. Call mito:connect-toplevel first, or pass :connection."))
  (let ((columns (table-columns connection)))
    (when (and columns (not (member "last_seen_at" columns :test #'string-equal)))
      (dbi:do-sql connection (format nil "DROP TABLE ~A" *table*))
      (internal:write-log
       (format nil "~&[~A] SESSION Replaced the ~A table with one whose sessions expire. Everyone has to sign in again.~%"
               (internal:format-utc-timestamp) *table*))
      (setf columns nil))
    (unless columns
      (dbi:do-sql connection
        (format nil "CREATE TABLE IF NOT EXISTS ~A (~
id VARCHAR(64) NOT NULL PRIMARY KEY, session_data TEXT NOT NULL, user_id BIGINT, ~
created_at BIGINT NOT NULL, last_seen_at BIGINT NOT NULL)"
                *table*))
      (dbi:do-sql connection
        (format nil "CREATE INDEX ~A_user_id ON ~:*~A (user_id)" *table*))))
  t)

;;; Session data as text ------------------------------------------------------

;; cl-marshal's form, printed and in base64, as in Shiso 1.0. It keeps
;; symbols and lists, which JSON wouldn't. The standard syntax makes the text
;; independent of *PACKAGE*, and without *READ-EVAL* a row can't run code.
(defmacro with-session-syntax (&body body)
  `(with-standard-io-syntax
     (let ((*read-eval* nil)
           ;; SBCL would write a base string as #.(coerce ...).
           (*print-readably* nil))
       ,@body)))

(defun serialize (session)
  (cl-base64:usb8-array-to-base64-string
   (trivial-utf-8:string-to-utf-8-bytes
    (with-session-syntax (prin1-to-string (marshal:marshal session))))))

(defun deserialize (text)
  "The session hash table in TEXT, or NIL, with a line in the log, when TEXT
can't be read."
  (handler-case
      (let ((session (with-session-syntax
                       (marshal:unmarshal
                        (read-from-string
                         (trivial-utf-8:utf-8-bytes-to-string
                          (cl-base64:base64-string-to-usb8-array text)))))))
        (check-type session hash-table)
        session)
    (error (condition)
      (internal:write-log
       (format nil "~&[~A] SESSION Shiso can't read a session, and ignores it: ~A~%"
               (internal:format-utc-timestamp) (type-of condition)))
      nil)))

;;; Rows ----------------------------------------------------------------------

(defstruct row
  "A session's row: its ID, its data as text, and its times in Unix seconds."
  id data created-at last-seen-at)

(defun do-sql (control &rest parameters)
  (dbi:do-sql mito:*connection* (format nil control *table*) parameters))

(defun fetch-one (control &rest parameters)
  (dbi:fetch (dbi:execute (dbi:prepare mito:*connection* (format nil control *table*))
                          parameters)))

(defun row-expired-p (row now)
  (let ((idle (idle-timeout)) (absolute (absolute-timeout)))
    (or (and (plusp idle) (> (- now (row-last-seen-at row)) idle))
        (and (plusp absolute) (> (- now (row-created-at row)) absolute)))))

(defun delete-row (id)
  (do-sql "DELETE FROM ~A WHERE id = ?" id))

(defun fetch-row (id)
  "The row of the session ID, or NIL when there's none or it has expired."
  (let ((found (fetch-one "SELECT session_data, created_at, last_seen_at FROM ~A WHERE id = ?"
                          id)))
    (when found
      (let ((row (make-row :id id
                           :data (getf found :|session_data|)
                           :created-at (getf found :|created_at|)
                           :last-seen-at (getf found :|last_seen_at|))))
        (if (row-expired-p row (unix-now))
            (progn (delete-row id) nil)
            row)))))

(defun session-user-id (session)
  (let ((id (gethash :user-id session)))
    (and (integerp id) id)))

(defun insert-row (id session)
  (let ((now (unix-now)))
    (do-sql "INSERT INTO ~A (id, session_data, user_id, created_at, last_seen_at) VALUES (?, ?, ?, ?, ?)"
      id (serialize session) (session-user-id session) now now)))

(defun touch-interval ()
  "How old last_seen_at gets before a request writes it again, in seconds. A
write for each request would make readers wait for SQLite's one writer."
  (let ((idle (idle-timeout)))
    (if (plusp idle) (min 60 (floor idle 10)) 60)))

(defun update-row (row session)
  "Save SESSION in ROW if it changed, and the time if it is old. It changes
only a row that is there: a slow request can't bring back a session that
another request deleted meanwhile, as at sign-out."
  (let ((data (serialize session))
        (now (unix-now)))
    (cond ((not (string= data (row-data row)))
           (do-sql "UPDATE ~A SET session_data = ?, user_id = ?, last_seen_at = ? WHERE id = ?"
             data (session-user-id session) now (row-id row)))
          ((>= (- now (row-last-seen-at row)) (max 1 (touch-interval)))
           (do-sql "UPDATE ~A SET last_seen_at = ? WHERE id = ?" now (row-id row))))))

(defun clear-expired-sessions ()
  "Delete the sessions that have expired, and return how many there were.
Shiso deletes an expired session when its browser comes back. This deletes the
others. The command `clearsessions' calls it."
  (let* ((now (unix-now))
         (idle (idle-timeout))
         (absolute (absolute-timeout))
         ;; A limit that is off matches no row.
         (seen-before (if (plusp idle) (- now idle) -1))
         (made-before (if (plusp absolute) (- now absolute) -1)))
    (dbi:with-transaction mito:*connection*
      (let ((count (getf (fetch-one "SELECT COUNT(*) AS n FROM ~A WHERE last_seen_at < ? OR created_at < ?"
                                    seen-before made-before)
                         :|n|)))
        (do-sql "DELETE FROM ~A WHERE last_seen_at < ? OR created_at < ?"
          seen-before made-before)
        count))))

;;; Lack's store protocol -------------------------------------------------------

(defstruct (session-store (:include lack-store:store) (:constructor make-store ()))
  "The shiso_session table, for code that uses Lack's session store functions.")

(defmethod lack-store:fetch-session ((store session-store) id)
  (let ((row (fetch-row id)))
    (and row (deserialize (row-data row)))))

(defmethod lack-store:store-session ((store session-store) id session)
  (let ((row (fetch-row id)))
    (if row
        (update-row row session)
        (insert-row id session))))

(defmethod lack-store:remove-session ((store session-store) id)
  (delete-row id))

;;; The cookie ------------------------------------------------------------------

(defparameter *cookie-name* "lack.session")

(defun make-session-id ()
  (ironclad:byte-array-to-hex-string (ironclad:random-data 20)))

(defun session-id-p (value)
  (and (stringp value)
       (= (length value) 40)
       (every (lambda (char) (find char "0123456789abcdef")) value)))

(defun cookie-session-id (env)
  "The session ID in ENV's cookie, or NIL when there's none or it is malformed."
  (let ((id (cdr (assoc *cookie-name*
                        (ignore-errors (req:request-cookies (req:make-request env)))
                        :test #'string=))))
    (and (session-id-p id) id)))

(defun cookie-attributes (secure)
  (format nil "Path=/; HttpOnly; SameSite=Lax~:[~;; Secure~]" secure))

(defun session-cookie (id secure)
  "The Set-Cookie value for the session ID. The browser keeps it as long as
the session can last, and no more than the 400 days browsers allow. The idle
limit is the server's to keep: a cookie that followed it would have to be sent
again and again, and a response that sets a cookie can't be cached."
  (let ((absolute (absolute-timeout)))
    (format nil "~A=~A; Max-Age=~D; ~A"
            *cookie-name* id
            (if (plusp absolute) (min absolute 34560000) 34560000)
            (cookie-attributes secure))))

(defun expired-cookie (secure)
  "The Set-Cookie value that makes the browser forget its session. The date is
long past, so that a wrong clock doesn't matter."
  (format nil "~A=; Max-Age=0; Expires=Thu, 01 Jan 1970 00:00:00 GMT; ~A"
          *cookie-name* (cookie-attributes secure)))

(defun add-cookie (response cookie)
  "RESPONSE with a Set-Cookie header. A streaming response, (status headers),
keeps its two elements, so that the server still hands back a writer."
  (destructuring-bind (status headers &rest body) response
    (list* status (append headers (list :set-cookie cookie)) body)))

;;; The middleware ----------------------------------------------------------------

(defun finish-session (response session options row secure)
  "Save SESSION as OPTIONS, which the application may have changed, say. ROW
is its row, or NIL for a new session. Return RESPONSE, with the cookie if the
browser needs one."
  (cond
    ((getf options :expire)
     (when row
       (delete-row (row-id row)))
     ;; Without a row too: the browser may hold the ID of an ended session.
     (add-cookie response (expired-cookie secure)))
    ((and (null row) (zerop (hash-table-count session)))
     response)
    ((or (null row) (getf options :change-id))
     (let ((id (if row (make-session-id) (getf options :id))))
       (dbi:with-transaction mito:*connection*
         (when row
           (delete-row (row-id row)))
         (insert-row id session))
       (add-cookie response (session-cookie id secure))))
    (t
     (update-row row session)
     response)))

(defun wrap-session (app &key secure)
  "Middleware: give each request its session. The cookie is Secure when SECURE
is true.

A session ID that the table doesn't hold gets a new session with a new ID. An
attacker can't choose the ID of someone's session, and so can't know it.

A new session is saved, and its cookie sent, once something is stored in it."
  (lambda (env)
    (let* ((id (cookie-session-id env))
           (row (and id (fetch-row id)))
           (stored (and row (deserialize (row-data row))))
           (row (and stored row))
           (session (or stored (make-hash-table :test 'equal)))
           (env (list* :lack.session session
                       :lack.session.options
                       (list :id (if row id (make-session-id))
                             :new-session (null row) :change-id nil :expire nil)
                       env))
           (response (funcall app env)))
      (flet ((finish (response)
               (finish-session response session (getf env :lack.session.options)
                               row secure)))
        (if (functionp response)
            (lambda (responder)
              (funcall response (lambda (response)
                                  (funcall responder (finish response)))))
            (finish response))))))
