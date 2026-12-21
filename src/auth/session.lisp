(defpackage #:shiso/auth/session
  (:use #:cl)
  (:local-nicknames (#:user #:shiso/auth/user)
                    (#:store #:lack/middleware/session/store/dbi)
                    (#:req #:lack/request)
                    (#:settei #:almighty-settei)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n)
                    (#:rate-limit #:shiso/rate-limit)
                    (#:internal #:shiso/internal))
  (:export
   ;; Session model + table bootstrap
   #:session
   #:session-id
   #:session-data
   #:ensure-tables
   ;; Store factory
   #:make-store
   ;; Env-level accessors (rarely needed by callers)
   #:session-from-env
   #:session-options-from-env
   #:current-user-from-env
   ;; Public API for controllers
   #:session-value
   #:delete-session
   #:current-user
   #:authenticatedp
   #:login-user
   #:logout-user
   #:authenticate
   #:reset-login-attempts))

(in-package #:shiso/auth/session)

;;; ----------------------------------------------------------------------
;;; Mito model — owns the DDL for the sessions table that Lack reads/writes.

(mito:deftable session ()
  ((id :col-type (:varchar 64)
       :primary-key t
       :initarg :id
       :accessor session-id)
   (session-data :col-type :text
                 :initarg :session-data
                 :accessor session-data))
  (:auto-pk nil)
  (:record-timestamps nil)
  (:table-name "shiso_session"))

(defun ensure-tables ()
  "Ensure the user and session tables exist. Call after Mito is connected."
  (mito:ensure-table-exists 'user:user)
  (mito:ensure-table-exists 'session))

;;; ----------------------------------------------------------------------
;;; Store factory.

(defun make-store ()
  "Build a Lack DBI session store that reuses Mito's current connection.
Mito must be connected (mito:connect-toplevel) before the store is used."
  (store:make-dbi-store
   :connector (lambda () mito.connection:*connection*)
   :disconnector nil
   :table-name "shiso_session"
   :data-column-name "session_data"
   :id-column-name "id"))

;;; ----------------------------------------------------------------------
;;; Env-level helpers — operate directly on the Clack env plist.
;;; The session middleware writes :lack.session (hash table) and
;;; :lack.session.options (plist) into env. We store our memoized
;;; current-user under :shiso.current-user.

(defun session-from-env (env)
  (getf env :lack.session))

(defun session-options-from-env (env)
  (getf env :lack.session.options))

(defun current-user-from-env (env)
  "Return the authenticated, active user attached to ENV, or NIL."
  (let* ((session (session-from-env env))
         (user-id (and session (gethash :user-id session)))
         (u (and user-id (user:find-user-by-id user-id))))
    (and u (user:user-is-active u) u)))

;;; ----------------------------------------------------------------------
;;; Per-request API.
;;;
;;; These functions operate on `shiso/requests:*request*`, which Lack
;;; binds for each request. Controllers may call them freely.

(defun request-env ()
  (req:request-env shiso/requests:*request*))

(defun current-user ()
  "Return the authenticated user for the current request, or NIL."
  (current-user-from-env (request-env)))

(defun authenticatedp ()
  (not (null (current-user))))

(defun login-user (user)
  "Mark USER as logged in. Rotates the session ID and stamps the user's
last-login-at. Subsequent calls to `current-user' in this request return
USER."
  (let* ((env (request-env))
         (session (session-from-env env)))
    (unless session
      (error "No session in env. Is lack-middleware-session installed?"))
    (setf (gethash :user-id session) (mito:object-id user))
    ;; Rotate session id on login to prevent fixation.
    (let ((opts-cell (cdr (member :lack.session.options env))))
      (when opts-cell
        (setf (getf (car opts-cell) :change-id) t)))
    (user:touch-last-login user)
    user))

(defun request-session ()
  "The current request's session hash table, or NIL when the request has
none: under a mount DEFINE-APPLICATION gave :sessions nil, or under /static/."
  (session-from-env (request-env)))

(defun session-value (key &optional default)
  "Return the value stored under KEY in the current request's session, or
DEFAULT when there is none. The second value is true when KEY is present,
as with GETHASH. In a request without a session, return DEFAULT.

Keys are compared with EQUAL: use keywords or strings. Store numbers,
strings, symbols and lists of them, such as an ID, rather than a model
instance: the session is written to the database between requests."
  (let ((session (request-session)))
    (if session
        (gethash key session default)
        (values default nil))))

(defun (setf session-value) (value key)
  "Store VALUE under KEY in the current request's session, and return VALUE.
The session is saved, and its cookie sent, at the end of the request.
Signals an error in a request without a session."
  (let ((session (request-session)))
    (unless session
      (error "This request has no session, so SESSION-VALUE can't store ~S. ~
Requests under /static/, and under a mount given :sessions nil, have none."
             key))
    (setf (gethash key session) value)))

(defun delete-session ()
  "Delete the current request's session: its values, its database row and
the browser's cookie. The next request starts a new session. A value
stored later in the same request is lost with the session. Does nothing in
a request without a session."
  (let* ((env (request-env))
         (session (session-from-env env)))
    (when session
      (clrhash session)
      (let ((opts-cell (cdr (member :lack.session.options env))))
        (when opts-cell
          (setf (getf (car opts-cell) :expire) t)))))
  (values))

(defun logout-user ()
  "Log out the current user by deleting the session: see DELETE-SESSION."
  (delete-session))

(settei:define-setting :auth/login-account-limit settei:integer-setting
  "How many failed sign-in attempts one email address may have in
:auth/login-account-window seconds. Past it, signing in with that address is
refused until the oldest attempt expires. 0 turns the limit off."
  :minimum 0
  :default 5)

(settei:define-setting :auth/login-account-window settei:integer-setting
  "The seconds over which :auth/login-account-limit counts failed attempts."
  :minimum 1
  :default 900)

(settei:define-setting :auth/login-ip-limit settei:integer-setting
  "How many failed sign-in attempts one client address may have in
:auth/login-ip-window seconds, whatever the email addresses. 0 turns the
limit off."
  :minimum 0
  :default 20)

(settei:define-setting :auth/login-ip-window settei:integer-setting
  "The seconds over which :auth/login-ip-limit counts failed attempts."
  :minimum 1
  :default 900)

(defun normalize-email (email)
  (string-downcase (string-trim '(#\Space #\Tab) email)))

(defun account-key (email)
  (format nil "login:account:~A" (normalize-email email)))

(defun ip-key (ip)
  "The key for the client address IP. It is normalized and bucketed as route
limits count it, so an IPv6 client counts as its /64 network."
  (format nil "login:ip:~A" (rate-limit:address-bucket ip)))

(defun account-limit (email)
  "(KEY LIMIT WINDOW) for EMAIL's failed attempts, or NIL when off."
  (let ((limit (internal:setting-value :auth/login-account-limit 5)))
    (when (and (plusp limit) (stringp email))
      (list (account-key email) limit (internal:setting-value :auth/login-account-window 900)))))

(defun ip-limit (ip)
  "(KEY LIMIT WINDOW) for the client address IP's failed attempts, or NIL."
  (let ((limit (internal:setting-value :auth/login-ip-limit 20)))
    (when (and (plusp limit) ip)
      (list (ip-key ip) limit (internal:setting-value :auth/login-ip-window 900)))))

(defun refuse-attempt (seconds)
  (error 'errors:too-many-requests
         :retry-after seconds
         :message (i18n:translate "auth-too-many-attempts"
                                  :default "Too many failed sign-in attempts. Try again later.")))

(defun claim-attempt (account ip)
  "Refuse the attempt when ACCOUNT or IP, each (KEY LIMIT WINDOW) or NIL, has
no attempts left. Otherwise take one of ACCOUNT's attempts now, before the
password is checked. So parallel attempts on one account can't pass the check
together and all try a password."
  (let ((store rate-limit:*rate-limit-store*))
    (multiple-value-bind (ip-allowed remaining ip-seconds)
        (if ip (apply #'rate-limit:store-peek store ip) (values t nil 0))
      (declare (ignore remaining))
      (cond
        ((not ip-allowed)
         ;; The wait is the longest of the limits that refuse.
         (refuse-attempt
          (max ip-seconds
               (if account
                   (multiple-value-bind (allowed remaining seconds)
                       (apply #'rate-limit:store-peek store account)
                     (declare (ignore remaining))
                     (if allowed 0 seconds))
                   0))))
        (account
         (multiple-value-bind (allowed remaining seconds)
             (apply #'rate-limit:store-hit store account)
           (declare (ignore remaining))
           (unless allowed
             (refuse-attempt seconds))))))))

(defun authenticate (email plaintext-password
                     &key (rate-limit t) (client-address nil client-address-p))
  "Return the user matching EMAIL + PLAINTEXT-PASSWORD, or NIL.
Does not log the user in — the caller decides whether to call `login-user'.

Failed attempts are counted per email address and per client address (see
:auth/login-account-limit and :auth/login-ip-limit). Past either limit, this
signals SHISO:TOO-MANY-REQUESTS with Retry-After, without checking the
password. A success clears the email address's count, but not the client
address's. CLIENT-ADDRESS defaults to the current request's. With
RATE-LIMIT NIL, nothing is counted or checked."
  (let* ((limiting (and rate-limit (rate-limit:rate-limit-enabled-p)))
         (account (and limiting (account-limit email)))
         (ip (and limiting
                  (ip-limit (if client-address-p
                                client-address
                                (rate-limit:client-address))))))
    ;; The account's attempt is counted here, and kept if it fails.
    (claim-attempt account ip)
    (let ((u (user:find-user-by-email email)))
      (cond
        ((and u
              (user:user-is-active u)
              (user:check-password u plaintext-password))
         (when account
           (rate-limit:store-reset rate-limit:*rate-limit-store* (first account)))
         u)
        (t
         ;; Counted alike whether the address has an account or not, so the
         ;; limit doesn't tell anyone which addresses do.
         (when ip
           (apply #'rate-limit:store-record rate-limit:*rate-limit-store* ip))
         nil)))))

(defun reset-login-attempts (&key email ip)
  "Forget the failed sign-in attempts counted for EMAIL, for the client
address IP, or both, so that they may try again at once. An IPv6 address
clears the count of its /64 network."
  (let ((store rate-limit:*rate-limit-store*))
    (when email
      (rate-limit:store-reset store (account-key email)))
    (when ip
      (rate-limit:store-reset store (ip-key ip))))
  (values))
