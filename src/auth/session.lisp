(defpackage #:shiso/auth/session
  (:use #:cl)
  (:local-nicknames (#:user #:shiso/auth/user)
                    (#:pw #:shiso/auth/password)
                    (#:store #:shiso/auth/session-store)
                    (#:req #:lack/request)
                    (#:settei #:almighty-settei)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n)
                    (#:rate-limit #:shiso/rate-limit)
                    (#:internal #:shiso/internal))
  (:import-from #:shiso/auth/session-store #:make-store)
  (:export
   ;; Tables and the store
   #:ensure-tables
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
   #:update-session-auth-hash
   #:*session-keys-kept-at-login*
   #:logout-user
   #:authenticate
   #:reset-login-attempts))

(in-package #:shiso/auth/session)

;;; ----------------------------------------------------------------------
;;; The tables.

(defun ensure-tables ()
  "Ensure the user and session tables exist. Call after Mito is connected."
  (mito:ensure-table-exists 'user:user)
  (store:ensure-session-table))

;;; ----------------------------------------------------------------------
;;; Env-level helpers — operate directly on the Clack env plist.
;;; The session middleware writes :lack.session (hash table) and
;;; :lack.session.options (plist) into env.

(defun session-from-env (env)
  (getf env :lack.session))

(defun session-options-from-env (env)
  (getf env :lack.session.options))

(defun session-auth-hash (user)
  "What a session keeps to show that USER signed in with the password USER
has now: a hash of the stored password hash, so that the session doesn't hold
that one. A new password gives another."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256
    (trivial-utf-8:string-to-utf-8-bytes
     (format nil "shiso-session:~A" (user:user-password-hash user))))))

(defun session-auth-hash-valid-p (session user)
  (let ((hash (gethash :auth-hash session)))
    (and (stringp hash)
         (ironclad:constant-time-equal
          (trivial-utf-8:string-to-utf-8-bytes hash)
          (trivial-utf-8:string-to-utf-8-bytes (session-auth-hash user))))))

(defun current-user-from-env (env)
  "Return the authenticated, active user attached to ENV, or NIL. A session
from before the user's password last changed is signed out."
  (let* ((session (session-from-env env))
         (user-id (and session (gethash :user-id session)))
         (u (and user-id (user:find-user-by-id user-id))))
    (and u
         (user:user-is-active u)
         (session-auth-hash-valid-p session u)
         u)))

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

(defun change-session-id (env)
  "Give ENV's session a new ID when the request ends."
  (let ((opts-cell (cdr (member :lack.session.options env))))
    (when opts-cell
      (setf (getf (car opts-cell) :change-id) t))))

(defvar *session-keys-kept-at-login* '()
  "The session keys that LOGIN-USER keeps, such as (:cart). It removes every
other, so that what someone else stored in this browser's session, or a
previous user of it, doesn't follow USER.")

(defun login-user (user)
  "Mark USER as logged in, and stamp the user's last-login-at. Subsequent
calls to `current-user' in this request return USER.

The session starts afresh, with a new ID and a new CSRF token. Its values are
removed, except those whose keys *SESSION-KEYS-KEPT-AT-LOGIN* lists."
  (let* ((env (request-env))
         (session (session-from-env env)))
    (unless session
      (error "No session in env. Is Shiso's session middleware installed?"))
    (let ((kept (loop for key in *session-keys-kept-at-login*
                      for (value present) = (multiple-value-list (gethash key session))
                      when present
                        collect (cons key value))))
      (clrhash session)
      (loop for (key . value) in kept
            do (setf (gethash key session) value)))
    (setf (gethash :user-id session) (mito:object-id user)
          (gethash :auth-hash session) (session-auth-hash user))
    ;; A new ID, to prevent fixation.
    (change-session-id env)
    (user:touch-last-login user)
    user))

(defun update-session-auth-hash (user)
  "Keep USER signed in to the current session after a password change. Call it
after `set-password' in a page where users change their own password. Their
other sessions, on other devices, are signed out. The session gets a new ID."
  (let* ((env (request-env))
         (session (session-from-env env)))
    (when session
      (setf (gethash :auth-hash session) (session-auth-hash user))
      (change-session-id env)))
  user)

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
  "How many failed sign-in attempts one client address may have on one email
address in :auth/login-account-window seconds. Past it, that client can't sign
in with that address until the oldest attempt expires. 0 turns the limit off."
  :minimum 0
  :default 5)

(settei:define-setting :auth/login-account-total-limit settei:integer-setting
  "How many failed sign-in attempts one email address may have in
:auth/login-account-window seconds, from all client addresses together. Past
it, nobody can sign in with that address until the oldest attempt expires. It
stops an attacker who has many addresses. Keep it well above
:auth/login-account-limit, since a stranger can use it to lock someone out.
0 turns the limit off."
  :minimum 0
  :default 30)

(settei:define-setting :auth/login-account-window settei:integer-setting
  "The seconds over which :auth/login-account-limit and
:auth/login-account-total-limit count failed attempts."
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

(defun account-key (email)
  (format nil "login:account:~A" (user:normalize-email email)))

(defun pair-key (email ip)
  "The key for attempts on EMAIL from the client address IP, or from an
unknown one when IP is NIL."
  (format nil "~A~A" (pair-prefix email)
          (if ip (rate-limit:address-bucket ip) "unknown")))

(defun pair-prefix (email)
  "What the keys for EMAIL and any client address start with."
  (format nil "login:pair:~A|" (user:normalize-email email)))

(defun ip-key (ip)
  "The key for the client address IP. It is normalized and bucketed as route
limits count it, so an IPv6 client counts as its /64 network."
  (format nil "login:ip:~A" (rate-limit:address-bucket ip)))

(defun login-limits (email ip)
  "The limits on an attempt to sign in as EMAIL from the client address IP,
each (KEY LIMIT WINDOW). The first is the pair's, or NIL when it is off."
  (let ((window (internal:setting-value :auth/login-account-window 900)))
    (flet ((entry (limit key window)
             (when (plusp limit) (list key limit window))))
      (let ((pair (and (stringp email)
                       (entry (internal:setting-value :auth/login-account-limit 5)
                              (pair-key email ip) window))))
        (cons pair
              (remove nil
                      (list (and (stringp email)
                                 (entry (internal:setting-value
                                         :auth/login-account-total-limit 30)
                                        (account-key email) window))
                            (and ip
                                 (entry (internal:setting-value :auth/login-ip-limit 20)
                                        (ip-key ip)
                                        (internal:setting-value :auth/login-ip-window
                                                                900))))))))))

(defun refuse-attempt (seconds)
  (error 'errors:too-many-requests
         :retry-after seconds
         :message (i18n:translate "auth-too-many-attempts"
                                  :default "Too many failed sign-in attempts. Try again later.")))

(defun call-with-attempt-counted (limits function)
  "Call FUNCTION, which checks a password, and return its value. Count the
attempt against every one of LIMITS first, or refuse it when one has none left.
So attempts at the same time can't all pass the check and then try a password.

When FUNCTION returns true, or doesn't return, take the attempt back. A true
value also clears the first limit's count."
  (let* ((store rate-limit:*login-rate-limit-store*)
         (pair (first limits))
         (limits (remove nil limits))
         (done nil))
    (multiple-value-bind (allowed remaining seconds)
        (rate-limit:store-hit-all store limits)
      (declare (ignore remaining))
      (unless allowed
        (refuse-attempt seconds)))
    (unwind-protect
         (let ((value (funcall function)))
           (when value
             (when pair
               (rate-limit:store-reset store (first pair)))
             (dolist (limit (remove pair limits))
               (rate-limit:store-release store (first limit))))
           (setf done t)
           value)
      ;; An error, such as a lost database connection, isn't a failed attempt.
      (unless done
        (dolist (limit limits)
          (rate-limit:store-release store (first limit)))))))

(defun password-matches-p (user plaintext-password)
  "True when USER, who may be NIL, is active and has PLAINTEXT-PASSWORD. A
password is hashed in every case, so that the time it takes doesn't tell
whether there's an account, or whether it is active."
  (let ((matches (if (and user (pw:usable-password-p (user:user-password-hash user)))
                     (user:check-password user plaintext-password)
                     (pw:verify-dummy-password plaintext-password))))
    (and matches (user:user-is-active user))))

(defun authenticate (email plaintext-password
                     &key (rate-limit t) (client-address nil client-address-p))
  "Return the user matching EMAIL + PLAINTEXT-PASSWORD, or NIL.
Does not log the user in — the caller decides whether to call `login-user'.

Failed attempts are counted for the client address and the email address
together, for the email address, and for the client address (see
:auth/login-account-limit, :auth/login-account-total-limit and
:auth/login-ip-limit). Past any of them, this signals SHISO:TOO-MANY-REQUESTS
with Retry-After, without checking the password. A success isn't counted, and
clears the count of the two together. A hash from an older version of Shiso, or
made with other :auth/password- settings, is replaced on success.

This hashes a password, which takes about a quarter of a second. Give a route
that calls it :atomic nil, so that no transaction is open meanwhile.
CLIENT-ADDRESS defaults to the current request's. With RATE-LIMIT NIL, nothing
is counted or checked."
  (flet ((check ()
           (let ((user (user:find-user-by-email email)))
             (when (password-matches-p user plaintext-password)
               ;; An older hash becomes one of today's, while the password is
               ;; known.
               (when (pw:password-needs-rehash-p (user:user-password-hash user))
                 (user:set-password user plaintext-password))
               user))))
    ;; A failure counts alike whether the address has an account or not, so the
    ;; limits don't tell anyone which addresses do.
    (if (and rate-limit (rate-limit:rate-limit-enabled-p))
        (call-with-attempt-counted
         (login-limits email (if client-address-p
                                 client-address
                                 (rate-limit:client-address)))
         #'check)
        (check))))

(defun reset-login-attempts (&key email ip)
  "Forget the failed sign-in attempts counted for EMAIL, for the client
address IP, or both, so that they may try again at once. An IPv6 address
clears the count of its /64 network."
  (let ((store rate-limit:*login-rate-limit-store*))
    (when email
      (rate-limit:store-reset store (account-key email))
      (rate-limit:store-reset-prefix store (pair-prefix email)))
    (when ip
      (rate-limit:store-reset store (ip-key ip))))
  (values))
