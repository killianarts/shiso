(defpackage #:shiso/server
  (:use #:cl)
  (:local-nicknames (#:session #:shiso/auth/session)
                    (#:utils #:shiso/utils)
                    (#:errors #:shiso/errors)
                    (#:internal #:shiso/internal)
                    (#:timing #:shiso/timing)
                    (#:routing #:shiso/routing)
                    (#:i18n #:shiso/i18n)
                    (#:settei #:almighty-settei)
                    (#:database #:shiso/database)
                    (#:mail #:shiso/mail)
                    (#:cache #:shiso/cache)
                    (#:cdn #:shiso/cdn)
                    (#:uploads #:shiso/uploads)
                    (#:mail-queue #:shiso/mail-queue)
                    (#:live-reload #:shiso/live-reload)
                    (#:sse #:shiso/sse))
  (:export
   #:*server-connection*
   #:start
   #:stop
   #:wrap-app
   #:wrap-csrf
   #:*csrf-header*
   #:*atomic-requests*))

(in-package #:shiso/server)

(defparameter *server-connection* nil)

(defvar *atomic-requests* t
  "When true, POST, PUT, PATCH and DELETE requests run in one database
transaction: committed when the request returns a response, rolled back when
an error leaves it (including SHISO:ABORT-WITH). Like Django's
ATOMIC_REQUESTS, for unsafe methods only.")

(defun wrap-atomic-requests (app)
  "Run unsafe-method requests in a transaction (*ATOMIC-REQUESTS*).
DBI:WITH-TRANSACTION commits only when its body returns normally; any
non-local exit rolls back. A transaction opened inside a controller becomes
a savepoint. Innermost, inside CSRF, so rejected requests open none.

Email the request sends goes once the transaction commits, and not at all if
it rolls back. So do the CDN purges it asks for. Files the request stores are
deleted if it rolls back, and files it deletes go once it commits."
  (lambda (env)
    (if (and *atomic-requests*
             mito:*connection*
             (member (getf env :request-method) '(:post :put :patch :delete)))
        (mail:call-with-mail-after-commit
         (lambda ()
           (cdn:call-with-purge-after-commit
            (lambda ()
              (uploads:call-with-upload-transaction
               (lambda ()
                 (dbi:with-transaction mito:*connection*
                   (funcall app env))))))))
        (funcall app env))))

(defun render-error-page-in-request (env thunk)
  "Error pages render after the request has unwound, outside WRAP-LOCALE and
the module's binding of SHISO:*REQUEST*: bind both again, so that a page can
use TRANSLATE, SHISO:URL, CURRENT-PATH and the like."
  (let ((i18n:*locale* (or (ignore-errors (i18n:best-locale env))
                           i18n:*default-locale*))
        (shiso/requests:*request* (or shiso/requests:*request*
                                      (and env (ignore-errors
                                                (lack/request:make-request env))))))
    (funcall thunk)))

(setf errors:*render-around* 'render-error-page-in-request)

;;; Streams of events see the request that opened them

(setf sse:*env-function*
      (lambda ()
        (and shiso/requests:*request*
             (lack/request:request-env shiso/requests:*request*))))

(sse:capture-special 'shiso/requests:*request*)
(sse:capture-special 'i18n:*locale*)

(defun csrf-failed (env)
  "The CSRF middleware's answer to a bad token: SHISO:BAD-REQUEST, so that
the error-page registry renders it."
  (declare (ignore env))
  (errors:abort-with 400 :message "CSRF token missing or invalid."))

;;; CSRF protection

(defparameter *csrf-header* "x-csrf-token"
  "The request header that may carry the CSRF token, lowercase. Datastar and
HTMX requests send the token here, read from AC-CSRF-META.")

(defun csrf-unsafe-method-p (method)
  (member method '(:post :put :patch :delete)))

(defun csrf-body-token (env)
  "The _csrf_token body parameter of ENV's request, or NIL. Lack parses
urlencoded, multipart and JSON bodies alike. A body that doesn't parse has
no token, so the request fails the check with a 400, not a 500."
  (let ((value (handler-case
                   (cdr (assoc utils:*csrf-key*
                               (lack/request:request-body-parameters
                                (lack/request:make-request env))
                               :test #'equal))
                 (error () nil))))
    ;; A multipart field is a list of its value and its headers.
    (if (consp value) (first value) value)))

(defun csrf-token-matches-p (expected given)
  "True when GIVEN is the string EXPECTED. The time it takes doesn't depend on
where the two differ."
  (and (stringp expected) (stringp given)
       (plusp (length expected))
       (ironclad:constant-time-equal
        (trivial-utf-8:string-to-utf-8-bytes expected)
        (trivial-utf-8:string-to-utf-8-bytes given))))

(defun wrap-csrf (app &key (block-app 'csrf-failed))
  "Middleware: reject a POST, PUT, PATCH or DELETE whose CSRF token doesn't
match the session's. The token may come in the X-CSRF-Token header or in the
_csrf_token body parameter; the header wins. It sits inside the session
middleware, which puts the session in ENV. A rejected request goes to
BLOCK-APP, which signals SHISO:BAD-REQUEST unless you pass another.

The token is the session's _csrf_token value, as with Lack's CSRF middleware,
which this replaces. It binds Lack's variables too, so that
LACK/MIDDLEWARE/CSRF:CSRF-TOKEN still works in your code."
  (lambda (env)
    (let ((lack/middleware/csrf::*csrf-session-key* utils:*csrf-key*)
          (lack/middleware/csrf::*csrf-middleware-token* utils:*csrf-key*))
      (if (not (csrf-unsafe-method-p (getf env :request-method)))
          (funcall app env)
          (let* ((session (getf env :lack.session))
                 (expected (and (hash-table-p session)
                                (gethash utils:*csrf-key* session)))
                 (given (or (internal:env-header env *csrf-header*)
                            (and expected (csrf-body-token env)))))
            (if (csrf-token-matches-p expected given)
                (funcall app env)
                (funcall block-app env)))))))

;;; The session cookie

(defstruct (session-cookie-state
            (:include lack/middleware/session/state/cookie:cookie-state)
            (:constructor make-session-cookie-state))
  "Lack's cookie state, but a streaming response keeps its shape.")

(defmethod lack/middleware/session/state:finalize-state
    ((state session-cookie-state) sid (res list) options)
  "Lack's cookie state turns a streaming response's (status headers) into
(status headers nil), a finished response with no body, when it adds the
cookie. Keep the two-element shape, so that the server still hands back a
writer."
  (declare (ignore sid options))
  (let ((result (call-next-method)))
    (if (and (= (length res) 2) (consp result) (= (length result) 3)
             (null (third result)))
        (list (first result) (second result))
        result)))

(defun sessionless-path-p (path prefixes)
  "True when PATH is under /static/, /__shiso/ (Shiso's own: the live-reload
stream) or one of PREFIXES, the mounts DEFINE-APPLICATION gave :sessions
nil."
  (flet ((under (prefix)
           (let ((n (length prefix)))
             (and (>= (length path) n)
                  (string= path prefix :end1 n)
                  (or (= (length path) n)
                      (char= (char path n) #\/)
                      (char= (char prefix (1- n)) #\/))))))
    (and path
         (or (under "/static/")
             (under "/__shiso/")
             (some #'under prefixes)))))

(defun wrap-sessions (app sessionless-prefixes)
  "APP with locale, CSRF protection and the request transaction, inside the
session middleware, except under SESSIONLESS-PREFIXES and /static/. There a
request has no session, so no session row is read or written, and no CSRF
check: without a session, a forged request carries no login."
  (let ((with-session
          (funcall lack/middleware/session:*lack-middleware-session*
                   (i18n:wrap-locale
                    (wrap-csrf (wrap-atomic-requests app)))
                   :store (session:make-store)
                   :state (make-session-cookie-state
                           :httponly t
                           :secure (and (settei:setting :session/cookie-secure) t))
                   :keep-empty nil))
        (without-session (i18n:wrap-locale (wrap-atomic-requests app))))
    (lambda (env)
      (if (sessionless-path-p (getf env :path-info) sessionless-prefixes)
          (funcall without-session env)
          (funcall with-session env)))))

(defun wrap-app (inner-app &key (sessionless-prefixes
                                 (routing:application-sessionless-prefixes inner-app)))
  "Wrap INNER-APP with the standard shiso middleware stack, outermost first:
request timing (Server-Timing and the access log), HTTP errors (so it also
catches errors raised inside session/CSRF handling), uploads (the size limit,
and multipart bodies read in pieces, before CSRF needs them), cache headers
(outside the session, so it sees a cookie the session adds), session (DB-backed via
Mito's connection), locale, CSRF protection, then the request transaction.
The session middleware must precede CSRF so that the CSRF middleware can
find the session in env.

A new session is saved, and its cookie sent, only once something is stored
in it, such as a login or a CSRF token for a form. A page that stores
nothing sends no cookie, so a shared cache such as a CDN can keep it.
Requests under /static/ and SESSIONLESS-PREFIXES get no session at all.

Outside all of these, in debug mode, is the live-reload stream at
/__shiso/live-reload. It holds its request open for as long as a tab does, so
it skips timing, the access log, the session and the transaction."
  (live-reload:wrap-live-reload
   (timing:wrap-request-timing
    (errors:wrap-http-errors
     (uploads:wrap-uploads
      (cache:wrap-cache-headers
       (wrap-sessions inner-app sessionless-prefixes)))))))

(defun ensure-woo-status-lines ()
  "Woo writes status lines from a table that lacks some statuses (286, 428,
429, 431): a response with one fails as Woo writes it, and the client gets an
empty 500. Add a line for each status shiso has a reason phrase for. 286 is
HTMX's \"stop polling\"."
  (let ((table (let ((symbol (and (find-package "WOO.RESPONSE")
                                  (find-symbol "*STATUS-LINE*" "WOO.RESPONSE"))))
                 (and symbol (boundp symbol) (symbol-value symbol)))))
    (when (hash-table-p table)
      (loop for status in (cons 286 (loop for status from 400 to 599 collect status))
            for phrase = (errors:reason-phrase status)
            unless (or (gethash status table)
                       (member phrase '("Client Error" "Server Error") :test #'string=))
              do (setf (gethash status table)
                       (trivial-utf-8:string-to-utf-8-bytes
                        (format nil "HTTP/1.1 ~D ~A~C~C" status phrase #\Return #\Linefeed)))))))

(defmacro start (app &rest args &key host port debugp)
  "Start APP: load the settings unless they are, connect to the database and
make its tables, and serve on :server/host and :server/port. HOST, PORT and
DEBUGP, when given, set :server/host, :server/port and :server/debugp for
this run. DEBUGP :REPL is debug mode with :server/repl-debugger: unexpected
errors open the Lisp debugger in SLY or SLIME, with a RETRY-REQUEST restart."
  (declare (ignore host port debugp))
  (let ((app-sym (shiso/routing:to-symbol-form app)))
    `(%start ,app-sym ,@args)))

(defun %start (app-symbol &key (host nil host-p) (port nil port-p) (debugp nil debugp-p))
  (when *server-connection*
    (restart-case (error "Server is already running.")
      (restart-server ()
        :report "Restart the server"
        (stop))))
  (unless (settei:settings-loaded-p)
    (settei:load-settings))
  (when host-p (setf (settei:setting :server/host) host))
  (when port-p (setf (settei:setting :server/port) port))
  (when debugp-p
    ;; :REPL is debug mode with the Lisp debugger for unexpected errors.
    (setf (settei:setting :server/debugp) (and debugp t))
    (setf (settei:setting :server/repl-debugger) (eq debugp :repl)))
  (when (and (settei:setting :server/debugp)
             (settei:setting :server/repl-debugger)
             (not (errors:editor-connected-p)))
    (warn "shiso: :server/repl-debugger is on, but neither SLY nor SLIME is ~
connected; unexpected errors show the debug page until one is."))
  (when (settei:setting :server/debugp)
    (live-reload:install-editor-hooks))
  (database:setup-database)
  ;; Email waits in the queue if its thread can't start: the site serves.
  (handler-case (mail-queue:start-mail-queue)
    (error (condition)
      (internal:write-log (format nil "~&[~a] EMAIL The queue's thread didn't start: ~a~%"
                                  (internal:format-utc-timestamp) condition))))
  (i18n:ensure-localisations)
  (ensure-woo-status-lines)
  (let ((wrapped (wrap-app (symbol-value app-symbol))))
    (setf *server-connection*
          (clack:clackup (lambda (env) (funcall wrapped env))
                         :server (settei:setting :server/backend)
                         :address (settei:setting :server/host)
                         :port (settei:setting :server/port)
                         :debug (settei:setting :server/debugp)
                         ;; Lack's own backtrace printer would log each error
                         ;; a second time, with the whole env (cookies):
                         ;; WRAP-HTTP-ERRORS logs it.
                         :use-default-middlewares nil))))

(defun stop ()
  ;; First: a server can't stop while a thread still serves a stream of
  ;; events, live reload's included.
  (sse:close-all-streams)
  (prog1
      (clack:stop *server-connection*)
    (setf *server-connection* nil)
    (mail-queue:stop-mail-queue)
    ;; Last: the purges that the stopped requests asked for go out first.
    (cdn:stop-purge-worker)))
