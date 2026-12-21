(defpackage #:shiso/t/auth
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:shiso/auth/password)
                    (#:user #:shiso/auth/user)
                    (#:guards #:shiso/auth/guards)
                    (#:cs #:shiso/changesets)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/auth)

;;; ----------------------------------------------------------------------
;;; Password hashing.

(define-test password-hash-roundtrip ()
  (let ((hash (pw:hash-password "correct horse battery staple")))
    (assert-true (stringp hash))
    (assert-true (pw:verify-password "correct horse battery staple" hash)
                 "verify-password should accept the right password")
    (assert-false (pw:verify-password "wrong" hash)
                  "verify-password should reject a wrong password")))

(define-test password-hash-is-not-plaintext ()
  (let ((plaintext "hunter2")
        (hash (pw:hash-password "hunter2")))
    (assert-false (search plaintext hash)
                  "Hashed password should not contain the plaintext")))

(define-test password-hashes-are-salted ()
  (let ((h1 (pw:hash-password "same-password"))
        (h2 (pw:hash-password "same-password")))
    (assert-false (string= h1 h2)
                  "Two hashes of the same password should differ (salt)")))

;;; ----------------------------------------------------------------------
;;; Guards — purely functional via `evaluate-guard'.

(defclass mock-user ()
  ((staffp :initarg :staffp :initform nil :accessor mock-user-staffp)
   (activep :initarg :activep :initform t :accessor mock-user-activep)))

(defmethod user:user-is-staff ((u mock-user)) (mock-user-staffp u))
(defmethod user:user-is-active ((u mock-user)) (mock-user-activep u))

(defun make-mock-user (&key staffp)
  (make-instance 'mock-user :staffp staffp))

(define-test guard-nil-allows-anyone ()
  (assert-eq :allow (guards:evaluate-guard nil nil))
  (assert-eq :allow (guards:evaluate-guard nil (make-mock-user))))

(define-test guard-login-allows-authenticated ()
  (assert-eq :allow
             (guards:evaluate-guard '(:require :login) (make-mock-user))))

(define-test guard-login-redirects-anonymous ()
  (let ((response (guards:evaluate-guard '(:require :login) nil)))
    (assert-eql 302 (first response)
                "Anonymous user should get a 302")
    (assert-true (search "/login"
                         (getf (second response) :location))
                 "Redirect should target /login")))

(define-test guard-staff-allows-staff ()
  (assert-eq :allow
             (guards:evaluate-guard '(:require :staff)
                                    (make-mock-user :staffp t))))

(define-test guard-staff-forbids-non-staff ()
  (let ((response (guards:evaluate-guard '(:require :staff)
                                         (make-mock-user :staffp nil))))
    (assert-eql 403 (first response)
                "Authenticated non-staff user should get 403")))

(define-test guard-staff-redirects-anonymous-to-login ()
  (let ((response (guards:evaluate-guard '(:require :staff) nil)))
    (assert-eql 302 (first response))
    (assert-true (search "/login"
                         (getf (second response) :location)))))

(define-test guard-anonymous-allows-when-no-user ()
  (assert-eq :allow
             (guards:evaluate-guard '(:require :anonymous) nil)))

(define-test guard-anonymous-redirects-logged-in ()
  (let ((response (guards:evaluate-guard '(:require :anonymous)
                                         (make-mock-user))))
    (assert-eql 302 (first response))))

(define-test guard-redirect-encodes-next-from-env ()
  (let* ((env '(:path-info "/admin/article/3" :query-string "page=2"))
         (response (guards:evaluate-guard '(:require :login) nil env))
         (location (getf (second response) :location)))
    (assert-true (search "next=" location)
                 "Redirect should carry a next= query parameter")
    (assert-true (search "%2Fadmin%2Farticle%2F3" location)
                 "next= should contain the URL-encoded request path")
    (assert-true (search "page%3D2" location)
                 "next= should URL-encode the query string")))

(define-test guard-redirect-next-uses-script-name-after-mount ()
  "When a module is mounted at /staff, path-info alone is /; next= must
   still be the full original path /staff (not /)."
  (let* ((env '(:script-name "/staff" :path-info "/" :query-string ""))
         (response (guards:evaluate-guard '(:require :staff) nil env))
         (location (getf (second response) :location)))
    (assert-eql 302 (first response))
    (assert-true (search "next=" location))
    (assert-true (search "next=%2Fstaff" location)
                 "next= should be URL-encoded /staff from script-name + path-info")
    ;; Bare next=/ would be next=%2F with nothing after (or end of string).
    (assert-false (or (search "next=%2F&" location)
                      (and (>= (length location) 8)
                           (string= "next=%2F"
                                    location
                                    :start2 (- (length location) 8))))
                  "next= must not be bare / when script-name holds the mount")))

(define-test guard-redirect-next-joins-script-name-and-nested-path ()
  (let* ((env '(:script-name "/staff" :path-info "/crm/tickets" :query-string "q=1"))
         (response (guards:evaluate-guard '(:require :login) nil env))
         (location (getf (second response) :location)))
    (assert-true (search "%2Fstaff%2Fcrm%2Ftickets" location)
                 "next= should be /staff/crm/tickets")
    (assert-true (search "q%3D1" location))))

(define-test guard-predicate-runs-on-user ()
  (let ((predicate-symbol (gensym "PRED")))
    (setf (fdefinition predicate-symbol)
          (lambda (u) (and u (eq (slot-value u 'staffp) t))))
    (assert-eq :allow
               (guards:evaluate-guard `(:require (:predicate ,predicate-symbol))
                                      (make-mock-user :staffp t)))
    (let ((response (guards:evaluate-guard
                     `(:require (:predicate ,predicate-symbol))
                     (make-mock-user :staffp nil))))
      (assert-eql 403 (first response)))))

;;; ----------------------------------------------------------------------
;;; Changesets — non-DB validation paths.

(defmacro with-stubbed-user-lookup (&body body)
  "Stub `user:find-user-by-email' to always return NIL for the duration
of BODY. Lets us exercise signup-changeset's :clean without a DB."
  `(th:with-stubbed-functions
       ((user:find-user-by-email (lambda (email) (declare (ignore email)) nil)))
     ,@body))

(defun signup (email password &optional (confirmation password))
  "A validated signup changeset."
  (let ((changeset (cs:cast 'shiso/auth:signup-changeset
                            :data `(("email" . ,email)
                                    ("password" . ,password)
                                    ("password-confirm" . ,confirmation)))))
    (cs:validate-changeset changeset)
    changeset))

(define-test signup-rejects-mismatched-passwords ()
  (with-stubbed-user-lookup
    (let ((changeset (signup "alice@example.com" "longenough1" "different1")))
      (assert-false (cs:changeset-validp changeset))
      (assert-equal '("Passwords do not match.")
                    (cs:field-errors changeset "password-confirm")))))

(define-test signup-rejects-short-password ()
  (with-stubbed-user-lookup
    (let ((changeset (signup "alice@example.com" "short")))
      (assert-false (cs:changeset-validp changeset))
      (assert-true (cs:field-errors changeset "password")))))

(define-test signup-rejects-invalid-email ()
  (with-stubbed-user-lookup
    (let ((changeset (signup "not-an-email" "longenough1")))
      (assert-false (cs:changeset-validp changeset))
      (assert-true (cs:field-errors changeset "email")))))

(define-test signup-accepts-good-input ()
  (with-stubbed-user-lookup
    (assert-true (cs:changeset-validp (signup " alice@example.com " "longenough1")))))

(define-test login-does-not-authenticate-incomplete-input ()
  (th:with-stubbed-functions
      ((shiso/auth/session:authenticate
        (lambda (&rest args)
          (declare (ignore args))
          (error "AUTHENTICATE must not run"))))
    (let ((changeset (cs:cast 'shiso/auth:login-changeset
                              :data '(("email" . "alice@example.com")))))
      (assert-false (cs:validate-changeset changeset))
      (assert-true (cs:field-errors changeset "password"))
      (assert-false (cs:non-field-errors changeset)))))

;;; ----------------------------------------------------------------------
;;; The login and signup pages, end to end.

(defun new-session ()
  (make-hash-table :test 'equal))

(defun submit (path session params)
  "GET PATH for its CSRF token, then POST PARAMS to it. Each call counts
against fresh rate limits, so tests run again in one image don't reach them."
  (th:with-isolated-registries (:rate-limits)
    (let ((token (th:csrf-token-in (th:call-module :shiso-auth path session))))
      (th:call-module :shiso-auth path session
                      :method :POST
                      :params (acons "_csrf_token" token params)))))

(defun signup-params (email password &optional (confirmation password))
  `(("email" . ,email)
    ("password" . ,password)
    ("password-confirm" . ,confirmation)))

(define-test auth-pages-render-their-fields ()
  (let ((login (th:response-body (th:call-module :shiso-auth "/login" (new-session))))
        (signup (th:response-body (th:call-module :shiso-auth "/signup" (new-session)))))
    (dolist (part '("type=\"email\"" "type=\"password\"" "name=\"_csrf_token\""
                    "action=\"/login\"" "Sign in"))
      (assert-true (search part login) part))
    (assert-true (search "name=\"password-confirm\"" signup))
    (assert-false (search "field-errors" signup)
                  "A new form shows no errors")))

(cs:define-changeset plain-field-changeset ((name)))

(define-test auth-field-renders-a-string-field-as-text ()
  (let* ((context (cs:field-context (cs:cast 'plain-field-changeset) 'name))
         (html (almighty-html:render-to-string
                (shiso/auth/components:ac-auth-field :field context))))
    (assert-eq :text-input (getf context :widget))
    (assert-true (search "type=\"text\"" html))
    (assert-false (search "text-input" html))))

(define-test signup-page-creates-a-user-and-logs-in ()
  (th:with-memory-db (:tables (shiso/auth/user:user))
    (let* ((session (new-session))
           (response (submit "/signup" session
                             (signup-params "alice@example.com" "secretpass1"))))
      (assert-eql 302 (th:response-status response))
      (let ((alice (user:find-user-by-email "alice@example.com")))
        (assert-true alice)
        (assert-true (user:check-password alice "secretpass1"))
        (assert-eql (mito:object-id alice) (gethash :user-id session))))))

(define-test signup-page-shows-errors-without-echoing-passwords ()
  (th:with-memory-db (:tables (shiso/auth/user:user))
    (user:make-user "taken@example.com" "secretpass1")
    (let* ((response (submit "/signup" (new-session)
                             (signup-params "taken@example.com"
                                            "secretpass1" "otherpass22")))
           (body (th:response-body response)))
      (assert-eql 200 (th:response-status response))
      (assert-true (search "A user with that email already exists." body))
      (assert-true (search "Passwords do not match." body))
      (assert-true (search "value=\"taken@example.com\"" body))
      (assert-false (search "secretpass1" body))
      (assert-false (search "otherpass22" body))
      (assert-eql 1 (mito:count-dao 'shiso/auth/user:user)))))

(define-test login-page-authenticates ()
  (th:with-memory-db (:tables (shiso/auth/user:user))
    (user:make-user "bob@example.com" "secretpass1")
    (let* ((session (new-session))
           (response (submit "/login" session
                             '(("email" . "bob@example.com")
                               ("password" . "wrongpass99"))))
           (body (th:response-body response)))
      (assert-eql 200 (th:response-status response))
      (assert-true (search "Invalid email or password." body))
      (assert-false (search "wrongpass99" body))
      (assert-false (gethash :user-id session)))
    (let* ((session (new-session))
           (response (submit "/login?next=%2Fdashboard" session
                             '(("email" . "bob@example.com")
                               ("password" . "secretpass1")))))
      (assert-eql 302 (th:response-status response))
      (assert-equal "/dashboard" (th:response-header response :location))
      (assert-true (gethash :user-id session)))))

(define-test login-page-needs-a-csrf-token ()
  (let ((response (th:call-module :shiso-auth "/login" (new-session)
                                  :method :POST
                                  :params '(("email" . "a@b.co")))))
    (assert-eql 400 (th:response-status response))))

;;; ----------------------------------------------------------------------
;;; Routing — auth module is registered and admin module carries the
;;; staff guard.

(define-test auth-module-is-registered ()
  (let ((module (shiso:get-module :shiso-auth)))
    (assert-true (typep module 'shiso:module)
                 "shiso-auth should be registered as a module")))

(define-test admin-module-has-staff-guard ()
  (let* ((module (shiso:get-module :shiso-admin))
         (guard (shiso/modules:module-guard module)))
    (assert-true guard "shiso-admin should carry a guard spec")
    (assert-equal :staff (getf guard :require)
                  "admin guard should require :staff")))

;;; ----------------------------------------------------------------------
;;; Session values — on a request env, as the session middleware leaves it.

(defun session-env (&optional (session (make-hash-table :test 'equal)))
  "A request env with SESSION, or with no session when SESSION is NIL."
  (list :request-method :get
        :path-info "/"
        :headers (make-hash-table :test 'equal)
        :lack.session session
        :lack.session.options (list :id "session-id")))

(defmacro with-request-env ((env) &body body)
  `(let ((shiso/requests:*request* (lack/request:make-request ,env)))
     ,@body))

(define-test session-value-reads-and-stores ()
  (let ((env (session-env)))
    (with-request-env (env)
      (assert-equal '(nil nil) (multiple-value-list (shiso:session-value :color)))
      (assert-equal '("none" nil)
                    (multiple-value-list (shiso:session-value :color "none")))
      (assert-equal "blue" (setf (shiso:session-value :color) "blue"))
      (assert-equal '("blue" t) (multiple-value-list (shiso:session-value :color "none")))
      ;; A stored NIL is present.
      (setf (shiso:session-value :cart) nil)
      (assert-equal '(nil t) (multiple-value-list (shiso:session-value :cart :empty)))
      (assert-equal "blue" (gethash :color (getf env :lack.session))))))

(define-test delete-session-clears-and-expires ()
  (let ((env (session-env)))
    (with-request-env (env)
      (setf (shiso:session-value :color) "blue")
      (shiso:delete-session)
      (assert-false (nth-value 1 (shiso:session-value :color)))
      (assert-eql 0 (hash-table-count (getf env :lack.session)))
      (assert-true (getf (getf env :lack.session.options) :expire)))))

(define-test logout-user-deletes-the-session ()
  (let ((env (session-env)))
    (with-request-env (env)
      (setf (shiso:session-value :user-id) 7)
      (shiso:logout-user)
      (assert-eql 0 (hash-table-count (getf env :lack.session)))
      (assert-true (getf (getf env :lack.session.options) :expire)))))

(define-test session-values-without-a-session ()
  (with-request-env ((session-env nil))
    (assert-equal '(:none nil) (multiple-value-list (shiso:session-value :color :none)))
    (assert-error 'error (setf (shiso:session-value :color) "blue"))
    ;; Does nothing, and signals nothing.
    (shiso:delete-session)))

;;; ----------------------------------------------------------------------
;;; WITH-GUARD and GUARD-CONTROLLER.

(defclass guard-user (mock-user) ())

(defmacro with-current-user ((user) &body body)
  "Run BODY in a request by USER, or an anonymous one when USER is NIL."
  `(let ((current ,user))
     (th:with-stubbed-functions
         ((shiso/auth/session:current-user-from-env
           (lambda (env) (declare (ignore env)) current)))
       (with-request-env ((session-env))
         ,@body))))

(defun staff-name-p (user)
  (and user (mock-user-staffp user)))

(defun outcome (result)
  "What a guarded call did: its value, or the status that rejected it."
  (if (consp result) (first result) result))

(defun guarded-outcomes (user)
  "What each kind of guard does with USER."
  (with-current-user (user)
    (list (outcome (shiso:with-guard (:require :login) :ran))
          (outcome (shiso:with-guard (:require :staff) :ran))
          (outcome (shiso:with-guard (:require :anonymous) :ran))
          (outcome (shiso:with-guard (:require (:predicate staff-name-p)) :ran)))))

(defun controller-outcomes (user)
  (with-current-user (user)
    (loop for spec in '((:require :login)
                        (:require :staff)
                        (:require :anonymous)
                        (:require (:predicate staff-name-p)))
          collect (outcome (funcall (shiso:guard-controller spec #'identity) :ran)))))

(define-test with-guard-and-guard-controller-enforce-each-spec ()
  (loop for (user expected) in (list (list nil '(302 302 :ran 403))
                                     (list (make-mock-user) '(:ran 403 302 403))
                                     (list (make-mock-user :staffp t) '(:ran :ran 302 :ran)))
        do (assert-equal expected (guarded-outcomes user))
           (assert-equal expected (controller-outcomes user))))

(define-test guard-shorthands-use-their-specs ()
  (with-current-user ((make-mock-user))
    (assert-eq :ran (shiso:login-required :ran))
    (assert-eql 403 (outcome (shiso:staff-required :ran)))
    (assert-eq :ran (funcall (shiso:require-login (lambda () :ran))))
    (assert-eql 403 (outcome (funcall (shiso:require-staff (lambda () :ran)))))))
