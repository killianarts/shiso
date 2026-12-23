(defpackage #:shiso/t/auth
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:shiso/auth/password)
                    ;; The work that sign-in does: tests count its calls.
                    (#:hashing #:almighty-passwords/hashing)
                    (#:passwords #:almighty-passwords)
                    (#:settei #:almighty-settei)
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

;; What Shiso 1.0 stored for "correct horse", and what the argon2 program, the
;; reference implementation, prints for "password" and the salt "somesalt".
(defparameter *shiso-1-hash*
  (concatenate 'string "PBKDF2$SHA256:20000$000102030405060708090a0b0c0d0e0f$"
               (ironclad:byte-array-to-hex-string
                (ironclad:pbkdf2-hash-password
                 (ironclad:ascii-string-to-byte-array "correct horse")
                 :salt (ironclad:hex-string-to-byte-array "000102030405060708090a0b0c0d0e0f")
                 :digest :sha256 :iterations 20000))))

(defparameter *reference-hash*
  "$argon2id$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4")

(define-test password-hashes-of-other-programs-verify ()
  (assert-true (pw:verify-password "password" *reference-hash*))
  (assert-false (pw:verify-password "Password" *reference-hash*))
  (assert-true (pw:verify-password "correct horse" *shiso-1-hash*))
  ;; Older versions of Ironclad write the digest's name in lowercase.
  (assert-true (pw:verify-password "correct horse"
                                   (concatenate 'string "PBKDF2$sha256"
                                                (subseq *shiso-1-hash* 13))))
  (assert-false (pw:verify-password "correct horsf" *shiso-1-hash*)))

(define-test password-hashing-uses-the-settings ()
  (let ((pw::*parameters* nil))
    (assert-true (eql 0 (search "$argon2id$v=19$m=19456,t=2,p=1$" (pw:hash-password "a"))))
    (shiso:with-settings (:auth/password-memory 8000 :auth/password-iterations 1)
      (let ((hash (pw:hash-password "a")))
        (assert-true (eql 0 (search "$argon2id$v=19$m=8000,t=1,p=1$" hash)))
        (assert-true (pw:verify-password "a" hash))
        (assert-false (pw:password-needs-rehash-p hash))
        (shiso:with-settings (:auth/password-iterations 3)
          (assert-true (pw:password-needs-rehash-p hash)))))))

(define-test password-settings-stay-within-the-library-limits ()
  ;; Every value that a setting accepts is one that almighty-passwords hashes
  ;; with and verifies.
  (let ((memory (settei:find-setting :auth/password-memory))
        (iterations (settei:find-setting :auth/password-iterations)))
    (assert-equal passwords:*max-memory* (settei:setting-maximum memory))
    (assert-equal passwords:*max-iterations* (settei:setting-maximum iterations))
    (assert-true (<= 8 (settei:setting-minimum memory)))))

(define-test damaged-password-hashes-match-nothing ()
  (dolist (hash (list nil "" "!" "$" "garbage" 42 (pw:make-unusable-password)
                      "PBKDF2$NOSUCHDIGEST7:1$00$00" "PBKDF2$SHA256:x$00$00"
                      "PBKDF2$SHA256:0$00$00" "PBKDF2$SHA256:1$0$0" "PBKDF2$SHA256:1$00$"
                      "$argon2id$v=19$m=0,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5"
                      "$argon2id$v=19$m=9999999,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5"
                      "$argon2id$v=19$m=256,t=2,p=4$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5"
                      (format nil "~A~%" *reference-hash*)))
    (assert-eq nil (pw:verify-password "password" hash) hash)
    (assert-eq nil (pw:usable-password-p hash) hash)
    (assert-true (pw:password-needs-rehash-p hash) hash))
  (assert-eq nil (find-symbol "PBKDF2-NOSUCHDIGEST7" :keyword)))

(define-test passwords-have-a-greatest-length ()
  (let ((longest (make-string 1024 :initial-element #\語)))
    (assert-true (pw:verify-password longest (pw:hash-password longest)))
    (assert-error 'error (pw:hash-password (concatenate 'string longest "a")))
    (assert-eq nil (pw:verify-password (concatenate 'string longest "a") *reference-hash*))))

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

(define-test account-pages-are-never-stored ()
  (let ((app (shiso/cache:wrap-cache-headers
              (lambda (env) (lack/component:call (shiso:get-module :shiso-auth) env)))))
    (dolist (path '("/login" "/signup"))
      (assert-equal "no-store"
                    (th:response-header
                     (funcall app (th:make-test-env path :session (new-session)))
                     :cache-control)
                    path))))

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

(defmacro with-users (&body body)
  `(th:with-memory-db (:tables (user:user))
     (th:with-isolated-registries (:rate-limits)
       ,@body)))

(defun stored-hash (email)
  (user:user-password-hash (user:find-user-by-email email)))

(define-test an-email-address-has-one-account-in-any-case ()
  (with-users
    (let ((bob (user:make-user (format nil " Bob@Example.COM~%") "secretpass1")))
      (assert-equal "bob@example.com" (user:user-email bob))
      (dolist (email '("bob@example.com" "BOB@example.com" " bob@example.com "))
        (assert-true (user:find-user-by-email email) email)
        (assert-true (shiso:authenticate email "secretpass1") email))
      (assert-equal '("A user with that email already exists.")
                    (cs:field-errors (signup "BOB@EXAMPLE.com" "longenough1") "email")))))

(define-test an-account-of-shiso-1-with-capitals-still-signs-in ()
  (with-users
    (flet ((old-user (email password)
             (let ((user (user:make-user "x@example.com" password)))
               (setf (user:user-email user) email)
               (mito:save-dao user))))
      (old-user "Bob@example.com" "first-password")
      (old-user "BOB@example.com" "second-password")
      ;; The exact address first, then the oldest.
      (assert-equal "BOB@example.com"
                    (user:user-email (shiso:authenticate "BOB@example.com" "second-password")))
      (assert-equal "Bob@example.com"
                    (user:user-email (shiso:authenticate "bob@example.com" "first-password"))))))

(define-test signing-in-replaces-an-old-password-hash ()
  (with-users
    (let ((bob (user:make-user "bob@example.com" "x")))
      (setf (user:user-password-hash bob) *shiso-1-hash*)
      (mito:save-dao bob))
    (assert-false (shiso:authenticate "bob@example.com" "wrong"))
    (assert-equal *shiso-1-hash* (stored-hash "bob@example.com"))
    (assert-true (shiso:authenticate "bob@example.com" "correct horse"))
    (let ((hash (stored-hash "bob@example.com")))
      (assert-true (eql 0 (search "$argon2id$" hash)))
      (assert-true (shiso:authenticate "bob@example.com" "correct horse"))
      ;; A hash that is up to date stays.
      (assert-equal hash (stored-hash "bob@example.com")))))

(define-test every-sign-in-attempt-hashes-a-password ()
  (with-users
    (user:make-user "active@example.com" "secretpass1")
    (user:make-user "inactive@example.com" "secretpass1" :is-active nil)
    (let ((outside (user:make-user "outside@example.com" "secretpass1")))
      (setf (user:user-password-hash outside) (pw:make-unusable-password))
      (mito:save-dao outside))
    (pw:verify-dummy-password "a")
    (let ((hashes 0)
          (argon2id #'hashing::argon2id))
      (th:with-stubbed-functions
          ((hashing::argon2id (lambda (&rest arguments)
                           (incf hashes)
                           (apply argon2id arguments))))
        (dolist (email '("active@example.com" "inactive@example.com" "outside@example.com"
                         "nobody@example.com" "" nil))
          (setf hashes 0)
          (assert-false (shiso:authenticate email "wrongpass"))
          (assert-eql 1 hashes email)))
      (assert-false (shiso:authenticate "inactive@example.com" "secretpass1")))))

(define-test two-sign-ups-at-once-make-one-account ()
  (with-users
    (user:make-user "alice@example.com" "secretpass1")
    (let ((find #'user:find-user-by-email)
          (calls 0))
      ;; The other sign-up finishes after this one has looked for the address.
      (th:with-stubbed-functions
          ((user:find-user-by-email (lambda (email)
                                      (and (> (incf calls) 1) (funcall find email)))))
        (let* ((session (new-session))
               (response (submit "/signup" session
                                 (signup-params "alice@example.com" "secretpass2"))))
          (assert-eql 200 (th:response-status response))
          (assert-true (search "A user with that email already exists."
                               (th:response-body response)))
          (assert-false (gethash :user-id session)))))
    (assert-eql 1 (mito:count-dao 'user:user))))

(define-test sign-in-and-sign-up-hash-outside-a-transaction ()
  (th:with-memory-db (:tables (user:user) :session-table t)
    (th:with-isolated-registries (:rate-limits)
      (user:make-user "bob@example.com" "secretpass1")
      (pw:verify-dummy-password "a")
      (let* ((seen '())
             (argon2id #'hashing::argon2id)
             (name (eval '(shiso:define-application atomic-auth-app ()
                           (:modules ("/account" shiso-auth)))))
             ;; Every middleware, as SHISO:START has it.
             (app (shiso/server::wrap-app (symbol-value name)))
             (*error-output* (make-broadcast-stream)))
        (flet ((submit-form (path params)
                 (let* ((page (funcall app (th:make-test-env path)))
                        (cookie (th:response-header page :set-cookie))
                        (cookie (subseq cookie 0 (position #\; cookie))))
                   (setf seen '())
                   (th:response-status
                    (funcall app (th:make-test-env
                                  path :method :POST :headers (list "cookie" cookie)
                                  :body (th:form-body
                                         (acons "_csrf_token"
                                                (th:csrf-token-in page) params))))))))
          (th:with-stubbed-functions
              ((hashing::argon2id (lambda (&rest arguments)
                               (push (and (dbi:in-transaction mito:*connection*) t) seen)
                               (apply argon2id arguments))))
            (assert-eql 302 (submit-form "/account/login"
                                         '(("email" . "bob@example.com")
                                           ("password" . "secretpass1"))))
            (assert-equal '(nil) seen)
            (assert-eql 302 (submit-form "/account/signup"
                                         (signup-params "eve@example.com" "secretpass2")))
            (assert-equal '(nil) seen)
            (assert-true (shiso:authenticate "eve@example.com" "secretpass2"))))))))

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
