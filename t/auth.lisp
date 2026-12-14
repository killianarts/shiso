(defpackage #:shiso/t/auth
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:shiso/auth/password)
                    (#:user #:shiso/auth/user)
                    (#:guards #:shiso/auth/guards)
                    (#:auth-forms #:shiso/auth/forms)
                    (#:form #:shiso/forms/form)))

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
;;; Forms — non-DB validation paths.

(defmacro with-stubbed-user-lookup (&body body)
  "Stub `user:find-user-by-email' to always return NIL for the duration
of BODY. Lets us exercise signup-form's `clean' method without a DB."
  (let ((saved (gensym "SAVED")))
    `(let ((,saved (fdefinition 'user:find-user-by-email)))
       (unwind-protect
            (progn
              (setf (fdefinition 'user:find-user-by-email)
                    (lambda (email) (declare (ignore email)) nil))
              ,@body)
         (setf (fdefinition 'user:find-user-by-email) ,saved)))))

(define-test signup-form-rejects-mismatched-passwords ()
  (with-stubbed-user-lookup
    (let ((form (auth-forms:make-signup-form
                 :data '(("email" . "alice@example.com")
                         ("password" . "longenough1")
                         ("password-confirm" . "different1")))))
      (assert-false (form:validate-form form)
                    "Mismatched passwords should fail validation")
      (assert-true (gethash :__all__ (form:form-errors form))
                   "Mismatched passwords should produce a non-field error"))))

(defun form-field-error (form field-name-string)
  "Look up errors for a field by its name string. Forms store errors
keyed by the field's :name symbol, which lives in the form-defining
package (here: shiso/auth/forms); test code is in a different package,
so we resolve the symbol explicitly."
  (let ((sym (find-symbol (string-upcase field-name-string)
                          :shiso/auth/forms)))
    (and sym (gethash sym (form:form-errors form)))))

(define-test signup-form-rejects-short-password ()
  (with-stubbed-user-lookup
    (let ((form (auth-forms:make-signup-form
                 :data '(("email" . "alice@example.com")
                         ("password" . "short")
                         ("password-confirm" . "short")))))
      (assert-false (form:validate-form form)
                    "Short password should fail validation")
      (assert-true (form-field-error form "password")
                   "Short password should produce a 'password' error"))))

(define-test signup-form-rejects-invalid-email ()
  (with-stubbed-user-lookup
    (let ((form (auth-forms:make-signup-form
                 :data '(("email" . "not-an-email")
                         ("password" . "longenough1")
                         ("password-confirm" . "longenough1")))))
      (assert-false (form:validate-form form))
      (assert-true (form-field-error form "email")))))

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
