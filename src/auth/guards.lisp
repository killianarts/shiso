(defpackage #:shiso/auth/guards
  (:use #:cl)
  (:local-nicknames (#:errors #:shiso/errors)
                    (#:user #:shiso/auth/user)
                    (#:session #:shiso/auth/session)
                    (#:req #:lack/request)
                    (#:res #:lack/response))
  (:export
   ;; Spec evaluation
   #:check-guard
   #:check-guard-from-env
   #:evaluate-guard
   ;; Per-controller / functional guards
   #:with-guard
   #:guard-controller
   #:require-login
   #:require-staff
   #:login-required
   #:staff-required
   ;; Tunables
   #:*login-url*
   #:*logout-url*
   #:*post-login-redirect*))

(in-package #:shiso/auth/guards)

(defparameter *login-url* "/login"
  "URL the guard redirects anonymous visitors to.")

(defparameter *logout-url* "/logout"
  "URL that the admin's sign-out button posts to.")

(defparameter *post-login-redirect* "/"
  "URL the guard redirects already-logged-in visitors away from when they
hit an :anonymous-only page.")

;;; ----------------------------------------------------------------------
;;; Response builders.

(defun finalize (status headers body)
  (res:finalize-response (res:make-response status headers (list body))))

(defun url-encode (s)
  (quri:url-encode (or s "") :encoding :utf-8))

(defun redirect-to-login (env)
  "302 to *login-url* with next= set to the original (pre-mount) path.

   Module mounts put the prefix in :script-name and the remainder in
   :path-info. Using path-info alone would make next=/ inside a /staff
   mount. full-path-from-env rebuilds /staff (or /staff/crm?…)."
  (let* ((path (when env (shiso/routing:full-path-from-env env)))
         (qs (and env (getf env :query-string)))
         (full (cond ((null path) nil)
                     ((and qs (plusp (length qs)))
                      (concatenate 'string path "?" qs))
                     (t path)))
         (location (if full
                       (format nil "~A?next=~A" *login-url* (url-encode full))
                       *login-url*)))
    (finalize 302 (list :location location) "")))

(defun forbidden-response (&optional env)
  "The 403 page from the error-page registry (SHISO:DEFINE-ERROR-PAGE 403).
Returned, not signalled: a guard's result is a response."
  (errors:render-error-response (make-condition 'errors:forbidden) env))

(defun redirect-post-login ()
  (finalize 302 (list :location *post-login-redirect*) ""))

;;; ----------------------------------------------------------------------
;;; Spec evaluation.
;;;
;;; A guard SPEC is one of:
;;;   NIL                          — no guard (always allows)
;;;   (:require :login)            — must be authenticated
;;;   (:require :staff)            — authenticated + is-staff
;;;   (:require :anonymous)        — must NOT be authenticated
;;;   (:require (:predicate FN))   — FN is a function symbol; called
;;;                                  on the user (or NIL). Must return
;;;                                  truthy for the request to proceed.

(defun evaluate-guard (spec user &optional env)
  "Decide what a guard SPEC permits given USER (or NIL). Returns either
:ALLOW or a finalized Clack response. ENV is used only for building the
login redirect's `next' parameter; pass NIL if you don't have one."
  (let ((require (and spec (getf spec :require))))
    (cond
      ((null require)
       :allow)
      ((eq require :login)
       (if user :allow (redirect-to-login env)))
      ((eq require :staff)
       (cond ((null user) (redirect-to-login env))
             ((user:user-is-staff user) :allow)
             (t (forbidden-response env))))
      ((eq require :anonymous)
       (if user (redirect-post-login) :allow))
      ((and (listp require) (eq (first require) :predicate))
       (if (funcall (second require) user) :allow (forbidden-response env)))
      (t
       (error "Unknown guard spec :require ~S" require)))))

(defun check-guard-from-env (spec env)
  "Evaluate SPEC against the user implied by ENV."
  (evaluate-guard spec (session:current-user-from-env env) env))

(defun check-guard (spec)
  "Like `check-guard-from-env' but reads ENV from `shiso/requests:*request*'.
Use inside controllers."
  (check-guard-from-env spec (req:request-env shiso/requests:*request*)))

;; DEFINE-MODULE's guards: each guarded route asks CHECK-GUARD.
(setf shiso/routing:*route-guard-checker* 'check-guard)

;;; ----------------------------------------------------------------------
;;; Per-controller decorators.

(defmacro with-guard (spec &body body)
  "Evaluate BODY only if the guard SPEC, which isn't evaluated, allows the
current request. Otherwise return the guard's response. Use as the
controller's tail expression.

  (shiso:with-guard (:require :login)
    (render-profile))"
  (let ((result (gensym "GUARD")))
    `(let ((,result (check-guard ',spec)))
       (if (eq ,result :allow) (progn ,@body) ,result))))

(defun guard-controller (spec controller)
  "Wrap CONTROLLER so it runs only when the guard SPEC allows the current
request. Otherwise the wrapper returns the guard's response."
  (lambda (&rest args)
    (let ((result (check-guard spec)))
      (if (eq result :allow) (apply controller args) result))))

(macrolet ((define-guard-shorthand (spec &key function function-documentation
                                              macro macro-documentation)
             `(progn
                (defun ,function (controller)
                  ,function-documentation
                  (guard-controller ',spec controller))
                (defmacro ,macro (&body body)
                  ,macro-documentation
                  (list* 'with-guard ',spec body)))))
  (define-guard-shorthand (:require :login)
    :function require-login
    :function-documentation
    "Wrap CONTROLLER so it short-circuits with a login redirect when the
request is anonymous."
    :macro login-required
    :macro-documentation
    "Evaluate BODY only if the request is authenticated. Otherwise the form
returns a login redirect. Use as the controller's tail expression.")
  (define-guard-shorthand (:require :staff)
    :function require-staff
    :function-documentation "Like `require-login' but also requires is-staff."
    :macro staff-required
    :macro-documentation
    "Evaluate BODY only if the request is an authenticated staff user.
Use as the controller's tail expression."))
