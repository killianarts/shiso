(defpackage #:shiso/auth/controllers
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:utils #:shiso/utils)
                    (#:req #:lack/request)
                    (#:cs #:shiso/changesets)
                    (#:auth-changesets #:shiso/auth/changesets)
                    (#:session #:shiso/auth/session)
                    (#:user #:shiso/auth/user)
                    (#:pw #:shiso/auth/password)
                    (#:guards #:shiso/auth/guards)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/auth/components
                #:ac-auth-page
                #:ac-auth-form)
  (:export
   #:login-view
   #:logout-view
   #:signup-view))

(in-package #:shiso/auth/controllers)

;;; ----------------------------------------------------------------------
;;; Helpers.

(defun query-param (name)
  (let ((qs (req:request-query-parameters shiso/requests:*request*)))
    (cdr (assoc name qs :test #'string=))))

;;; ----------------------------------------------------------------------
;;; Pages. The components in components.lisp render the changesets'
;;; field contexts.

(defun render-auth-page (title changeset &key action (code 200) headers)
  (utils:http-response
   (ah:render-to-string
    (ah:</>
     (ac-auth-page :title title
       (ac-auth-form :changeset changeset
                     :action action
                     :submit-label title))))
   :code code
   :headers headers))

(defun render-login-page (changeset &key next (code 200) headers)
  (render-auth-page (i18n:translate "auth-sign-in" :default "Sign in")
                    changeset
                    :action (if next
                                (format nil "/login?next=~A"
                                        (quri:url-encode next :encoding :utf-8))
                                "/login")
                    :code code
                    :headers headers))

(defun render-signup-page (changeset)
  (render-auth-page (i18n:translate "auth-create-account" :default "Create account")
                    changeset
                    :action "/signup"))

;;; ----------------------------------------------------------------------
;;; Controllers.

(defun login-view ()
  (let ((next (utils:safe-next-url (query-param "next"))))
    (if (not (utils:post-request-p))
        (render-login-page (cs:cast 'auth-changesets:login-changeset) :next next)
        (let ((changeset (cs:cast 'auth-changesets:login-changeset
                                  :data (cs:request-params))))
          (handler-case
              (cond
                ((cs:validate-changeset changeset)
                 (session:login-user (cs:cleaned-value changeset :user))
                 (utils:redirect-response (or next guards:*post-login-redirect*)))
                (t
                 (render-login-page changeset :next next)))
            ;; Too many failed attempts: the form again, with the reason, as
            ;; a 429 that says when to try again.
            (errors:too-many-requests (c)
              (cs:add-error changeset nil (errors:http-error-message c))
              (render-login-page changeset
                                 :next next
                                 :code 429
                                 :headers (let ((seconds (errors:retry-after c)))
                                            (and seconds
                                                 (list :retry-after
                                                       (princ-to-string seconds)))))))))))

(defun logout-view ()
  (when (utils:post-request-p)
    (session:logout-user))
  (utils:redirect-response guards:*post-login-redirect*))

(defun sign-up (changeset)
  "Make the user that CHANGESET describes, and sign them in. Return NIL, with an
error in CHANGESET, when another request has just taken the email address."
  (let ((email (cs:cleaned-value changeset 'email))
        ;; Before the transaction, since it's slow.
        (hash (pw:hash-password (cs:cleaned-value changeset 'password))))
    (handler-case
        ;; Both or neither: the route has no transaction of its own.
        (dbi:with-transaction mito:*connection*
          (session:login-user
           (user:make-user email nil :password-hash hash)))
      ;; Not DBI:DBI-ERROR: the SQLite driver lets some of its own errors out.
      (error (condition)
        (unless (user:find-user-by-email email)
          (error condition))
        (auth-changesets:add-email-taken-error changeset)
        nil))))

(defun signup-view ()
  (if (not (utils:post-request-p))
      (render-signup-page (cs:cast 'auth-changesets:signup-changeset))
      (let ((changeset (cs:cast 'auth-changesets:signup-changeset
                                :data (cs:request-params))))
        (if (and (cs:validate-changeset changeset)
                 (sign-up changeset))
            (utils:redirect-response guards:*post-login-redirect*)
            (render-signup-page changeset)))))
