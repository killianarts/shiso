(defpackage #:shiso/auth/changesets
  (:use #:cl)
  (:local-nicknames (#:cs #:shiso/changesets)
                    (#:val #:shiso/validators)
                    (#:user #:shiso/auth/user)
                    (#:pw #:shiso/auth/password)
                    (#:session #:shiso/auth/session)
                    (#:i18n #:shiso/i18n))
  (:export
   #:login-changeset
   #:signup-changeset
   #:add-email-taken-error))

(in-package #:shiso/auth/changesets)

;;;; The login and signup forms. Both are standalone changesets: their
;;;; fields are declared here, and each :CLEAN checks them against the
;;;; database.

(cs:define-changeset login-changeset
    ((email :type :email
            :max-length 254
            :label "Email"
            :label-id "auth-email")
     (password :widget :password
               :label "Password"
               :label-id "auth-password"
               :max-length pw:+max-password-length+))
  (:clean (changeset)
    ;; A field with errors has no cleaned value.
    (let ((email (cs:cleaned-value changeset 'email))
          (password (cs:cleaned-value changeset 'password)))
      (when (and email password)
        (let ((found (session:authenticate email password)))
          (if found
              ;; The controller logs this user in.
              (setf (cs:cleaned-value changeset :user) found)
              (cs:add-error changeset nil
                            (i18n:translate "auth-invalid-credentials"
                                            :default "Invalid email or password."))))))))

(defun add-email-taken-error (changeset)
  (cs:add-error changeset 'email
                (i18n:translate "auth-email-taken"
                                :default "A user with that email already exists.")))

(cs:define-changeset signup-changeset
    ((email :type :email
            :max-length 254
            :label "Email"
            :label-id "auth-email")
     (password :widget :password
               :label "Password"
               :label-id "auth-password"
               :max-length pw:+max-password-length+
               :validators ((val:min-length 8)))
     (password-confirm :widget :password
                       :max-length pw:+max-password-length+
                       :label "Confirm password"
                       :label-id "auth-password-confirm"))
  (:clean (changeset)
    (let ((email (cs:cleaned-value changeset 'email))
          (password (cs:cleaned-value changeset 'password))
          (confirmation (cs:cleaned-value changeset 'password-confirm)))
      (when (and password confirmation (string/= password confirmation))
        (cs:add-error changeset 'password-confirm
                      (i18n:translate "auth-passwords-mismatch"
                                      :default "Passwords do not match.")))
      (when (and email (user:find-user-by-email email))
        (add-email-taken-error changeset)))))
