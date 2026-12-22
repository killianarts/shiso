(defpackage #:shiso/auth
  (:use #:cl)
  (:import-from #:shiso/auth/password
                #:hash-password
                #:verify-password
                #:password-needs-rehash-p
                #:make-unusable-password
                #:usable-password-p)
  (:import-from #:shiso/auth/user
                #:user
                #:user-email
                #:user-password-hash
                #:user-is-active
                #:user-is-staff
                #:user-last-login-at
                #:make-user
                #:normalize-email
                #:find-user-by-email
                #:find-user-by-id
                #:set-password
                #:check-password)
  (:import-from #:shiso/auth/session-store
                #:make-store
                #:ensure-session-table
                #:clear-expired-sessions)
  (:import-from #:shiso/auth/session
                #:ensure-tables
                #:session-value
                #:delete-session
                #:current-user
                #:authenticatedp
                #:login-user
                #:update-session-auth-hash
                #:*session-keys-kept-at-login*
                #:logout-user
                #:authenticate
                #:reset-login-attempts)
  (:import-from #:shiso/auth/guards
                #:check-guard
                #:with-guard
                #:guard-controller
                #:require-login
                #:require-staff
                #:login-required
                #:staff-required
                #:*login-url*
                #:*logout-url*
                #:*post-login-redirect*)
  (:import-from #:shiso/auth/changesets
                #:login-changeset
                #:signup-changeset)
  (:import-from #:shiso/auth/createsuperuser
                #:create-superuser
                #:superuser-error)
  (:import-from #:shiso/auth/routes)
  (:export
   ;; Password
   #:hash-password
   #:verify-password
   #:password-needs-rehash-p
   #:make-unusable-password
   #:usable-password-p
   ;; User
   #:user
   #:user-email
   #:user-password-hash
   #:user-is-active
   #:user-is-staff
   #:user-last-login-at
   #:make-user
   #:normalize-email
   #:find-user-by-email
   #:find-user-by-id
   #:set-password
   #:check-password
   ;; Session
   #:ensure-tables
   #:make-store
   #:ensure-session-table
   #:clear-expired-sessions
   #:session-value
   #:delete-session
   #:current-user
   #:authenticatedp
   #:login-user
   #:update-session-auth-hash
   #:*session-keys-kept-at-login*
   #:logout-user
   #:authenticate
   #:reset-login-attempts
   ;; Guards
   #:check-guard
   #:with-guard
   #:guard-controller
   #:require-login
   #:require-staff
   #:login-required
   #:staff-required
   #:*login-url*
   #:*logout-url*
   #:*post-login-redirect*
   ;; Changesets behind the login and signup pages
   #:login-changeset
   #:signup-changeset
   ;; Management
   #:create-superuser
   #:superuser-error))
