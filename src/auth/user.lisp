(defpackage #:shiso/auth/user
  (:use #:cl)
  (:local-nicknames (#:pw #:shiso/auth/password)
                    (#:models #:shiso/models))
  (:export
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
   #:touch-last-login))

(in-package #:shiso/auth/user)

(models:define-model user
    ((email :field-type :email
            :verbose-name "Email"
            :help-text "User's email address; used as the login identifier.")
     (password-hash :field-type :text
                    :verbose-name "Password hash"
                    :editablep nil)
     (is-active :field-type :boolean
                :default t
                :verbose-name "Active")
     (is-staff :field-type :boolean
               :default nil
               :verbose-name "Staff"
               :help-text "Staff users may access the admin.")
     (last-login-at :field-type (or :datetime :null)
                    :initform nil
                    :verbose-name "Last login"
                    :editablep nil))
  (:table-name "shiso_user")
  (:unique-keys email))

(defun normalize-email (email)
  "EMAIL as Shiso stores it: lowercase, without space around it. So one
address can't have two accounts, and people may type it either way."
  (string-downcase
   (string-trim '(#\Space #\Tab #\Newline #\Return #\Page #\No-break_space) email)))

(defun make-user (email plaintext-password &key (is-active t) (is-staff nil) password-hash)
  "Create and persist a new user. Stores EMAIL normalized, and hashes
PLAINTEXT-PASSWORD before storing. PASSWORD-HASH, from HASH-PASSWORD, takes its
place when you hash the password first, such as before a transaction."
  (mito:create-dao 'user
                   :email (normalize-email email)
                   :password-hash (or password-hash
                                      (pw:hash-password plaintext-password))
                   :is-active is-active
                   :is-staff is-staff))

(defun find-user-by-email (email)
  "Return the user with EMAIL, in any letter case, or NIL.

Shiso 1.0 kept the letter case, so one address may have several accounts from
then. The one whose address is exactly EMAIL is first, then the one in
lowercase, and then the oldest."
  (when (and (stringp email) (plusp (length email)))
    ;; The unique key serves the first two. LOWER reads the whole table, so it
    ;; is last, for an address that Shiso 1.0 stored with capitals.
    (or (mito:find-dao 'user :email email)
        (mito:find-dao 'user :email (normalize-email email))
        (first (mito:select-dao 'user
                 (sxql:where (:= (:lower :email) (normalize-email email)))
                 (sxql:order-by :id)
                 (sxql:limit 1))))))

(defun find-user-by-id (id)
  "Return the user with primary key ID, or NIL."
  (when id
    (mito:find-dao 'user :id id)))

(defun set-password (user plaintext-password)
  "Update USER's password to PLAINTEXT-PASSWORD (hashing it) and persist."
  (setf (user-password-hash user) (pw:hash-password plaintext-password))
  (mito:save-dao user))

(defun check-password (user plaintext-password)
  "Return T if PLAINTEXT-PASSWORD matches USER's stored hash."
  (pw:verify-password plaintext-password (user-password-hash user)))

(defun touch-last-login (user)
  "Stamp USER's last-login-at to now and persist."
  (setf (user-last-login-at user) (local-time:now))
  (mito:save-dao user))
