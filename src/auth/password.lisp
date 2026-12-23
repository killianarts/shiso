(defpackage #:shiso/auth/password
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal)
                    (#:passwords #:almighty-passwords))
  (:export
   #:hash-password
   #:verify-password
   #:verify-dummy-password
   #:password-needs-rehash-p
   #:make-unusable-password
   #:usable-password-p
   #:+max-password-length+))

(in-package #:shiso/auth/password)

;;;; Password hashes. almighty-passwords does the work: new hashes are
;;;; Argon2id's, in the form other Argon2 libraries use, and the PBKDF2 hashes
;;;; of Shiso 1.0 still verify. This file gives it Shiso's settings.

;; The maxima are almighty-passwords' limits on a stored hash, so every value
;; that a setting accepts is one that the library hashes with and verifies.
(settei:define-setting :auth/password-memory settei:integer-setting
  "The memory that hashing one password takes, in KiB. More makes a stolen
hash harder to crack, and sign-in slower. By default, 19456 (19 MiB), as OWASP
recommends with :auth/password-iterations 2."
  :minimum 7168 :maximum 262144
  :default 19456)

(settei:define-setting :auth/password-iterations settei:integer-setting
  "How many passes over its memory hashing a password makes. By default, 2."
  :minimum 1 :maximum 20
  :default 2)

(defvar *parameters* nil
  "(MEMORY ITERATIONS) to use in place of the settings. Shiso's tests bind it,
to hash quickly.")

(defun parameters ()
  "The memory in KiB and the iterations for a new hash."
  (values-list (or *parameters*
                   (list (internal:setting-value :auth/password-memory 19456)
                         (internal:setting-value :auth/password-iterations 2)))))

(defparameter +max-password-length+ passwords:*max-password-length*
  "The most characters a password may have.")

(defun hash-password (plaintext)
  "PLAINTEXT hashed with Argon2id and a random salt, as a string that also
holds the salt and the parameters. Takes about a quarter of a second."
  (multiple-value-bind (memory iterations) (parameters)
    (passwords:hash-password plaintext :memory memory :iterations iterations)))

(defun verify-password (plaintext hash)
  "Return T if PLAINTEXT matches HASH (a string from `hash-password'), NIL
otherwise. A HASH that is damaged, unusable or not a string matches nothing.
The comparison takes the same time wherever the hashes differ."
  (passwords:verify-password plaintext hash))

(defun password-needs-rehash-p (hash)
  "True when HASH isn't what `hash-password' would make now: another
algorithm's, or one with other parameters."
  (multiple-value-bind (memory iterations) (parameters)
    (passwords:password-needs-rehash-p hash :memory memory :iterations iterations)))

(defun make-unusable-password ()
  "A string to store in place of a hash for a user who can't sign in with a
password, such as one who signs in elsewhere. No password matches it."
  (passwords:make-unusable-password))

(defun usable-password-p (hash)
  "True when a password could match HASH."
  (passwords:usable-password-p hash))

(defun verify-dummy-password (plaintext)
  "Do the work of `verify-password', and return NIL. For an email address
without an account, so that the answer takes as long as for one with an account."
  (multiple-value-bind (memory iterations) (parameters)
    (passwords:verify-dummy-password plaintext :memory memory :iterations iterations)))
