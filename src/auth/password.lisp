(defpackage #:shiso/auth/password
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  (:export
   #:hash-password
   #:verify-password
   #:verify-dummy-password
   #:password-needs-rehash-p
   #:make-unusable-password
   #:usable-password-p
   #:+max-password-length+))

(in-package #:shiso/auth/password)

;;;; Password hashes. New ones are Argon2id's, written in the form other
;;;; Argon2 libraries use: $argon2id$v=19$m=19456,t=2,p=1$<salt>$<hash>.
;;;; Hashes from Shiso 1.0, PBKDF2$SHA256:20000$<salt>$<hash>, still verify,
;;;; and sign-in replaces them.

(settei:define-setting :auth/password-memory settei:integer-setting
  "The memory that hashing one password takes, in KiB. More makes a stolen
hash harder to crack, and sign-in slower. By default, 19456 (19 MiB), as OWASP
recommends with :auth/password-iterations 2."
  :minimum 7168 :maximum 1048576
  :default 19456)

(settei:define-setting :auth/password-iterations settei:integer-setting
  "How many passes over its memory hashing a password makes. By default, 2."
  :minimum 1 :maximum 100
  :default 2)

(defvar *parameters* nil
  "(MEMORY ITERATIONS) to use in place of the settings. Shiso's tests bind it,
to hash quickly.")

(defun parameters ()
  "The memory in KiB and the iterations for a new hash."
  (values-list (or *parameters*
                   (list (internal:setting-value :auth/password-memory 19456)
                         (internal:setting-value :auth/password-iterations 2)))))

(defparameter +max-password-length+ 1024
  "The most characters a password may have.")

(defun octets (string)
  (coerce (trivial-utf-8:string-to-utf-8-bytes string)
          '(simple-array (unsigned-byte 8) (*))))

;;; Argon2id --------------------------------------------------------------------

;; Each hash fills its memory, so many at once could use up the machine's.
(defvar *slots* (bt2:make-semaphore :name "Shiso password hashes" :count 4)
  "Lets four hashes run at once. Others wait.")

(defun argon2id (password salt memory iterations length)
  (bt2:wait-on-semaphore *slots*)
  (unwind-protect
       (ironclad:derive-key (ironclad:make-kdf :argon2id :block-count memory)
                            (octets password) salt iterations length)
    (bt2:signal-semaphore *slots*)))

(defun encode-base64 (octets)
  "OCTETS in base64 without padding, as Argon2's text form has it."
  (string-right-trim "=" (cl-base64:usb8-array-to-base64-string octets)))

(defun decode-base64 (text)
  (let ((padding (mod (- (length text)) 4)))
    (coerce (cl-base64:base64-string-to-usb8-array
             (concatenate 'string text (make-string padding :initial-element #\=)))
            '(simple-array (unsigned-byte 8) (*)))))

(defun hash-password (plaintext)
  "PLAINTEXT hashed with Argon2id and a random salt, as a string that also
holds the salt and the parameters. Takes about a quarter of a second."
  (check-type plaintext string)
  (when (> (length plaintext) +max-password-length+)
    (error "A password may have at most ~D characters." +max-password-length+))
  (multiple-value-bind (memory iterations) (parameters)
    (let ((salt (ironclad:random-data 16)))
      (format nil "$argon2id$v=19$m=~D,t=~D,p=1$~A$~A"
              memory iterations (encode-base64 salt)
              (encode-base64 (argon2id plaintext salt memory iterations 32))))))

;;; Reading a stored hash ----------------------------------------------------------

(defun parse-hash (hash)
  "The parts of HASH: (:argon2id SALT DIGEST MEMORY ITERATIONS), or
(:pbkdf2 SALT DIGEST DIGEST-NAME ITERATIONS). NIL when it is neither, or asks for
absurd work."
  (flet ((matches (regex)
           (let ((groups (nth-value 1 (ppcre:scan-to-strings regex hash))))
             (and groups (coerce groups 'list)))))
    (when (stringp hash)
      (or (destructuring-bind (&optional memory iterations salt digest)
              (matches "\\A\\$argon2id\\$v=19\\$m=([0-9]{1,7}),t=([0-9]{1,3}),p=1\\$([A-Za-z0-9+/]{11,86})\\$([A-Za-z0-9+/]{22,86})\\z")
            (when digest
              (let ((memory (parse-integer memory))
                    (iterations (parse-integer iterations)))
                (when (and (<= 8 memory 1048576) (<= 1 iterations 100))
                  (list :argon2id (decode-base64 salt) (decode-base64 digest)
                        memory iterations)))))
          (destructuring-bind (&optional name iterations salt digest)
              (matches "(?i)\\APBKDF2\\$(SHA1|SHA256|SHA512):([0-9]{1,8})\\$((?:[0-9a-f]{2})+)\\$((?:[0-9a-f]{2})+)\\z")
            (when (and digest (plusp (parse-integer iterations)))
              (list :pbkdf2
                    (ironclad:hex-string-to-byte-array salt)
                    (ironclad:hex-string-to-byte-array digest)
                    (cdr (assoc name '(("SHA1" . :sha1) ("SHA256" . :sha256)
                                       ("SHA512" . :sha512))
                                :test #'string-equal))
                    (parse-integer iterations))))))))

(defun verify-password (plaintext hash)
  "Return T if PLAINTEXT matches HASH (a string from `hash-password'), NIL
otherwise. A HASH that is damaged, unusable or not a string matches nothing.
The comparison takes the same time wherever the hashes differ."
  (when (and (stringp plaintext)
             (<= (length plaintext) +max-password-length+))
    (let ((parsed (ignore-errors (parse-hash hash))))
      (when parsed
        (destructuring-bind (kind salt digest a b) parsed
          (and (ironclad:constant-time-equal
                digest
                (ecase kind
                  (:argon2id (argon2id plaintext salt a b (length digest)))
                  (:pbkdf2 (ironclad:derive-key (ironclad:make-kdf :pbkdf2 :digest a)
                                                (octets plaintext) salt b
                                                (length digest)))))
               t))))))

(defun password-needs-rehash-p (hash)
  "True when HASH isn't what `hash-password' would make now: another
algorithm's, or one with other parameters."
  (let ((parsed (ignore-errors (parse-hash hash))))
    (multiple-value-bind (memory iterations) (parameters)
      (not (and parsed
                (eq (first parsed) :argon2id)
                (= (fourth parsed) memory)
                (= (fifth parsed) iterations))))))

;;; Accounts without a password -------------------------------------------------------

(defun make-unusable-password ()
  "A string to store in place of a hash for a user who can't sign in with a
password, such as one who signs in elsewhere. No password matches it."
  (format nil "!~A" (ironclad:byte-array-to-hex-string (ironclad:random-data 20))))

(defun usable-password-p (hash)
  "True when a password could match HASH."
  (and (ignore-errors (parse-hash hash)) t))

(defvar *dummy* nil
  "((MEMORY ITERATIONS) . HASH): a hash that no password was made for.")

(defun verify-dummy-password (plaintext)
  "Do the work of `verify-password', and return NIL. For an email address
without an account, so that the answer takes as long as for one with an account."
  (let ((parameters (multiple-value-list (parameters)))
        (dummy *dummy*))
    ;; Made on first use, and again when the settings change.
    (unless (equal (car dummy) parameters)
      (setf dummy (cons parameters
                        (hash-password (ironclad:byte-array-to-hex-string
                                        (ironclad:random-data 20))))
            *dummy* dummy))
    (verify-password plaintext (cdr dummy)))
  nil)
