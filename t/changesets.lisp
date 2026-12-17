(defpackage #:shiso/t/changesets
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:cs #:shiso/changesets)
                    (#:models #:shiso/models)
                    (#:i18n #:shiso/i18n)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/changesets)

;;; ----------------------------------------------------------------------
;;; Standalone definitions.

(defvar *topics* '((:sales . "Sales") (:support . "Support"))
  "Choices that CONTACT-CHANGESET reads each time it is cast.")

(cs:define-changeset contact-changeset
    ((name :max-length 20)
     (email :type :email)
     (message :type :text)
     (topic :choices *topics*)
     (age :type :integer :requiredp nil :validators ((shiso:min-value 18)))
     (subscribe :type :boolean)
     (nickname :requiredp nil :validators ((shiso:min-length 3)))
     (starts :type :date :requiredp nil)
     (at :type :datetime :requiredp nil))
  (:clean (changeset)
    (when (equal (cs:cleaned-value changeset 'name) "spam")
      (cs:add-error changeset nil "No spam."))
    (let ((message (cs:cleaned-value changeset 'message)))
      (when (and message (equal message (cs:cleaned-value changeset 'name)))
        (cs:add-error changeset 'message "Say more than your name.")))))

(cs:define-changeset method-changeset
    ((password :widget :password)
     (confirmation :widget :password)))

(defmethod cs:validate-changeset ((changeset method-changeset))
  (unless (equal (cs:cleaned-value changeset 'password)
                 (cs:cleaned-value changeset 'confirmation))
    (cs:add-error changeset "confirmation" "Mismatch."))
  ;; The return value of a method does not decide validity.
  :ignored)

(cs:define-changeset choice-changeset
    ((color :choices (("red" . "Red") ("green" . "Green")))
     (size :choices ((1 . "Small") (2 . "Large")))
     (status :choices ((:draft "Draft") (:published "Published")) :requiredp nil)))

(defmethod cs:cast-field-value ((type (eql :shout)) raw field)
  (declare (ignore field))
  (if (equal raw "quiet")
      (cs:invalid-value "Too quiet.")
      (string-upcase raw)))

(cs:define-changeset custom-type-changeset
    ((word :type :shout)))

(cs:define-changeset role-changeset
    ((role :choices (:admin :editor))
     (state :choices ((draft . "Draft") (published "Published")))
     (size :choices ((small . (string-upcase "small")) ('large "Large")))
     (rank :choices (1 2))
     (tone :choices '(:warm :cool))))

(cs:define-changeset dated-changeset
    ((on :type :date :default "2024-06-01 00:00:00")))

(defun contact-params (&rest overrides)
  "Valid parameters for CONTACT-CHANGESET, with OVERRIDES, a list of pairs."
  (append overrides
          (list (cons "name" "Ada")
                (cons "email" "ada@example.com")
                (cons "message" "Hello there")
                (cons "topic" "sales"))))

(defun contact (&rest overrides)
  (let ((changeset (cs:cast 'contact-changeset
                            :data (apply #'contact-params overrides))))
    (cs:validate-changeset changeset)
    changeset))

(define-test standalone-casts-and-coerces ()
  (let ((changeset (contact (cons "name" "  Ada  ")
                            (cons "age" " 42 ")
                            (cons "subscribe" "on")
                            (cons "message" (format nil "one~C~Ctwo" #\Return #\Linefeed)))))
    (assert-true (cs:changeset-validp changeset))
    (assert-false (cs:changeset-errors changeset))
    (assert-equal "Ada" (cs:cleaned-value changeset 'name))
    (assert-equal "Ada" (cs:cleaned-value changeset "NAME"))
    (assert-equal "Ada" (cs:cleaned-value changeset :name))
    (assert-eql 42 (cs:cleaned-value changeset 'age))
    (assert-eq t (cs:cleaned-value changeset 'subscribe))
    (assert-eq :sales (cs:cleaned-value changeset 'topic))
    (assert-equal (format nil "one~%two") (cs:cleaned-value changeset 'message))))

(define-test required-defaults-to-true-except-boolean ()
  (let ((changeset (cs:cast 'contact-changeset :data nil)))
    (assert-false (cs:validate-changeset changeset))
    (dolist (name '("name" "email" "message" "topic"))
      (assert-eql 1 (length (cs:field-errors changeset name))))
    (dolist (name '("age" "subscribe" "nickname" "starts" "at"))
      (assert-false (cs:field-errors changeset name)))
    (assert-false (cs:cleaned-value changeset 'subscribe))))

(define-test field-validators-run ()
  (let ((changeset (contact (cons "age" "12")
                            (cons "name" "a name far longer than twenty")
                            (cons "email" "nope")
                            (cons "nickname" "ab"))))
    (dolist (name '("age" "name" "email" "nickname"))
      (assert-eql 1 (length (cs:field-errors changeset name))))
    (assert-false (nth-value 1 (cs:cleaned-value changeset 'age)))))

(define-test optional-blank-field-skips-validators ()
  (let ((changeset (contact (cons "nickname" "   "))))
    (assert-true (cs:changeset-validp changeset))
    (assert-equal "" (cs:cleaned-value changeset 'nickname))))

(define-test clean-adds-field-and-form-level-errors ()
  (let ((changeset (contact (cons "name" "spam"))))
    (assert-false (cs:changeset-validp changeset))
    (assert-equal '("No spam.") (cs:non-field-errors changeset)))
  (let ((changeset (contact (cons "message" "Ada"))))
    (assert-equal '("Say more than your name.")
                  (cs:field-errors changeset 'message))
    (assert-false (cs:non-field-errors changeset))))

(define-test validate-changeset-method-works-like-clean ()
  (let ((changeset (cs:cast 'method-changeset
                            :data '(("password" . "one") ("confirmation" . "two")))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("Mismatch.") (cs:field-errors changeset 'confirmation))))

(define-test validity-needs-validation-and-resets ()
  (let ((changeset (cs:cast 'contact-changeset :data (contact-params))))
    (assert-false (cs:changeset-validp changeset)
                  "An unvalidated changeset is not valid")
    (assert-true (cs:validate-changeset changeset))
    (cs:add-error changeset 'email "Taken.")
    (assert-false (cs:changeset-validp changeset))
    (assert-true (cs:validate-changeset changeset)
                 "Validating again starts from no errors")
    (assert-error 'error (cs:add-error changeset 'no-such-field "x"))))

(define-test whitespace-only-is-blank-but-passwords-are-untrimmed ()
  (let ((changeset (contact (cons "name" "   "))))
    (assert-eql 1 (length (cs:field-errors changeset 'name))))
  (let ((changeset (cs:cast 'method-changeset
                            :data '(("password" . "  pad  ")
                                    ("confirmation" . "  pad  ")))))
    (assert-true (cs:validate-changeset changeset))
    (assert-equal "  pad  " (cs:cleaned-value changeset 'password))))

;;; ----------------------------------------------------------------------
;;; Strict coercion.

(define-test integer-rejects-junk ()
  (dolist (junk '("42abc" "abc" "4.2" "1 2" "9223372036854775808"
                  "111111111111111111111111111111" "４２"))
    (let ((changeset (contact (cons "age" junk))))
      (assert-equal '("Enter a whole number.") (cs:field-errors changeset 'age))
      (assert-false (cs:cleaned-value changeset 'age))))
  (assert-eql 99 (cs:cleaned-value (contact (cons "age" "+99")) 'age))
  (assert-true (cs:field-errors (contact (cons "age" "+-99")) 'age))
  (assert-true (cs:field-errors (contact (cons "age" "99.0")) 'age)))

(define-test non-string-values-are-errors-not-crashes ()
  (let ((changeset (contact (cons "name" '("a" "b"))
                            (cons "age" 4.5)
                            (cons "topic" (make-hash-table))
                            (cons "starts" 20240101))))
    (dolist (name '("name" "age" "topic" "starts"))
      (assert-eql 1 (length (cs:field-errors changeset name))))))

(define-test malformed-dates-are-field-errors ()
  (dolist (junk '("yesterday" "2024" "2024-13-01" "2024-02-30" "2024-06-01T10:00"))
    (assert-equal '("Enter a valid date.")
                  (cs:field-errors (contact (cons "starts" junk)) 'starts)))
  (dolist (junk '("yesterday" "2024-06-01T25:00" "2024-06-01T10:61" "2024-06-01T10"))
    (assert-equal '("Enter a valid date and time.")
                  (cs:field-errors (contact (cons "at" junk)) 'at))))

(define-test dates-keep-their-wall-clock-time ()
  (let ((changeset (contact (cons "starts" "2024-06-01")
                            (cons "at" "2024-06-01T14:30"))))
    (assert-true (cs:changeset-validp changeset))
    (assert-equal "2024-06-01T14:30:00"
                  (shiso/internal:format-datetime-local
                   (cs:cleaned-value changeset 'at)))
    (assert-eql 1 (local-time:timestamp-day (cs:cleaned-value changeset 'starts)))))

(define-test choices-are-matched-and-never-interned ()
  (let ((bogus "not-a-declared-choice-xyzzy"))
    (assert-equal '("Select a valid choice.")
                  (cs:field-errors (contact (cons "topic" bogus)) 'topic))
    (assert-false (find-symbol (string-upcase bogus) :keyword)
                  "Submitted text must not be interned"))
  (assert-eq :support
             (cs:cleaned-value (contact (cons "topic" "SUPPORT")) 'topic))
  (let ((changeset (cs:cast 'choice-changeset
                            :data '(("color" . "green")
                                    ("size" . "2")
                                    ("status" . "published")))))
    (assert-true (cs:validate-changeset changeset))
    (assert-equal "green" (cs:cleaned-value changeset 'color))
    (assert-eql 2 (cs:cleaned-value changeset 'size))
    (assert-eq :published (cs:cleaned-value changeset 'status))))

(defun choice-values (changeset name)
  (mapcar #'car (shiso/changesets/fields:changeset-field-choices
                 (cs:find-changeset-field changeset name))))

(defun choice-labels (changeset name)
  (mapcar (lambda (c) (getf c :label))
          (getf (cs:field-context changeset name) :choices)))

(define-test written-out-choices-need-no-quote ()
  (let ((changeset (cs:cast 'role-changeset
                            :data '(("role" . "editor") ("state" . "draft")
                                    ("size" . "large") ("rank" . "2")
                                    ("tone" . "cool")))))
    (assert-equal '(:admin :editor) (choice-values changeset 'role))
    (assert-equal '("Admin" "Editor") (choice-labels changeset 'role))
    (assert-equal '(draft published) (choice-values changeset 'state))
    (assert-equal '("Draft" "Published") (choice-labels changeset 'state))
    (assert-equal '(small large) (choice-values changeset 'size))
    (assert-equal '("SMALL" "Large") (choice-labels changeset 'size))
    (assert-equal '(1 2) (choice-values changeset 'rank))
    (assert-equal '(:warm :cool) (choice-values changeset 'tone))
    (assert-true (cs:validate-changeset changeset))
    (assert-eq :editor (cs:cleaned-value changeset 'role))
    (assert-eq 'draft (cs:cleaned-value changeset 'state))
    (assert-eq 'large (cs:cleaned-value changeset 'size))
    (assert-eql 2 (cs:cleaned-value changeset 'rank))))

(define-test redefining-without-clean-removes-it ()
  (flet ((errors-after (&rest options)
           (eval `(cs:define-changeset redefined-changeset ((name)) ,@options))
           (let ((changeset (cs:cast (intern "REDEFINED-CHANGESET" :shiso/t/changesets)
                                     :data '(("name" . "Ada")))))
             (cs:validate-changeset changeset)
             (cs:non-field-errors changeset))))
    (assert-equal '("Old rule.")
                  (errors-after '(:clean (changeset)
                                  (cs:add-error changeset nil "Old rule."))))
    (assert-false (errors-after))))

(define-test submitted-dates-are-not-truncated ()
  (let* ((changeset (contact (cons "starts" "2024-06-01T10:00")))
         (context (cs:field-context changeset 'starts)))
    (assert-equal '("Enter a valid date.") (getf context :errors))
    (assert-equal "2024-06-01T10:00" (getf context :value)))
  ;; A string that nobody typed, such as a default, still loses its time.
  (assert-equal "2024-06-01"
                (getf (cs:field-context (cs:cast 'dated-changeset) 'on) :value)))

(define-test choices-are-read-on-each-cast ()
  (let ((*topics* '((:billing . "Billing"))))
    (assert-eq :billing (cs:cleaned-value (contact (cons "topic" "billing")) 'topic))
    (assert-true (cs:field-errors (contact) 'topic))))

(define-test custom-field-types ()
  (let ((changeset (cs:cast 'custom-type-changeset :data '(("word" . "hey")))))
    (assert-true (cs:validate-changeset changeset))
    (assert-equal "HEY" (cs:cleaned-value changeset 'word)))
  (let ((changeset (cs:cast 'custom-type-changeset :data '(("word" . "quiet")))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("Too quiet.") (cs:field-errors changeset 'word))))

;;; ----------------------------------------------------------------------
;;; Model-backed changesets.

(defmacro with-book-model (&body body)
  "Define the model BOOK-RECORD in a fresh registry."
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model book-record
             ((title :field-type :char :max-length 40 :verbose-name "Book title"
                     :help-text "As printed on the cover.")
              (contact :field-type :email)
              (pages :col-type (or :integer :null) :blankp t)
              (status :col-type (:varchar 20) :choices ((:draft . "Draft")
                                                        (:done . "Done")))
              (notes :col-type :text :blankp t)
              (isbn :col-type (or (:varchar 20) :null) :blankp t)
              (available :field-type :boolean)
              (released :field-type (or :date :null) :blankp t)
              (secret :col-type :text :widget :password :blankp t)
              (owner-code :col-type (or :text :null) :editablep nil))))
     ,@body))

(defmacro with-book-db (&body body)
  `(with-book-model
     (th:with-memory-db (:tables (book-record))
       ,@body)))

(cs:define-changeset book-changeset ()
  (:model book-record))

(cs:define-changeset short-book-changeset
    ((title :max-length 5 :label "Short title")
     (accept :type :boolean :requiredp t)
     (title-again))
  (:model book-record :fields (title status))
  (:clean (changeset)
    (unless (equal (cs:cleaned-value changeset 'title)
                   (cs:cleaned-value changeset 'title-again))
      (cs:add-error changeset 'title-again "Titles differ."))))

(cs:define-changeset excluding-changeset ()
  (:model book-record :exclude (notes secret created-at)))

(cs:define-changeset typo-changeset ()
  (:model book-record :exclude (secrte)))

(cs:define-changeset contradictory-changeset
    ((notes))
  (:model book-record :exclude (notes)))

(defun book-params (&rest overrides)
  (append overrides
          (list (cons "title" "Dune")
                (cons "contact" "a@b.co")
                (cons "status" "draft"))))

(defun field-names (changeset)
  (mapcar (lambda (f) (string-downcase (cs:changeset-field-name f)))
          (cs:changeset-fields changeset)))

(define-test model-changeset-inherits-metadata ()
  (with-book-model
    (let ((changeset (cs:cast 'book-changeset)))
      (flet ((field (name)
               (find name (cs:changeset-fields changeset)
                     :key #'cs:changeset-field-name :test #'string=)))
        (assert-equal '("title" "contact" "pages" "status" "notes" "isbn"
                        "available" "released" "secret")
                      (field-names changeset))
        (assert-eql 40 (cs:changeset-field-max-length (field "TITLE")))
        (assert-equal "Book title" (cs:changeset-field-label (field "TITLE")))
        (assert-equal "book-record-title" (cs:changeset-field-label-id (field "TITLE")))
        (assert-eq :email (cs:changeset-field-type (field "CONTACT")))
        (assert-eq :integer (cs:changeset-field-type (field "PAGES")))
        (assert-eq :choice (cs:changeset-field-type (field "STATUS")))
        (assert-eq :text (cs:changeset-field-type (field "NOTES")))
        (assert-eq :date (cs:changeset-field-type (field "RELEASED")))
        (assert-eq :password (cs:changeset-field-widget (field "SECRET")))
        (assert-false (cs:changeset-field-requiredp (field "PAGES")))
        (assert-false (cs:changeset-field-requiredp (field "AVAILABLE"))
                      "A boolean is never required by its column")))))

(define-test nullable-varchar-keeps-its-length ()
  (with-book-model
    (let* ((too-long (make-string 21 :initial-element #\x))
           (changeset (cs:cast 'book-changeset
                               :data (book-params (cons "isbn" too-long)))))
      (assert-eql 20 (getf (cs:field-context changeset 'isbn) :max-length))
      (cs:validate-changeset changeset)
      (assert-true (cs:field-errors changeset 'isbn))
      (assert-false (cs:field-errors
                     (let ((ok (cs:cast 'book-changeset
                                        :data (book-params
                                               (cons "isbn" (subseq too-long 1))))))
                       (cs:validate-changeset ok)
                       ok)
                     'isbn)))))

(define-test model-email-field-validates ()
  (with-book-model
    (let ((changeset (cs:cast 'book-changeset :data (book-params))))
      (assert-true (cs:validate-changeset changeset)))
    (let ((changeset (cs:cast 'book-changeset
                              :data (book-params (cons "contact" "nope")))))
      (assert-false (cs:validate-changeset changeset))
      (assert-eql 1 (length (cs:field-errors changeset 'contact))))))

(define-test model-changeset-fields-exclude-and-overrides ()
  (with-book-model
    (let ((changeset (cs:cast 'short-book-changeset)))
      (assert-equal '("title" "status" "accept" "title-again")
                    (field-names changeset)))
    (assert-equal '("title" "contact" "pages" "status" "isbn" "available" "released")
                  (field-names (cs:cast 'excluding-changeset)))
    (assert-error 'error (cs:cast 'typo-changeset))
    (assert-error 'error (cs:cast 'contradictory-changeset))
    (let ((changeset (cs:cast 'short-book-changeset
                              :data '(("title" . "Longer")
                                      ("title-again" . "other")
                                      ("status" . "draft")))))
      (assert-false (cs:validate-changeset changeset))
      (assert-equal '("Must be 5 characters or fewer.")
                    (cs:field-errors changeset 'title)
                    ":max-length replaces the model's own limit")
      (assert-true (cs:field-errors changeset 'accept))
      (assert-equal '("Titles differ.") (cs:field-errors changeset 'title-again))
      (assert-equal "Short title"
                    (getf (cs:field-context changeset 'title) :label)))))

(define-test save-changeset-creates-and-updates ()
  (with-book-db
    (let ((changeset (cs:cast 'book-changeset
                              :data (book-params (cons "available" "on")
                                                 (cons "released" "2024-06-01")
                                                 (cons "secret" "hunter2")))))
      (assert-true (cs:validate-changeset changeset))
      (let* ((created (cs:save-changeset changeset))
             (id (mito:object-id created))
             (stored (mito:find-dao 'book-record :id id)))
        (assert-equal "Dune" (slot-value stored 'title))
        (assert-equal "draft" (slot-value stored 'status))
        (assert-equal "" (slot-value stored 'notes))
        (assert-false (slot-value stored 'isbn) "A blank nullable column is NULL")
        (assert-false (slot-value stored 'pages))
        ;; The returned record is readable without fetching it again.
        (assert-false (slot-value created 'pages))
        (assert-equal "2024-06-01"
                      (getf (cs:field-context (cs:cast 'book-changeset :instance stored)
                                              'released)
                            :value))
        ;; Update: untick the box, leave the password blank.
        (let ((edit (cs:cast 'book-changeset
                             :instance stored
                             :data (book-params (cons "title" "Dune Messiah")
                                                (cons "secret" "")))))
          (assert-true (cs:validate-changeset edit))
          (cs:save-changeset edit)
          (let ((updated (mito:find-dao 'book-record :id id)))
            (assert-equal "Dune Messiah" (slot-value updated 'title))
            (assert-false (slot-value updated 'available))
            (assert-equal "hunter2" (slot-value updated 'secret)
                          "A blank password keeps the stored one")
            (assert-eql 1 (mito:count-dao 'book-record))))))))

(define-test save-changeset-blocks-mass-assignment ()
  (with-book-db
    (let ((changeset (cs:make-model-changeset
                      'book-record
                      :exclude '(notes)
                      :data (book-params (cons "id" "999")
                                         (cons "owner-code" "mine")
                                         (cons "notes" "sneaky")
                                         (cons "created-at" "1999-01-01")))))
      (assert-true (cs:validate-changeset changeset))
      (setf (cs:cleaned-value changeset 'owner-code) "from-clean")
      (assert-error 'error (cs:save-changeset changeset)
                    "NOTES is excluded and NOT NULL, so the insert fails")))
  (with-book-db
    (let ((changeset (cs:make-model-changeset
                      'book-record
                      :exclude '(secret)
                      :data (book-params (cons "id" "999")
                                         (cons "owner-code" "mine")
                                         (cons "secret" "sneaky")))))
      (assert-true (cs:validate-changeset changeset))
      (setf (cs:cleaned-value changeset 'owner-code) "from-clean")
      (let ((record (cs:save-changeset changeset :secret "server-set")))
        (assert-false (eql 999 (mito:object-id record)))
        (assert-equal "server-set" (slot-value record 'secret))
        (assert-false (and (slot-boundp record 'owner-code)
                           (slot-value record 'owner-code)))))))

(define-test save-changeset-refuses-invalid-and-modelless ()
  (with-book-model
    (assert-error 'error (cs:save-changeset (cs:cast 'book-changeset :data nil)))
    (let ((changeset (cs:cast 'book-changeset :data nil)))
      (cs:validate-changeset changeset)
      (assert-error 'error (cs:save-changeset changeset))))
  (assert-error 'error (cs:save-changeset (contact))))

(define-test make-model-changeset-for-run-time-models ()
  (with-book-model
    (let ((changeset (cs:make-model-changeset "book-record" :fields '(title pages))))
      (assert-equal '("title" "pages") (field-names changeset))
      (assert-eq 'book-record (cs:changeset-model-name changeset)))
    (assert-error 'error (cs:make-model-changeset "no-such-model"))
    (assert-error 'error (cs:make-model-changeset 'book-record :fields '(titel)))))

;;; ----------------------------------------------------------------------
;;; Custom validators and per-use messages.

(shiso:define-validator company-address (value)
  :type string
  :message "Use your company address."
  (search "@example.com" value))

(cs:define-changeset message-changeset
    ((name :max-length 10
           :validators ((shiso:not-blank :message "Tell us your name.")
                        (shiso:max-length 10 :message "Too long.")))
     (email :type :email
            :validators ((shiso:valid-email :message "Work email only.")))
     (work :requiredp nil :validators (company-address))
     (code :requiredp nil
           :validators ((shiso:min-length 3 :message "Too short.")))))

(define-test changeset-uses-custom-and-overridden-validators ()
  (let ((changeset (cs:cast 'message-changeset
                            :data '(("name" . "much too long a name")
                                    ("email" . "nope")
                                    ("work" . "ada@elsewhere.test")
                                    ("code" . "ab")))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("Too long.") (cs:field-errors changeset 'name))
    (assert-equal '("Work email only.") (cs:field-errors changeset 'email))
    (assert-equal '("Use your company address.")
                  (cs:field-errors changeset 'work))
    (assert-equal '("Too short.") (cs:field-errors changeset 'code))))

(define-test blank-required-field-uses-not-blank-message ()
  (let ((changeset (cs:cast 'message-changeset :data '(("name" . "   ")))))
    (assert-false (cs:validate-changeset changeset))
    (assert-equal '("Tell us your name.") (cs:field-errors changeset 'name))
    (assert-equal '("This field is required.")
                  (cs:field-errors changeset 'email))))

(define-test model-validators-replace-field-type-defaults ()
  (th:with-isolated-registries (:models)
    (eval '(shiso:define-model message-record
            ((title :field-type :char :max-length 40
                    :validators ((shiso:max-length 5 :message "Five at most.")))
             (contact :field-type :email
                      :validators ((shiso:valid-email :message "Work email only.")))
             (slug :field-type :slug
                   :validators ((shiso:matches-pattern
                                 "^post-" :message "Start with post-.")))
             (tag :field-type :slug
                  :validators ((shiso:matches-pattern
                                "^[a-z0-9-]+$" :message "Lowercase only.")))
             (work :field-type :char :max-length 100
                   :validators (company-address)))))
    (let ((changeset (cs:make-model-changeset
                      'message-record
                      :data '(("title" . "abcdefgh") ("contact" . "nope")
                              ("slug" . "NOPE") ("tag" . "NOPE")
                              ("work" . "ada@elsewhere.test")))))
      (assert-false (cs:validate-changeset changeset))
      (assert-equal '("Five at most.") (cs:field-errors changeset 'title))
      (assert-equal '("Work email only.") (cs:field-errors changeset 'contact))
      (assert-equal '("Does not match the expected pattern." "Start with post-.")
                    (cs:field-errors changeset 'slug)
                    "A different pattern is a second check")
      (assert-equal '("Lowercase only.") (cs:field-errors changeset 'tag))
      (assert-equal '("Use your company address.")
                    (cs:field-errors changeset 'work)))))

;;; ----------------------------------------------------------------------
;;; Contradictions.

(defmacro with-checked-record (&body body)
  "Define the model CHECKED-RECORD in a fresh registry."
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model checked-record
             ((title :col-type (:varchar 40))
              (nick :col-type (or (:varchar 40) :null) :blankp t)
              (short :col-type :text :validators ((shiso:max-length 10)))
              (price :col-type (:numeric (8 2)) :blankp t))))
     ,@body))

(defun cast-checked (specs &optional model)
  "Define a changeset with SPECS, over MODEL if given, and cast it."
  (eval `(cs:define-changeset checked-changeset ,specs
           ,@(when model `((:model ,model)))))
  (cs:cast (intern "CHECKED-CHANGESET" :shiso/t/changesets)))

(defmacro assert-contradiction (specs &optional model)
  `(assert-error 'shiso/validators:validator-contradiction
                 (cast-checked ',specs ',model)))

(defmacro assert-accepted (specs &optional model)
  `(assert-true (cast-checked ',specs ',model)))

(define-test changeset-rejects-lengths-over-the-column ()
  (with-checked-record
    (dolist (name '(title nick))
      (dolist (options '((:max-length 50)
                         (:validators ((shiso:max-length 50)))
                         (:validators ((shiso:min-length 50)))))
        (assert-error 'shiso/validators:validator-contradiction
                      (cast-checked (list (cons name options)) 'checked-record))))
    (assert-accepted ((title :max-length 5)) checked-record)
    (assert-accepted ((title :validators ((shiso:max-length 5 :message "No."))))
                     checked-record)
    (assert-accepted ((title :virtual t :max-length 50)) checked-record)
    (assert-true (cs:make-model-changeset 'checked-record))))

(define-test changeset-rejects-unsatisfiable-bounds ()
  (assert-contradiction ((name :max-length 5
                               :validators ((shiso:min-length 8)))))
  (assert-contradiction ((name :validators ((shiso:min-length 8)
                                            (shiso:max-length 5)))))
  (assert-contradiction ((age :type :integer
                              :validators ((shiso:min-value 8)
                                           (shiso:max-value 5)))))
  (assert-accepted ((name :max-length 8 :validators ((shiso:min-length 8)))))
  (assert-accepted ((name :validators ((shiso:min-length 8)
                                       (shiso:max-length 8)))
                    (age :type :integer :validators ((shiso:min-value 5)
                                                     (shiso:max-value 5)))))
  (with-checked-record
    (assert-contradiction ((title :validators ((shiso:min-length 8)
                                               (shiso:max-length 5))))
                          checked-record)
    (assert-contradiction ((short :validators ((shiso:min-length 11))))
                          checked-record)
    (assert-contradiction ((title :max-length 5
                                  :validators ((shiso:min-length 8))))
                          checked-record)))

(define-test changeset-rejects-validators-of-another-type ()
  (assert-contradiction ((name :validators ((shiso:min-value 5)))))
  (assert-contradiction ((age :type :integer
                              :validators ((shiso:max-length 10)))))
  (assert-contradiction ((born :type :date :validators (shiso:valid-email))))
  (assert-accepted ((age :type :integer :validators ((shiso:min-value 0)))
                    (email :type :email :validators ((shiso:max-length 10)))
                    (born :type :date :validators (shiso:not-blank))
                    (size :choices (1 2) :validators ((shiso:min-value 1)))
                    (word :type :shout :validators ((shiso:min-value 1)))))
  (with-checked-record
    (assert-contradiction ((title :validators ((shiso:min-value 5))))
                          checked-record)
    (assert-accepted ((price :validators ((shiso:min-value 0))))
                     checked-record)
    (assert-contradiction ((price :validators ((shiso:max-length 5))))
                          checked-record)
    (assert-contradiction ((price :type :string
                                  :validators ((shiso:min-value 0))))
                          checked-record)
    ;; The model's own validators stay quiet under a new type.
    (assert-accepted ((short :type :integer)) checked-record)))

(define-test contradiction-names-the-field-and-validator ()
  (let ((condition (handler-case
                       (cast-checked '((name :max-length 5
                                             :validators ((shiso:min-length 8)))))
                     (shiso:validator-contradiction (c) c))))
    (assert-equal (format nil "Field name of changeset checked-changeset: ~
no value satisfies both (min-length 8) and :max-length 5.")
                  (princ-to-string condition))))

;;; ----------------------------------------------------------------------
;;; Decimals.

(cs:define-changeset decimal-changeset
    ((price :type :decimal
            :validators ((shiso:min-value 0.1) (shiso:max-value 9.99)))
     (tenth :type :decimal :requiredp nil
            :validators ((shiso:min-value 0.1) (shiso:max-value 0.1)))))

(defun decimal-result (name text)
  "The cleaned value of the field NAME for TEXT, and its errors."
  (let ((changeset (cs:cast 'decimal-changeset
                            ;; The first "price" wins.
                            :data (list (cons name text) (cons "price" "1")))))
    (cs:validate-changeset changeset)
    (values (cs:cleaned-value changeset name)
            (cs:field-errors changeset name))))

(define-test decimals-are-cast-exactly ()
  (assert-eql 999/100 (decimal-result "price" "9.99"))
  (assert-eql 999/100 (decimal-result "price" " +9.99 "))
  (assert-eql 5 (decimal-result "price" "5."))
  (assert-eql 1/2 (decimal-result "price" ".5"))
  (assert-eql 2 (decimal-result "price" "2.00")))

(define-test decimal-rejects-junk ()
  (dolist (junk (list "abc" "1e3" "1,5" "1.2.3" "." "-" "１.５" "#x10" "1/2"
                      "99999999999999999999" "1000000000000000000.5"
                      (make-string 401 :initial-element #\1)))
    (multiple-value-bind (value errors) (decimal-result "price" junk)
      (assert-false value)
      (assert-equal '("Enter a number.") errors))))

(define-test decimal-bounds-read-float-limits-as-written ()
  (assert-false (nth-value 1 (decimal-result "price" "0.1")))
  (assert-false (nth-value 1 (decimal-result "price" "9.99")))
  (assert-false (nth-value 1 (decimal-result "tenth" "0.1")))
  (assert-equal '("Must be at least 0.1.")
                (nth-value 1 (decimal-result "price" "-3")))
  (assert-equal '("Must be at most 9.99.")
                (nth-value 1 (decimal-result "price" "10"))))

(defmacro with-product-db (&body body)
  "Define the model PRODUCT-RECORD in a fresh registry and database."
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model product-record
             ((price :field-type :decimal :precision 8 :scale 2
                     :validators ((shiso:min-value 0)))
              (weight :col-type (or :double :null) :blankp t))))
     (th:with-memory-db (:tables (product-record))
       ,@body)))

(cs:define-changeset product-changeset ()
  (:model product-record))

(define-test computed-floats-survive-an-edit ()
  (with-product-db
    (dolist (number (list (+ 0.1d0 0.2d0) (/ 1d0 3) 1.5d-30 1d17 -0d0))
      (let* ((record (mito:create-dao 'product-record :price 1 :weight number))
             (stored (mito:find-dao 'product-record
                                    :id (mito:object-id record)))
             (shown (getf (cs:field-context
                           (cs:cast 'product-changeset :instance stored) 'weight)
                          :value))
             (edit (cs:cast 'product-changeset
                            :instance stored
                            :data (list (cons "price" "1")
                                        (cons "weight" shown)))))
        (assert-true (cs:validate-changeset edit))
        (cs:save-changeset edit)
        (assert-true (= number (slot-value (mito:find-dao
                                            'product-record
                                            :id (mito:object-id record))
                                           'weight)))))))

(define-test decimal-columns-save-and-show-as-written ()
  (with-product-db
    (let ((changeset (cs:cast 'product-changeset
                              :data '(("price" . "19.99") ("weight" . "")))))
      (assert-true (cs:validate-changeset changeset))
      (assert-eql 1999/100 (cs:cleaned-value changeset 'price))
      (let* ((id (mito:object-id (cs:save-changeset changeset)))
             (stored (mito:find-dao 'product-record :id id))
             (shown (getf (cs:field-context
                           (cs:cast 'product-changeset :instance stored) 'price)
                          :value)))
        (assert-equal "19.99" shown)
        (assert-false (slot-value stored 'weight) "A blank decimal is NULL")
        (let ((edit (cs:cast 'product-changeset
                             :instance stored
                             :data (list (cons "price" shown)
                                         (cons "weight" "0.000012")))))
          (assert-true (cs:validate-changeset edit))
          (cs:save-changeset edit)
          (assert-equal "0.000012"
                        (getf (cs:field-context
                               (cs:cast 'product-changeset
                                        :instance (mito:find-dao 'product-record
                                                                 :id id))
                               'weight)
                              :value))))
      (let ((negative (cs:cast 'product-changeset :data '(("price" . "-1")))))
        (assert-false (cs:validate-changeset negative))
        (assert-equal '("Must be at least 0.")
                      (cs:field-errors negative 'price))))))

#+sbcl
(define-test decimal-handles-infinity-and-nan-without-crashing ()
  (let ((inf (sb-kernel:make-double-float #x7ff00000 0))
        (nan (sb-kernel:make-double-float #x7ff80000 0)))
    (assert-true (eql inf (shiso/internal:exact-number inf)))
    (assert-true (sb-ext:float-nan-p (shiso/internal:exact-number nan)))
    (assert-true (stringp (shiso/internal:format-decimal inf)))
    (assert-true (stringp (shiso/internal:format-decimal nan)))
    (dolist (bad (list inf nan))
      (multiple-value-bind (value errors) (decimal-result "price" bad)
        (assert-false value)
        (assert-equal '("Enter a number.") errors)))))

;;; ----------------------------------------------------------------------
;;; Headless render context.

(define-test context-values-are-sticky ()
  (with-book-db
    (let ((record (mito:create-dao 'book-record
                                   :title "Old" :contact "a@b.co" :status "done"
                                   :notes "n" :available t :secret "s")))
      (let ((get (cs:cast 'book-changeset :instance record)))
        (assert-equal "Old" (getf (cs:field-context get 'title) :value))
        (assert-true (getf (cs:field-context get 'available) :checkedp))
        (assert-equal "" (getf (cs:field-context get 'secret) :value))
        (assert-equal "" (getf (cs:field-context get 'pages) :value))
        (assert-equal '(nil t)
                      (mapcar (lambda (c) (getf c :selectedp))
                              (getf (cs:field-context get 'status) :choices))))
      (let ((post (cs:cast 'book-changeset
                           :instance record
                           :data '(("title" . "New") ("pages" . "12abc")
                                   ("secret" . "typed")))))
        (assert-equal "New" (getf (cs:field-context post 'title) :value))
        (assert-equal "12abc" (getf (cs:field-context post 'pages) :value))
        (assert-false (getf (cs:field-context post 'available) :checkedp)
                      "An unsent checkbox is unticked, whatever the record says")
        (assert-equal "" (getf (cs:field-context post 'secret) :value)))
      (let ((empty (cs:cast 'book-changeset :instance record :data nil)))
        (assert-equal "" (getf (cs:field-context empty 'title) :value)
                      "An empty submission does not fall back to the record")))))

(cs:define-changeset default-changeset
    ((title :default "Untitled")
     (day :type :date :initial (local-time:encode-timestamp 0 0 0 0 2 3 2024))
     (at :type :datetime :default (local-time:encode-timestamp 0 5 4 15 2 3 2024))
     (agree :type :boolean :default t)))

(define-test context-formats-defaults ()
  (let ((changeset (cs:cast 'default-changeset)))
    (assert-equal '("Untitled" "2024-03-02" "2024-03-02T15:04:05" "on")
                  (mapcar (lambda (c) (getf c :value))
                          (cs:changeset-field-contexts changeset)))
    (assert-equal '(:text-input :date :datetime-local :checkbox)
                  (mapcar (lambda (c) (getf c :widget))
                          (cs:changeset-field-contexts changeset)))))

(define-test context-localizes-labels-help-and-choices ()
  (with-book-model
    (th:with-temp-dir (root :prefix "shiso-changesets")
      (th:write-text-file
       (merge-pathnames "ja-JP/books.ftl" root)
       "book-record-title = 題名
book-record-title-help = 表紙のとおり
Draft = 下書き
validators-not-blank = 必須です
")
      (let ((i18n::*fluent* nil)
            (i18n:*locale* :en-us)
            (i18n:*default-locale* :en-us)
            (i18n:*fallback-locale* :en-us))
        (i18n:load-localisations :root root
                                 :default-locale :en-us
                                 :fallback-locale :en-us)
        (i18n:with-locale :ja-jp
          (let* ((changeset (cs:cast 'book-changeset :data nil))
                 (valid (cs:validate-changeset changeset))
                 (title (cs:field-context changeset 'title)))
            (assert-false valid)
            (assert-equal "題名" (getf title :label))
            (assert-equal "表紙のとおり" (getf title :help-text))
            (assert-equal '("必須です") (getf title :errors))
            (assert-equal "下書き"
                          (getf (first (getf (cs:field-context changeset 'status)
                                             :choices))
                                :label))))))))

(define-test request-params-reads-the-body ()
  (th:with-request-env ((th:make-test-env "/" :method :POST
                                              :body (th:form-body '(("name" . "Ada Lovelace")))))
    (assert-equal '(("name" . "Ada Lovelace")) (cs:request-params)))
  (assert-error 'error (cs:request-params)))

(define-test csrf-input-renders-in-a-session ()
  (flet ((render ()
           (almighty-html:render-to-string
            (almighty-html:</> (shiso:ac-csrf-input)))))
    (assert-equal "" (render) "Nothing outside a request")
    (let ((session (make-hash-table :test 'equal))
          (html nil))
      (funcall (funcall lack/middleware/csrf:*lack-middleware-csrf*
                        (lambda (env)
                          (th:with-request-env (env)
                            (setf html (render)))))
               (th:make-test-env "/" :session session))
      (assert-true (search "name=\"_csrf_token\"" html))
      (assert-true (search (gethash "_csrf_token" session) html)))))

(define-test password-hash-is-not-a-form-field-of-user ()
  (let ((changeset (cs:make-model-changeset 'shiso/auth/user:user)))
    (assert-equal '("email" "is-active" "is-staff") (field-names changeset))
    (assert-true (cs:validate-changeset
                  (cs:make-model-changeset 'shiso/auth/user:user
                                           :data '(("email" . "a@b.co")))))))

;;; ----------------------------------------------------------------------
;;; Foreign keys.

(defmacro with-fk-db (&body body)
  "Define AUTHOR-RECORD and POST-RECORD, which points at it, with their tables."
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model author-record
             ((name :field-type :char :max-length 40)
              (bio :col-type :text :blankp t :initform ""))))
     (eval '(shiso:define-model post-record
             ((title :field-type :char :max-length 40)
              (author :foreign-key "author-record")
              (editor :col-type (or :integer :null) :foreign-key "author-record"
                      :blankp t))))
     (th:with-memory-db (:tables (author-record post-record))
       ,@body)))

(defun make-author (name)
  (mito:create-dao 'author-record :name name))

(defun post-changeset (&rest data)
  (cs:make-model-changeset 'post-record :data data))

(define-test foreign-key-field-is-a-select-of-records ()
  (with-fk-db
    (let* ((ada (make-author "Ada"))
           (grace (make-author "Grace"))
           (field (cs:find-changeset-field (post-changeset) 'author)))
      (assert-eq :foreign-key (cs:changeset-field-type field))
      (assert-equal "author-record" (cs:changeset-field-foreign-key field))
      (assert-eq :select (cs:resolve-widget field))
      (let* ((changeset (cs:make-model-changeset
                         'post-record
                         :data `(("author" . ,(princ-to-string (mito:object-id grace))))))
             (context (cs:field-context changeset 'author))
             (choices (getf context :choices)))
        (assert-equal (list (princ-to-string (mito:object-id ada))
                            (princ-to-string (mito:object-id grace)))
                      (mapcar (lambda (c) (getf c :value)) choices))
        (assert-equal '("Ada" "Grace") (mapcar (lambda (c) (getf c :label)) choices))
        (assert-equal '(nil t) (mapcar (lambda (c) (getf c :selectedp)) choices))))))

(define-test foreign-key-casts-an-existing-id ()
  (with-fk-db
    (let* ((ada (make-author "Ada"))
           (changeset (post-changeset `("title" . "Notes")
                                      `("author" . ,(format nil " ~D " (mito:object-id ada))))))
      (assert-true (cs:validate-changeset changeset))
      (assert-eql (mito:object-id ada) (cs:cleaned-value changeset 'author))
      (let ((post (cs:save-changeset changeset)))
        (assert-eql (mito:object-id ada) (slot-value post 'author))))))

(define-test foreign-key-rejects-ids-that-name-no-record ()
  (with-fk-db
    (make-author "Ada")
    (dolist (bad '("999" "0" "-1" "abc" "1.5" "1 2" "99999999999999999999999"))
      (let ((changeset (post-changeset '("title" . "Notes") `("author" . ,bad))))
        (assert-false (cs:validate-changeset changeset) bad)
        (assert-equal '("Select a valid choice.") (cs:field-errors changeset 'author)
                      bad)))))

(define-test foreign-key-required-and-nullable ()
  (with-fk-db
    (let ((ada (make-author "Ada")))
      (let ((changeset (post-changeset '("title" . "Notes") '("author" . ""))))
        (assert-false (cs:validate-changeset changeset))
        (assert-equal '("This field is required.") (cs:field-errors changeset 'author)))
      ;; EDITOR is nullable and blank-able.
      (let ((changeset (post-changeset '("title" . "Notes")
                                       `("author" . ,(princ-to-string (mito:object-id ada)))
                                       '("editor" . ""))))
        (assert-true (cs:validate-changeset changeset))
        (assert-false (slot-value (cs:save-changeset changeset) 'editor)))
      (let ((changeset (post-changeset '("title" . "Notes")
                                       `("author" . ,(princ-to-string (mito:object-id ada)))
                                       '("editor" . "999"))))
        (assert-false (cs:validate-changeset changeset))
        (assert-equal '("Select a valid choice.") (cs:field-errors changeset 'editor))))))

(define-test foreign-key-edit-form-preselects-the-record ()
  (with-fk-db
    (make-author "Ada")
    (let* ((grace (make-author "Grace"))
           (post (mito:create-dao 'post-record :title "Notes"
                                               :author (mito:object-id grace)))
           (changeset (cs:make-model-changeset 'post-record :instance post))
           (choices (getf (cs:field-context changeset 'author) :choices)))
      (assert-equal '(nil t) (mapcar (lambda (c) (getf c :selectedp)) choices)))))

(define-test record-label-defaults-to-the-first-text-field ()
  (with-fk-db
    (let ((ada (make-author "Ada")))
      (assert-equal "Ada" (models:record-label ada))
      (setf (slot-value ada 'name) "")
      (assert-equal (format nil "Author-Record #~D" (mito:object-id ada))
                    (models:record-label ada))
      (assert-equal "Ada" (shiso:record-label (make-instance 'author-record :name "Ada"))))))

(define-test record-label-can-be-overridden ()
  (with-fk-db
    (eval '(defmethod models:record-label ((post post-record))
            (format nil "Post: ~A" (slot-value post 'title))))
    (unwind-protect
         (let ((ada (make-author "Ada")))
           (mito:create-dao 'post-record :title "Notes" :author (mito:object-id ada))
           (let ((choices (getf (cs:field-context
                                 (cs:make-model-changeset 'post-record)
                                 'editor)
                                :choices)))
             ;; EDITOR points at authors, which keep their default label.
             (assert-equal '("Ada") (mapcar (lambda (c) (getf c :label)) choices)))
           (assert-equal "Post: Notes"
                         (models:record-label (first (mito:select-dao 'post-record)))))
      (remove-method #'models:record-label
                     (find-method #'models:record-label '() (list (find-class 'post-record)))))))

(define-test foreign-key-without-a-database-has-no-choices ()
  (th:with-isolated-registries (:models)
    (eval '(shiso:define-model author-record ((name :field-type :char :max-length 40))))
    (eval '(shiso:define-model post-record
            ((author :foreign-key "author-record"))))
    (let ((mito:*connection* nil))
      (assert-equal nil (getf (cs:field-context (cs:make-model-changeset 'post-record)
                                                'author)
                              :choices)))))

(define-test explicit-choices-replace-the-foreign-key-records ()
  (with-fk-db
    (make-author "Ada")
    (eval '(shiso:define-changeset pick-post-changeset
            ((author :choices ((1 . "One") (2 . "Two"))))
            (:model post-record :fields (author))))
    (let* ((changeset (cs:cast 'pick-post-changeset))
           (field (cs:find-changeset-field changeset 'author)))
      (assert-eq :choice (cs:changeset-field-type field))
      (assert-equal '("One" "Two")
                    (mapcar (lambda (c) (getf c :label))
                            (getf (cs:field-context changeset 'author) :choices))))))

;;; A foreign key to a model whose key is text.

(defmacro with-string-key-target (&body body)
  "Register TAG-RECORD, whose primary key is text, and define a changeset base
over it. DEFINE-MODEL makes integer keys, so the class is written by hand."
  `(th:with-isolated-registries (:models)
     (eval '(defclass tag-record ()
             ((id :col-type (:varchar 20) :primary-key t :initarg :id :accessor tag-id))
             (:metaclass mito:dao-table-class)))
     (shiso/models:register-model 'tag-record (find-class 'tag-record) '())
     ,@body))

(define-test foreign-key-to-a-string-key-takes-string-validators ()
  (with-string-key-target
    (assert-eq 'string
               (shiso/changesets/fields::field-value-type
                (cs::make-changeset-field 'tag :type :foreign-key :foreign-key "tag-record")))
    ;; Text validators fit a text key; number validators do not.
    (assert-accepted ((tag :type :foreign-key :foreign-key "tag-record"
                           :validators ((shiso:min-length 2) (shiso:max-length 20)))))
    (assert-contradiction ((tag :type :foreign-key :foreign-key "tag-record"
                                :validators ((shiso:min-value 1)))))))

(define-test foreign-key-to-an-integer-key-still-takes-number-validators ()
  (with-fk-db
    (assert-accepted ((author :type :foreign-key :foreign-key "author-record"
                              :validators ((shiso:min-value 1)))))
    (assert-contradiction ((author :type :foreign-key :foreign-key "author-record"
                                   :validators ((shiso:min-length 2)))))))

(define-test foreign-key-to-an-unknown-model-guesses-no-type ()
  (th:with-isolated-registries (:models)
    (assert-false (shiso/changesets/fields::field-value-type
                   (cs::make-changeset-field 'tag :type :foreign-key
                                                  :foreign-key "not-defined-yet")))
    (assert-accepted ((tag :type :foreign-key :foreign-key "not-defined-yet"
                           :validators ((shiso:min-length 2)))))
    (assert-accepted ((tag :type :foreign-key :foreign-key "not-defined-yet"
                           :validators ((shiso:min-value 1)))))))
