(defpackage #:shiso/t/validators
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:val #:shiso/validators)
                    (#:i18n #:shiso/i18n)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/validators)

(define-test not-blank-rejects-nil ()
  (assert-true (stringp (shiso/validators:not-blank nil))
               "nil should be rejected"))

(define-test not-blank-rejects-empty-string ()
  (assert-true (stringp (shiso/validators:not-blank ""))
               "Empty string should be rejected"))

(define-test not-blank-rejects-whitespace ()
  (assert-true (stringp (shiso/validators:not-blank "   ")))
  (assert-true (stringp (shiso/validators:not-blank (format nil "~C~%" #\Tab))))
  (assert-true (stringp (shiso/validators:not-blank (string (code-char #x3000))))
               "An ideographic space is blank"))

(define-test valid-email-rejects-trailing-newline ()
  (assert-true (stringp (shiso/validators:valid-email
                         (format nil "a@b.co~%")))))

(define-test not-blank-accepts-non-empty ()
  (assert-false (shiso/validators:not-blank "hello")
                "Non-empty string should pass"))

(define-test max-length-rejects-long-string ()
  (let ((v (shiso/validators:max-length 5)))
    (assert-true (stringp (funcall v "toolong"))
                 "String exceeding max should be rejected")))

(define-test max-length-accepts-short-string ()
  (let ((v (shiso/validators:max-length 5)))
    (assert-false (funcall v "ok")
                  "Short string should pass")))

(define-test max-length-accepts-exact-length ()
  (let ((v (shiso/validators:max-length 5)))
    (assert-false (funcall v "exact")
                  "String at exact limit should pass")))

(define-test min-length-rejects-short-string ()
  (let ((v (shiso/validators:min-length 3)))
    (assert-true (stringp (funcall v "ab"))
                 "Too-short string should be rejected")))

(define-test min-length-accepts-long-enough ()
  (let ((v (shiso/validators:min-length 3)))
    (assert-false (funcall v "abc")
                  "String at minimum should pass")))

(define-test min-value-rejects-too-small ()
  (let ((v (shiso/validators:min-value 10)))
    (assert-true (stringp (funcall v 5))
                 "Value below minimum should be rejected")))

(define-test min-value-accepts-at-minimum ()
  (let ((v (shiso/validators:min-value 10)))
    (assert-false (funcall v 10)
                  "Value at minimum should pass")))

(define-test max-value-rejects-too-large ()
  (let ((v (shiso/validators:max-value 100)))
    (assert-true (stringp (funcall v 101))
                 "Value above maximum should be rejected")))

(define-test max-value-accepts-at-maximum ()
  (let ((v (shiso/validators:max-value 100)))
    (assert-false (funcall v 100)
                  "Value at maximum should pass")))

(define-test valid-email-rejects-no-at ()
  (assert-true (stringp (shiso/validators:valid-email "notanemail"))
               "String without @ should be rejected"))

(define-test valid-email-accepts-valid ()
  (assert-false (shiso/validators:valid-email "user@example.com")
                "Valid email should pass"))

(define-test one-of-rejects-unknown ()
  (let ((v (shiso/validators:one-of '(:draft :published))))
    (assert-true (stringp (funcall v :archived))
                 "Value not in choices should be rejected")))

(define-test one-of-accepts-known ()
  (let ((v (shiso/validators:one-of '(:draft :published))))
    (assert-false (funcall v :draft)
                  "Value in choices should pass")))

(define-test matches-pattern-rejects-no-match ()
  (let ((v (shiso/validators:matches-pattern "^\\d+$")))
    (assert-true (stringp (funcall v "abc"))
                 "Non-matching string should be rejected")))

(define-test matches-pattern-accepts-match ()
  (let ((v (shiso/validators:matches-pattern "^\\d+$")))
    (assert-false (funcall v "123")
                  "Matching string should pass")))

(define-test resolve-validator-resolves-symbol ()
  (let ((fn (shiso/validators:resolve-validator 'shiso/validators:not-blank)))
    (assert-true (functionp fn)
                 "Symbol should resolve to a function")))

(define-test resolve-validator-resolves-factory-list ()
  (let ((fn (shiso/validators:resolve-validator '(shiso/validators:max-length 10))))
    (assert-true (functionp fn)
                 "Factory list should resolve to a function")
    (assert-false (funcall fn "short")
                  "Resolved validator should work")))

(define-test resolve-validator-passes-through-function ()
  (let* ((orig (lambda (v) (declare (ignore v)) nil))
         (fn (shiso/validators:resolve-validator orig)))
    (assert-true (eq orig fn)
                 "Function should pass through unchanged")))

(define-test run-validators-returns-empty-on-valid ()
  (let ((errors (shiso/validators:run-validators
                 '(shiso/validators:not-blank)
                 "hello")))
    (assert-false errors "No errors expected for valid input")))

(define-test run-validators-collects-all-errors ()
  (let ((errors (shiso/validators:run-validators
                 (list 'shiso/validators:not-blank
                       (list 'shiso/validators:min-length 10))
                 "")))
    (assert-eql 2 (length errors)
                "Both validators should fail on empty string")))

;;; ----------------------------------------------------------------------
;;; DEFINE-VALIDATOR.

(shiso:define-validator even-number (value)
  "Check that a number is even."
  :type number
  :message "Must be even."
  (evenp value))

(shiso:define-validator silent-check (value)
  (eq value :ok))

(defvar *setups* 0
  "How many times the :LET forms below have run.")

(shiso:define-validator preloaded-check (value)
  :let ((expected (progn (incf *setups*) "yes")))
  :message "Say yes."
  (equal value expected))

(defun call-preloaded-check ()
  ;; A direct call in the defining file must compile without warnings.
  (preloaded-check "yes"))

(shiso:define-validator divisible-by (value n)
  "Return a validator that checks a number is a multiple of N."
  :type integer
  :let ((divisor (progn (incf *setups*) n)))
  :message-id "test-divisible-by"
  :i18n-args (:n n)
  :message (format nil "Must be a multiple of ~D." n)
  (zerop (mod value divisor)))

(shiso:define-validator between (value low high)
  :type number
  :message-id "test-between"
  :i18n-args (:low low :high high)
  :message (format nil "Must be from ~D to ~D." low high)
  (<= low value high))

(shiso:define-validator starts-with (value prefix &key ignore-case)
  :type string
  :message "Wrong prefix."
  (let ((end (min (length value) (length prefix))))
    (if ignore-case
        (string-equal prefix value :end2 end)
        (string= prefix value :end2 end))))

(shiso:define-validator named-check (value)
  :type string
  :message-id "test-named-check"
  :i18n-args (:value value)
  :message "Not allowed."
  (string/= value "root"))

(defun my-plain-validator (value)
  (when (equal value "bad")
    "Plain default."))

(defun my-plain-factory (word)
  (lambda (value)
    (when (equal value word)
      "Taken.")))

(define-test zero-parameter-validator ()
  (assert-false (even-number 2))
  (assert-equal "Must be even." (even-number 3))
  (assert-false (even-number "three") ":TYPE passes other types")
  (assert-false (even-number nil))
  (assert-equal '("Must be even.") (val:run-validators '(even-number) 3)))

(define-test validator-without-type-or-message ()
  (assert-false (silent-check :ok))
  (assert-equal "Enter a valid value." (silent-check :no))
  (assert-equal "Enter a valid value." (silent-check nil)
                "Without :TYPE, NIL is checked too"))

(define-test zero-parameter-let-runs-once ()
  (let ((before *setups*))
    (assert-false (call-preloaded-check))
    (assert-equal "Say yes." (preloaded-check "no"))
    (assert-equal '("Custom.")
                  (val:run-validators '((preloaded-check :message "Custom."))
                                      "no"))
    (assert-eql before *setups*)))

(define-test parameterized-let-runs-once-per-factory-call ()
  (let* ((before *setups*)
         (validator (divisible-by 3)))
    (assert-eql (1+ before) *setups*)
    (assert-false (funcall validator 9))
    (assert-equal "Must be a multiple of 3." (funcall validator 10))
    (assert-false (funcall validator "ten"))
    (assert-eql (1+ before) *setups*)))

(define-test validators-with-two-and-keyword-parameters ()
  (assert-false (funcall (between 1 5) 3))
  (assert-equal "Must be from 1 to 5." (funcall (between 1 5) 9))
  (assert-equal "Out." (funcall (between 1 5 :message "Out.") 9))
  (assert-true (funcall (starts-with "post-") "POST-a"))
  (assert-false (funcall (starts-with "post-" :ignore-case t) "POST-a"))
  (assert-equal "Lower."
                (funcall (starts-with "post-" :message "Lower." :ignore-case nil)
                         "POST-a")))

(define-test message-overrides-on-designators ()
  (flet ((errors (designator value)
           (val:run-validators (list designator) value)))
    (assert-equal '("Too short.")
                  (errors '(val:min-length 8 :message "Too short.") "abc"))
    (assert-equal '("Lowercase only.")
                  (errors '(val:matches-pattern "^[a-z]+$" :message "Lowercase only.")
                          "ABC"))
    (assert-equal '("Work email required.")
                  (errors '(val:valid-email :message "Work email required.") "nope"))
    (assert-equal '("Overridden.")
                  (errors '(my-plain-validator :message "Overridden.") "bad"))
    (assert-false (errors '(val:valid-email :message "Work email required.")
                          "a@b.co"))
    (assert-false (errors '(my-plain-validator :message "Overridden.") "good"))
    (assert-equal '("Taken.") (errors '(my-plain-factory "root") "root")
                  "A plain factory is still called on its arguments")))

(define-test nil-message-keeps-the-default ()
  (flet ((errors (designator value)
           (val:run-validators (list designator) value)))
    (assert-equal '("Must be at least 8 characters.")
                  (errors '(val:min-length 8 :message nil) "abc"))
    (assert-equal '("Enter a valid email address.")
                  (errors '(val:valid-email :message nil) "nope"))
    (assert-equal '("Plain default.")
                  (errors '(my-plain-validator :message nil) "bad"))))

(define-test messages-are-translated ()
  (th:with-temp-dir (root :prefix "shiso-validators")
    (th:write-text-file
     (merge-pathnames "ja-JP/validators.ftl" root)
     "test-divisible-by = { $n }の倍数にしてください
test-between = { $low }から{ $high }まで
test-named-check = { $value }は使えません
custom-between = 範囲は{ $low }〜{ $high }
custom-named = { $value }は予約語です
custom-plain = 上書き
")
    (let ((i18n::*fluent* nil)
          (i18n:*locale* :en-us)
          (i18n:*default-locale* :en-us)
          (i18n:*fallback-locale* :en-us))
      (i18n:load-localisations :root root
                               :default-locale :en-us
                               :fallback-locale :en-us)
      (i18n:with-locale :ja-jp
        (flet ((errors (designator value)
                 (val:run-validators (list designator) value)))
          (assert-equal '("3の倍数にしてください") (errors '(divisible-by 3) 10))
          (assert-equal '("1から5まで") (errors '(between 1 5) 9))
          (assert-equal '("Literal.")
                        (errors '(between 1 5 :message "Literal.") 9))
          (assert-equal '("範囲は1〜5")
                        (errors '(between 1 5 :message "custom-between") 9))
          (assert-equal '("rootは使えません") (errors 'named-check "root"))
          (assert-equal '("rootは予約語です")
                        (errors '(named-check :message "custom-named") "root"))
          (assert-equal '("上書き")
                        (errors '(my-plain-validator :message "custom-plain") "bad"))
          (assert-equal '("no-such-message")
                        (errors '(val:valid-email :message "no-such-message") "x")))))))

(define-test define-validator-rejects-bad-syntax ()
  (dolist (form '((val:define-validator bad (value) :mesage "x" t)
                  (val:define-validator bad () t)
                  (val:define-validator bad (&key value) t)
                  (val:define-validator bad (value))
                  (val:define-validator bad (value) :message "x")
                  (val:define-validator bad (value) "Docstring." :type string)
                  (val:define-validator bad (value) :type)
                  (val:define-validator bad (value &optional n) t)
                  (val:define-validator bad (value &rest n) t)
                  (val:define-validator bad (value &key message) t)))
    (assert-error 'error (macroexpand-1 form))))

(define-test validator-value-type-reads-the-declared-type ()
  (assert-eq 'string (val:validator-value-type 'val:valid-email))
  (assert-eq 'number (val:validator-value-type '(val:min-value 1)))
  (assert-eq 'string (val:validator-value-type '(val:max-length 1 :message "x")))
  (assert-false (val:validator-value-type 'val:not-blank))
  (assert-false (val:validator-value-type 'my-plain-validator))
  (assert-false (val:validator-value-type 'no-such-validator))
  (assert-false (val:validator-value-type (val:max-length 1)))
  (th:with-stubbed-functions ((even-number #'my-plain-validator))
    (assert-false (val:validator-value-type 'even-number)
                  "A redefinition forgets the type"))
  (assert-eq 'number (val:validator-value-type 'even-number)))

(define-test value-limits-read-floats-as-written ()
  (assert-false (funcall (val:min-value 0.1) 1/10))
  (assert-false (funcall (val:max-value 9.99) 9.99d0))
  (assert-equal "Must be at most 9.99." (funcall (val:max-value 9.99) 10))
  (assert-equal "Must be at least 2.5." (funcall (val:min-value 5/2) 1))
  (assert-equal "Must be at least 5." (funcall (val:min-value 5) 1)))

(define-test value-limits-reach-fluent-as-written ()
  (th:with-temp-dir (root :prefix "shiso-validators")
    (th:write-text-file (merge-pathnames "ja-JP/validators.ftl" root)
                        "validators-max-value = { $n }以下にしてください
")
    (let ((i18n::*fluent* nil)
          (i18n:*locale* :en-us)
          (i18n:*default-locale* :en-us)
          (i18n:*fallback-locale* :en-us))
      (i18n:load-localisations :root root
                               :default-locale :en-us
                               :fallback-locale :en-us)
      (i18n:with-locale :ja-jp
        (assert-equal "9.99以下にしてください" (funcall (val:max-value 9.99) 10))
        (assert-equal "5以下にしてください" (funcall (val:max-value 5) 10))))))

