(defpackage #:shiso/validators
  (:use #:cl)
  (:local-nicknames (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal))
  (:export
   ;; Resolver and runner
   #:resolve-validator
   #:run-validators
   ;; Defining validators
   #:define-validator
   #:validator-value-type
   ;; Contradictions, for DEFINE-MODEL and changesets
   #:validator-contradiction
   #:check-value-type
   #:check-column-length
   #:check-bounds
   #:register-bounds
   ;; Built-in validators
   #:not-blank
   #:max-length
   #:min-length
   #:min-value
   #:max-value
   #:matches-pattern
   #:valid-email
   #:one-of))

(in-package #:shiso/validators)

;;; ----------------------------------------------------------------------
;;; Messages.

(defun translate-message (id arguments default)
  (apply #'i18n:translate id (append arguments (list :default default))))

(defun custom-message (message arguments)
  "Return MESSAGE, translated when it is a Fluent message id."
  (if (i18n:fluent-id-p message)
      (translate-message message arguments message)
      message))

(defun generic-message ()
  (i18n:translate "validators-invalid-value" :default "Enter a valid value."))

(defun failure-message (override id arguments default)
  "The error string of a failed validator. OVERRIDE is the :MESSAGE of this
use; ID and DEFAULT are the :MESSAGE-ID and :MESSAGE of the definition."
  (cond (override (custom-message override arguments))
        (id (translate-message id arguments (or default (generic-message))))
        (default (custom-message default arguments))
        (t (generic-message))))

;;; ----------------------------------------------------------------------
;;; Resolving and running.

(defstruct (validator-info
            (:constructor make-validator-info
                (function factoryp value-type arguments)))
  "What DEFINE-VALIDATOR recorded about a name."
  function
  factoryp
  ;; The :TYPE of the definition, or NIL.
  value-type
  ;; A function of the value that returns the Fluent arguments, or NIL.
  arguments)

(defvar *validators* (make-hash-table :test 'eq)
  "Maps each name that DEFINE-VALIDATOR defined to its VALIDATOR-INFO.")

(defun register-validator (name factoryp value-type &optional arguments)
  (setf (gethash name *validators*)
        (make-validator-info (fdefinition name) factoryp value-type arguments)))

(defun find-definition (name)
  "The VALIDATOR-INFO for NAME, unless something else has redefined it."
  (let ((info (gethash name *validators*)))
    (and info
         (fboundp name)
         (eq (validator-info-function info) (fdefinition name))
         info)))

(defun factory-p (name)
  (let ((info (find-definition name)))
    (and info (validator-info-factoryp info))))

(defun validator-value-type (designator)
  "The :TYPE that DEFINE-VALIDATOR declared for DESIGNATOR, a validator
designator. NIL for an untyped validator, a plain function or a lambda."
  (let* ((name (if (consp designator) (first designator) designator))
         (info (and (symbolp name) (find-definition name))))
    (and info (validator-info-value-type info))))

(defun override-message (name message)
  "The one-argument validator NAME, reporting MESSAGE when it fails."
  (let ((function (fdefinition name))
        (arguments (let ((info (find-definition name)))
                     (or (and info (validator-info-arguments info))
                         (constantly nil)))))
    (if message
        (lambda (value)
          (when (funcall function value)
            (custom-message message (funcall arguments value))))
        function)))

(defun resolve-validator (designator)
  "Turn a validator designator into a callable function.

DESIGNATOR is a function, the name of a one-argument validator, or a list.
(NAME :MESSAGE STRING) replaces the message of the one-argument validator
NAME. Any other list (NAME ARG...) calls the factory NAME on the arguments."
  (etypecase designator
    (function designator)
    (symbol (fdefinition designator))
    (list (destructuring-bind (name &rest args) designator
            (if (and (eq (first args) :message)
                     (= (length args) 2)
                     (not (factory-p name)))
                (override-message name (second args))
                (apply (fdefinition name) args))))))

(defun run-validators (validators value)
  "Run all VALIDATORS on VALUE, return list of error message strings.
VALIDATORS is a list of validator designators."
  (loop for v in validators
        for fn = (resolve-validator v)
        for error = (funcall fn value)
        when error collect error))

;;; ----------------------------------------------------------------------
;;; Contradictions. A field whose validators contradict it or each other is a
;;; mistake in the code, so it signals an error where the field is built.

(define-condition validator-contradiction (error)
  ((place :initarg :place :reader contradiction-place)
   (problem :initarg :problem :reader contradiction-problem))
  ;; PLACE is (field kind owner), such as (TITLE "model" NOTE).
  (:report (lambda (condition stream)
             (destructuring-bind (field kind owner)
                 (contradiction-place condition)
               (format stream "Field ~(~A~) of ~A ~(~A~): ~A"
                       field kind owner (contradiction-problem condition))))))

(defun contradiction (place control &rest arguments)
  (error 'validator-contradiction
         :place place
         :problem (apply #'format nil control arguments)))

(defun describe-validator (designator)
  "DESIGNATOR as a person writes it, without its :MESSAGE."
  (if (consp designator)
      (destructuring-bind (name &rest arguments) designator
        (format nil (if (keywordp name) ":~(~A~)~{ ~S~}" "(~(~A~)~{ ~S~})")
                name (subseq arguments 0 (position :message arguments))))
      (format nil "~(~A~)" designator)))

(defun limit-of (designator names)
  "The limit of DESIGNATOR when it is a use of one of NAMES, else NIL.
:MAX-LENGTH stands for the field option of that name."
  (and (consp designator)
       (member (first designator) names)
       (realp (second designator))
       (second designator)))

(defun strictest (validators names stricterp)
  "The first of VALIDATORS among NAMES that has the strictest limit."
  (let ((found nil))
    (dolist (validator validators found)
      (let ((limit (limit-of validator names)))
        (when (and limit
                   (or (null found) (funcall stricterp limit (second found))))
          (setf found validator))))))

(defun disjoint-types-p (type other)
  "True only when no value can be of both TYPE and OTHER."
  ;; A type that SUBTYPEP cannot read is unknown, not a contradiction.
  (handler-case
      (multiple-value-bind (disjoint known)
          (subtypep `(and ,type ,other) nil)
        (and disjoint known))
    (error () nil)))

(defun check-value-type (place validators value-type)
  "Signal VALIDATOR-CONTRADICTION when one of VALIDATORS can never check a
value of VALUE-TYPE. A NIL VALUE-TYPE is unknown."
  (when value-type
    (dolist (validator validators)
      (let ((wanted (validator-value-type validator)))
        (when (and wanted (disjoint-types-p value-type wanted))
          (contradiction place "~A checks only values of type ~(~S~), and ~
the field holds ~(~S~) values."
                         (describe-validator validator) wanted value-type))))))

(defun check-column-length (place validators length)
  "Signal VALIDATOR-CONTRADICTION when a length limit in VALIDATORS is over
LENGTH, the size of the column. A NIL LENGTH is unlimited."
  (when length
    (dolist (validator validators)
      (let ((limit (limit-of validator '(min-length max-length :max-length))))
        (when (and limit (> limit length))
          (contradiction place "~A is over the column's limit of ~D characters."
                         (describe-validator validator) length))))))

(defun within-p (low high)
  "True when the number LOW is not over HIGH, reading floats as written."
  (not (> (internal:exact-number low) (internal:exact-number high))))

(defvar *bounds*
  (list (list '(min-length) '(max-length :max-length))
        (list '(min-value) '(max-value)))
  "Each element is (MINIMUMS MAXIMUMS): the names of validators that set a
lower limit, and of those that set an upper limit on the same thing.")

(defun register-bounds (minimums maximums)
  "Have CHECK-BOUNDS compare the validators named in MINIMUMS with those named
in MAXIMUMS, as it does MIN-LENGTH and MAX-LENGTH. For validators defined after
this file loads, such as the file size limits."
  (pushnew (list minimums maximums) *bounds* :test #'equal)
  (list minimums maximums))

(defun check-bounds (place validators)
  "Signal VALIDATOR-CONTRADICTION when a minimum in VALIDATORS is over a
maximum."
  (loop for (minimums maximums) in *bounds*
        for low = (strictest validators minimums #'>)
        for high = (strictest validators maximums #'<)
        when (and low high (not (within-p (second low) (second high))))
          do (contradiction place "no value satisfies both ~A and ~A."
                            (describe-validator low) (describe-validator high))))

;;; ----------------------------------------------------------------------
;;; DEFINE-VALIDATOR.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun parse-validator-body (name forms)
    "Split FORMS into a docstring, a plist of options and the body."
    (let ((docstring (when (and (stringp (first forms)) (rest forms))
                       (pop forms)))
          (options '()))
      (loop while (keywordp (first forms))
            do (let ((key (pop forms)))
                 (unless (member key '(:type :let :message-id :i18n-args :message))
                   (error "Unknown DEFINE-VALIDATOR option ~S in ~S." key name))
                 (unless forms
                   (error "The option ~S of ~S has no value." key name))
                 (setf options (append options (list key (pop forms))))))
      (unless forms
        (error "DEFINE-VALIDATOR ~S has no body." name))
      (values docstring options forms)))

  (defun keyword-parameters (params)
    "The keywords that the &KEY section of the lambda list PARAMS accepts."
    (loop for spec in (rest (member '&key params))
          until (member spec lambda-list-keywords)
          collect (let ((var (if (consp spec) (first spec) spec)))
                    (if (consp var)
                        (first var)
                        (intern (symbol-name var) :keyword)))))

  (defun factory-lambda-list (name params message)
    "PARAMS with a :MESSAGE keyword parameter, bound to MESSAGE, added."
    ;; After optional or rest arguments, :MESSAGE would be ambiguous.
    (when (or (member '&optional params)
              (and (member '&rest params) (not (member '&key params))))
      (error "DEFINE-VALIDATOR ~S: use &KEY instead of &OPTIONAL or &REST." name))
    (when (member :message (keyword-parameters params))
      (error "DEFINE-VALIDATOR ~S adds the :MESSAGE parameter itself." name))
    (let ((entry `((:message ,message)))
          (key (position '&key params)))
      (if key
          (append (subseq params 0 (1+ key)) (list entry) (nthcdr (1+ key) params))
          (let ((aux (or (position '&aux params) (length params))))
            (append (subseq params 0 aux) (list '&key entry) (nthcdr aux params)))))))

(defmacro define-validator (name (&rest lambda-list) &body forms)
  "Define the validator NAME.

  (define-validator name (value &rest params)
    [docstring]
    [:type type-specifier]
    [:let ((variable form) ...)]
    [:message-id fluent-id]
    [:i18n-args (:key form ...)]
    [:message message-form]
    body...)

The value is valid when BODY returns true. With no parameters after VALUE,
NAME is a function of the value that returns NIL or an error string. With
parameters, NAME is a factory that takes them, and :MESSAGE, and returns such
a function.

:TYPE    check only values of this type; others pass. A field that can
         never hold one is an error.
:LET     bindings made once: when NAME is defined, or for a factory, on each
         call of the factory
:MESSAGE-ID  the Fluent id of the error
:I18N-ARGS   the Fluent arguments, evaluated when the check fails
:MESSAGE     the error when no catalog has one

A use of the validator can replace the message with its own :MESSAGE."
  (unless (and lambda-list
               (symbolp (first lambda-list))
               (not (member (first lambda-list) lambda-list-keywords)))
    (error "DEFINE-VALIDATOR ~S needs a parameter for the value, as in (value)."
           name))
  (multiple-value-bind (docstring options body) (parse-validator-body name forms)
    (destructuring-bind (&key type ((:let bindings)) message-id i18n-args message)
        options
      (let* ((value (first lambda-list))
             (params (rest lambda-list))
             (override (gensym "MESSAGE"))
             (failed `(not (locally ,@body)))
             (test (if type `(and (typep ,value ',type) ,failed) failed)))
        (flet ((check (override)
                 `((declare (ignorable ,value))
                   (when ,test
                     (failure-message ,override ,message-id
                                      (list ,@i18n-args) ,message)))))
          (if params
              `(progn
                 (defun ,name ,(factory-lambda-list name params override)
                   ,@(when docstring (list docstring))
                   (let ,bindings
                     (lambda (,value) ,@(check override))))
                 (register-validator ',name t ',type)
                 ',name)
              (let ((definitions
                      `((defun ,name (,value)
                          ,@(when docstring (list docstring))
                          ,@(check nil))
                        (register-validator ',name nil ',type
                                            (lambda (,value)
                                              (declare (ignorable ,value))
                                              (list ,@i18n-args))))))
                `(progn
                   ,@(if bindings
                         ;; A DEFUN inside LET is unknown to the compiler
                         ;; until it loads.
                         `((declaim (ftype function ,name))
                           (let ,bindings ,@definitions))
                         definitions)
                   ',name))))))))

;;; ----------------------------------------------------------------------
;;; Built-in validators.

(defparameter *blank-characters*
  (list #\Space #\Tab #\Newline #\Return #\Linefeed #\Page
        (code-char #xA0) (code-char #x3000))
  "Characters that leave a string blank, including the no-break and
ideographic spaces.")

(define-validator not-blank (value)
  "Validate that VALUE is not NIL, empty or only whitespace."
  :message-id "validators-not-blank"
  :message "This field is required."
  (not (or (null value)
           (and (stringp value)
                (string= "" (string-trim *blank-characters* value))))))

(define-validator max-length (value n)
  "Return a validator that checks string length <= N."
  :type string
  :message-id "validators-max-length"
  :i18n-args (:n n)
  :message (format nil "Must be ~D characters or fewer." n)
  (<= (length value) n))

(define-validator min-length (value n)
  "Return a validator that checks string length >= N."
  :type string
  :message-id "validators-min-length"
  :i18n-args (:n n)
  :message (format nil "Must be at least ~D characters." n)
  (>= (length value) n))

(defun limit-argument (limit)
  "LIMIT as a Fluent argument. Fluent prints a number as Lisp does, so a
fraction goes as text."
  (if (integerp limit) limit (internal:format-decimal limit)))

(define-validator min-value (value n)
  "Return a validator that checks numeric value >= N."
  :type number
  :message-id "validators-min-value"
  :i18n-args (:n (limit-argument n))
  :message (format nil "Must be at least ~A." (internal:format-decimal n))
  (within-p n value))

(define-validator max-value (value n)
  "Return a validator that checks numeric value <= N."
  :type number
  :message-id "validators-max-value"
  :i18n-args (:n (limit-argument n))
  :message (format nil "Must be at most ~A." (internal:format-decimal n))
  (within-p value n))

(define-validator matches-pattern (value regex)
  "Return a validator that checks a string matches REGEX (CL-PPCRE)."
  :type string
  :let ((scanner (cl-ppcre:create-scanner regex)))
  :message-id "validators-matches-pattern"
  :message "Does not match the expected pattern."
  (cl-ppcre:scan scanner value))

(define-validator valid-email (value)
  "Basic email format validation."
  :type string
  :let ((scanner (cl-ppcre:create-scanner "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+\\z")))
  :message-id "validators-valid-email"
  :message "Enter a valid email address."
  (cl-ppcre:scan scanner value))

(define-validator one-of (value choices)
  "Return a validator that checks value is a member of CHOICES."
  :message-id "validators-one-of"
  :i18n-args (:choices (format nil "~{~A~^, ~}" choices))
  :message (format nil "Must be one of: ~{~A~^, ~}." choices)
  (member value choices :test #'equal))
