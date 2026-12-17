(defpackage #:shiso/changesets/changeset
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:inherit #:shiso/changesets/inherit)
                    (#:models #:shiso/models)
                    (#:val #:shiso/validators))
  (:export
   #:changeset
   #:define-changeset
   #:register-changeset
   #:changeset-defined-p
   #:cast
   #:make-model-changeset
   ;; State
   #:changeset-fields
   #:changeset-data
   #:changeset-submitted-p
   #:changeset-validated-p
   #:changeset-instance
   #:changeset-model-name
   #:find-changeset-field
   #:submitted-value
   #:stored-file-key
   #:clear-requested-p
   ;; Validation
   #:validate-changeset
   #:changeset-validp
   #:changeset-errors
   #:add-error
   #:field-errors
   #:non-field-errors
   #:cleaned-value))

(in-package #:shiso/changesets/changeset)

;;;; A changeset holds a set of fields, the submitted data, and what
;;;; validating the data found. It renders nothing: see context.lisp.

(defclass changeset ()
  ((fields     :initarg :fields     :reader changeset-fields)
   (data       :initarg :data       :reader changeset-data        :initform nil)
   (submittedp :initarg :submittedp :reader changeset-submitted-p :initform nil)
   (instance   :initarg :instance   :reader changeset-instance    :initform nil)
   (model-name :initarg :model-name :reader changeset-model-name  :initform nil)
   ;; The function of the definition's :CLEAN option, or NIL.
   (clean      :initarg :clean      :reader changeset-clean       :initform nil)
   (validatedp :accessor changeset-validated-p :initform nil)
   ;; Both are keyed by field name string, without regard to case.
   (errors     :accessor errors-table  :initform (make-hash-table :test 'equalp))
   (cleaned    :accessor cleaned-table :initform (make-hash-table :test 'equalp))))

;;; ----------------------------------------------------------------------
;;; Definitions.

(defstruct definition
  model
  fields
  exclude
  ;; A function of no arguments returning (name . options) lists. It runs
  ;; on each CAST, so choices and defaults stay current.
  specs
  ;; A function of the changeset, from :CLEAN, or NIL.
  clean)

(defvar *definitions* (make-hash-table :test 'eq)
  "Maps a changeset name to its definition.")

(defun register-changeset (name &key model fields exclude specs clean)
  "Record the definition of the changeset NAME. DEFINE-CHANGESET calls it."
  (setf (gethash name *definitions*)
        (make-definition :model model :fields fields :exclude exclude
                         :specs specs :clean clean))
  name)

(defun changeset-defined-p (name)
  "True when DEFINE-CHANGESET has defined a changeset called NAME."
  (and (symbolp name) (nth-value 1 (gethash name *definitions*))))

(defun validator-form (validator)
  "Code that evaluates to the validator designator VALIDATOR describes."
  (cond ((symbolp validator) `',validator)
        ((and (consp validator)
              (symbolp (first validator))
              (not (member (first validator) '(function lambda quote))))
         `(list ',(first validator) ,@(rest validator)))
        (t validator)))

(defun literal-choices-p (choices)
  "True when CHOICES is a list written out, such as (:a :b) or ((a . \"A\")),
rather than a form to evaluate, such as *CHOICES* or (FIND-CHOICES)."
  (and (consp choices)
       (let ((head (first choices)))
         (typecase head
           (keyword t)
           ;; A function or macro call, or QUOTE.
           (symbol nil)
           (cons (not (eq (first head) 'lambda)))
           (t t)))))

(defun choice-element-form (choice)
  "Code for one element of a written-out choices list. A value is quoted, so a
symbol needs no quote. A label is evaluated."
  (cond ((not (consp choice)) `',choice)
        ((null (cdr choice)) `',(first choice))
        (t (destructuring-bind (value . rest) choice
             ;; (value label), else (value . label). A dotted pair whose label
             ;; is a call reads as a longer list, so its CDR is the call.
             (let ((label (if (and (consp rest) (null (cdr rest)))
                              (first rest)
                              rest)))
               ;; (QUOTE X) is already quoted.
               `(cons ,(if (typep value '(cons (eql quote))) value `',value)
                      ,label))))))

(defun choices-form (choices)
  (if (literal-choices-p choices)
      `(list ,@(mapcar #'choice-element-form choices))
      choices))

(defun field-spec-form (spec)
  (destructuring-bind (name &rest options) (if (consp spec) spec (list spec))
    `(list ',name
           ,@(loop for (key value) on options by #'cddr
                   collect key
                   collect (case key
                             (:choices (choices-form value))
                             (:validators
                              (if (and (consp value) (not (eq (first value) 'quote)))
                                  `(list ,@(mapcar #'validator-form value))
                                  value))
                             (t value))))))

(defmacro define-changeset (name field-specs &body options)
  "Define the changeset NAME: the fields to accept and how to validate them.

Each element of FIELD-SPECS is (field-name . field-options). The options are:
  :type       :string (the default), :text, :email, :integer, :decimal,
              :boolean, :choice, :foreign-key, :date, :datetime, :file, or a
              type of your own
  :foreign-key  the model that a :foreign-key field points to, such as
              \"author\"
  :requiredp  true by default, except for :boolean
  :max-length, :validators, :widget
  :choices    a written-out list, such as (:admin :editor) or
              ((admin . \"Admin\")), whose values need no quote; or a form to
              evaluate, such as *CHOICES*. A list that starts with a symbol
              that is not a keyword is a form.
  :label, :label-id, :help-text, :help-id
  :default    shown before anything is submitted (also :initial)
  :virtual    never saved to the model

OPTIONS are:
  (:model name &key fields exclude)
      Take fields from a DEFINE-MODEL definition. A FIELD-SPECS entry with a
      model field's name overrides it; any other name adds a virtual field.
  (:clean (changeset) body...)
      Check fields against each other. Report problems with ADD-ERROR.

Create a changeset with CAST, then check it with VALIDATE-CHANGESET. CAST
signals VALIDATOR-CONTRADICTION for validators that cannot work."
  (let ((model nil) (model-fields nil) (exclude nil) (clean nil))
    (dolist (option options)
      (case (first option)
        (:model (destructuring-bind (model-name &key fields ((:exclude excluded)))
                    (rest option)
                  (setf model model-name
                        model-fields fields
                        exclude excluded)))
        (:clean (setf clean (rest option)))
        (t (error "Unknown DEFINE-CHANGESET option ~S in ~S." option name))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defclass ,name (changeset) ()))
       (register-changeset ',name
                           :model ',model
                           :fields ',model-fields
                           :exclude ',exclude
                           :specs (lambda ()
                                    (list ,@(mapcar #'field-spec-form field-specs)))
                           ;; Stored, not a method, so that defining NAME
                           ;; again without :CLEAN removes the old one.
                           :clean ,(when clean
                                     (destructuring-bind ((variable) &body body) clean
                                       `(lambda (,variable)
                                          (declare (ignorable ,variable))
                                          ,@body))))
       ',name)))

;;; ----------------------------------------------------------------------
;;; Constructors.

(defun normalize-data (data)
  "Return DATA, an alist with string or symbol keys, keyed by strings."
  (mapcar (lambda (pair) (cons (string-downcase (string (car pair))) (cdr pair)))
          data))

(defun cast (name &key (data nil submittedp) instance)
  "Make a changeset of the kind DEFINE-CHANGESET named NAME.

Leave out :DATA to show an empty or prefilled form. Pass the submitted
parameters as :DATA, even when there are none, to validate them. INSTANCE is
the model record to prefill from and, with SAVE-CHANGESET, to update."
  (let* ((definition (or (gethash name *definitions*)
                         (error "No changeset named ~S. Define it with ~
DEFINE-CHANGESET." name)))
         (model (definition-model definition))
         (specs (funcall (definition-specs definition))))
    (make-instance name
                   :fields (if model
                               (inherit:model-changeset-fields
                                model
                                :fields (definition-fields definition)
                                :exclude (definition-exclude definition)
                                :specs specs
                                :changeset name)
                               (mapcar (lambda (spec)
                                         (fields:check-field
                                          (apply #'fields:make-changeset-field spec)
                                          (list (first spec) "changeset" name)))
                                       specs))
                   :model-name (and model (models:get-model-name model))
                   :clean (definition-clean definition)
                   :instance instance
                   :data (normalize-data data)
                   :submittedp submittedp)))

(defun make-model-changeset (model-name &key fields exclude (data nil submittedp)
                                             instance)
  "Make a changeset from the model MODEL-NAME, known only at run time.
FIELDS, EXCLUDE, DATA and INSTANCE are as for DEFINE-CHANGESET and CAST."
  (let ((name (or (models:get-model-name model-name)
                  (error "No model named ~A is registered." model-name))))
    (make-instance 'changeset
                   :fields (inherit:model-changeset-fields
                            name :fields fields :exclude exclude)
                   :model-name name
                   :instance instance
                   :data (normalize-data data)
                   :submittedp submittedp)))

;;; ----------------------------------------------------------------------
;;; Accessors.

(defun find-changeset-field (changeset designator)
  "The field of CHANGESET that DESIGNATOR, a field, symbol or string, names."
  (if (typep designator 'fields:changeset-field)
      designator
      (find (string designator) (changeset-fields changeset)
            :key (lambda (f) (symbol-name (fields:changeset-field-name f)))
            :test #'string-equal)))

(defun submitted-value (changeset field)
  "The submitted, uncast value of FIELD, or NIL."
  (cdr (assoc (symbol-name (fields:changeset-field-name field))
              (changeset-data changeset)
              :test #'string-equal)))

(defconstant +form-level+ :__all__)

(defun error-key (changeset designator)
  "The key errors for DESIGNATOR are stored under. NIL and :__ALL__ name
the changeset as a whole."
  (cond ((or (null designator) (eq designator +form-level+))
         (symbol-name +form-level+))
        (t (let ((field (find-changeset-field changeset designator)))
             (unless field
               (error "No field named ~A in ~S." designator changeset))
             (symbol-name (fields:changeset-field-name field))))))

(defun add-error (changeset field message)
  "Record the error MESSAGE against FIELD, or against CHANGESET as a whole
when FIELD is NIL. The changeset is then invalid."
  (let ((key (error-key changeset field)))
    (setf (gethash key (errors-table changeset))
          (append (gethash key (errors-table changeset)) (list message))))
  message)

(defun field-errors (changeset name)
  "The error strings for the field NAME, or NIL."
  (values (gethash (string name) (errors-table changeset))))

(defun non-field-errors (changeset)
  "The error strings that belong to no single field."
  (values (gethash (symbol-name +form-level+) (errors-table changeset))))

(defun changeset-errors (changeset)
  "All errors, as an alist of (field-name . messages) in field order.
Errors for the changeset as a whole come last, under :__ALL__."
  (let ((all (loop for field in (changeset-fields changeset)
                   for name = (fields:changeset-field-name field)
                   for errors = (field-errors changeset name)
                   when errors collect (cons name errors))))
    (if (non-field-errors changeset)
        (append all (list (cons +form-level+ (non-field-errors changeset))))
        all)))

(defun cleaned-value (changeset name)
  "The cast and validated value of NAME, a symbol or string. The second
value is true when there is one: a field with errors has none."
  (gethash (string name) (cleaned-table changeset)))

(defun (setf cleaned-value) (value changeset name)
  "Set a cleaned value, such as a record that :CLEAN looked up.
SAVE-CHANGESET saves only the changeset's own model fields."
  (setf (gethash (string name) (cleaned-table changeset)) value))

(defun changeset-validp (changeset)
  "True when CHANGESET has been validated and has no errors."
  (and (changeset-validated-p changeset)
       (zerop (hash-table-count (errors-table changeset)))))

;;; ----------------------------------------------------------------------
;;; Validation.

(defun stored-file-key (changeset field)
  "The storage key that the record being edited holds for the :FILE FIELD, or
NIL."
  (let ((instance (changeset-instance changeset))
        (slot (fields:changeset-field-model-slot field)))
    (when (and instance slot (slot-boundp instance slot))
      (let ((key (slot-value instance slot)))
        (and (stringp key) (plusp (length key)) key)))))

(defun clear-requested-p (changeset field)
  "True when the form asks to remove the file of FIELD: its NAME-clear
checkbox is ticked."
  (let ((value (cdr (assoc (format nil "~A-clear" (symbol-name (fields:changeset-field-name field)))
                           (changeset-data changeset)
                           :test #'string-equal))))
    (and (stringp value)
         (not (member value '("" "false" "0" "off" "no") :test #'string-equal))
         t)))

(defun settle-blank-file (changeset field name)
  "For a :FILE FIELD that got no new file, decide what the form means. Return
true when that is settled: the stored file stays, or it is cleared. Return NIL
for the ordinary rules of a blank field, which reject it when it is required.

A cleared file is the cleaned value :CLEAR. A required field is never cleared:
a form cannot take away the file it needs."
  (cond ((clear-requested-p changeset field)
         (unless (fields:changeset-field-requiredp field)
           (setf (cleaned-value changeset name) :clear)
           t))
        ((stored-file-key changeset field) t)))

(defun validate-field (changeset field)
  "Cast and check one field, filing its value or its errors."
  (let ((name (symbol-name (fields:changeset-field-name field))))
    (handler-case (fields:cast-value field (submitted-value changeset field))
      (fields:invalid-value-error (e)
        (add-error changeset field (fields:invalid-value-message e)))
      (:no-error (value)
        (when (and (eq (fields:changeset-field-type field) :file)
                   (fields:blank-value-p value)
                   (settle-blank-file changeset field name))
          (return-from validate-field))
        (let ((errors (cond
                        ((not (fields:blank-value-p value))
                         (val:run-validators (fields:field-validator-list field)
                                             value))
                        ;; A blank field runs no validators, apart from
                        ;; NOT-BLANK on a required one. A declared use of it
                        ;; may carry its own :MESSAGE.
                        ((fields:changeset-field-requiredp field)
                         (val:run-validators
                          (list (or (find 'val:not-blank
                                          (fields:changeset-field-validators field)
                                          :key #'fields:validator-name)
                                    'val:not-blank))
                          nil)))))
          (if errors
              (dolist (message errors)
                (add-error changeset field message))
              (setf (cleaned-value changeset name) value)))))))

(defgeneric validate-changeset (changeset)
  (:documentation "Validate CHANGESET, and return true when it has no errors.

Each field is cast and checked first. Then the :CLEAN body of the changeset's
definition runs, and then the methods for its class. A method of your own
compares fields and calls ADD-ERROR; its return value is ignored."))

(defmethod validate-changeset :around ((changeset changeset))
  (clrhash (errors-table changeset))
  (clrhash (cleaned-table changeset))
  (setf (changeset-validated-p changeset) nil)
  (dolist (field (changeset-fields changeset))
    (validate-field changeset field))
  (let ((clean (changeset-clean changeset)))
    (when clean
      (funcall clean changeset)))
  (call-next-method)
  (setf (changeset-validated-p changeset) t)
  (changeset-validp changeset))

(defmethod validate-changeset ((changeset changeset))
  nil)
