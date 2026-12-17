(defpackage #:shiso/models/registry
  (:use #:cl)
  (:local-nicknames (#:meta #:shiso/models/metadata)
                    (#:internal #:shiso/internal)
                    (#:val #:shiso/validators))
  (:export
   ;; Registry
   #:*model-registry*
   #:register-model
   ;; Column types
   #:nullable-col-type-p
   #:unwrap-col-type
   #:column-value-type
   #:column-length
   ;; Introspection -- model level
   #:model-fields
   #:model-field
   #:model-class
   #:model-purges
   #:all-models
   ;; Introspection -- field level (convenience wrappers)
   #:field-name
   #:field-col-type
   #:field-verbose-name
   #:field-help-text
   #:field-validators
   #:field-choices
   #:field-blankp
   #:field-editablep
   #:field-widget
   #:field-foreign-key
   #:field-upload-to
   #:get-model-name
   ;; Display
   #:record-label))

(in-package #:shiso/models/registry)

(defparameter *model-registry* (make-hash-table :test 'eq)
  "Maps model name symbols to model-metadata structs.")

(defparameter *model-name-index* (make-hash-table :test 'equal)
  "Maps model name strings (upcased) to model name symbols.  Lets the admin
and other string-driven callers (e.g. URL segments) find a model without
knowing which package its name symbol lives in.")

;;; ----------------------------------------------------------------------
;;; Column types.

(defun nullable-col-type-p (col-type)
  (and (consp col-type)
       (eq (first col-type) 'or)
       (member :null (rest col-type))
       t))

(defun unwrap-col-type (col-type)
  "COL-TYPE without its (or ... :null) wrapper."
  (if (nullable-col-type-p col-type)
      (find-if-not (lambda (x) (eq x :null)) (rest col-type))
      col-type))

(defun column-value-type (col-type)
  "The Lisp type of the values that a COL-TYPE column holds, or NIL when
Shiso does not know the column type."
  (let* ((inner (unwrap-col-type col-type))
         (name (if (consp inner) (first inner) inner)))
    (case name
      ((:varchar :text) 'string)
      ((:integer :int :bigint :smallint :serial :bigserial) 'integer)
      ((:numeric :decimal :float :double :double-precision :real) 'rational)
      (:boolean 'boolean)
      ((:date :timestamp :timestamptz :datetime) 'local-time:timestamp))))

(defun column-length (col-type)
  "The N of a (:varchar N) column, or NIL."
  (let ((inner (unwrap-col-type col-type)))
    (and (consp inner)
         (eq (first inner) :varchar)
         (integerp (second inner))
         (second inner))))

;;; ----------------------------------------------------------------------
;;; Registry.

(defun model-value-type (field)
  "The Lisp type that the validators of the model FIELD check, or NIL."
  (case (meta:slot-metadata-widget field)
    (:email 'string)
    ;; The form gives an uploaded file. The column keeps its storage key.
    (:file 'shiso/uploads/upload:uploaded-file)
    ((nil :textarea :checkbox :url :password :hidden :number :date
      :datetime-local :text-input :select)
     (column-value-type (meta:slot-metadata-col-type field)))
    ;; A widget of your own may give the field another type in a changeset.
    (t nil)))

(defun check-model-field (model field)
  "Signal VALIDATOR-CONTRADICTION when the validators of FIELD cannot work."
  (let ((validators (meta:slot-metadata-validators field))
        (place (list (meta:slot-metadata-name field) "model" model)))
    (unless (meta:slot-metadata-choices field)
      (val:check-value-type place validators (model-value-type field)))
    ;; The column of a :FILE field holds a storage key, not what a user types.
    (unless (eq (meta:slot-metadata-widget field) :file)
      (val:check-column-length
       place validators (column-length (meta:slot-metadata-col-type field))))
    (val:check-bounds place validators)))

(defun register-model (name class fields &key purges)
  "Register a model's metadata.  Called by the define-model expansion.
Model names must be unique across packages: registering a different symbol
with the same name signals a continuable error. Validators that contradict
their field signal VALIDATOR-CONTRADICTION. PURGES is the list of CDN cache
tags to purge when a record changes."
  ;; Before anything is stored, so a rejected model is not half registered.
  (dolist (field fields)
    (check-model-field name field))
  (let ((existing (gethash (symbol-name name) *model-name-index*)))
    (when (and existing
               (not (eq existing name))
               (nth-value 1 (gethash existing *model-registry*)))
      (cerror "Replace the existing model."
              "Cannot register model ~S: a model named ~A is already ~
               registered as ~S.  Model names must be unique across packages."
              name (symbol-name name) existing)))
  (setf (gethash (symbol-name name) *model-name-index*) name)
  (setf (gethash name *model-registry*)
        (meta:make-model-metadata :class class :fields fields :purges purges)))

(defun resolve-model-name (name)
  "Resolve NAME (symbol or string) to the canonical registered name symbol.
A symbol that is itself a registry key is returned as-is; otherwise the
name is looked up by string in the name index.  Returns NIL if no model
with that name is registered."
  (let ((key (etypecase name
               (string (string-upcase name))
               (symbol (if (nth-value 1 (gethash name *model-registry*))
                           (return-from resolve-model-name name)
                           (symbol-name name))))))
    (let ((found (gethash key *model-name-index*)))
      (when (and found (nth-value 1 (gethash found *model-registry*)))
        found))))

(defun get-model-name (model-name-str)
  (resolve-model-name model-name-str))

(defun model-fields (model-name)
  "Return the list of slot-metadata for MODEL-NAME, in declaration order."
  (let ((metadata (gethash (resolve-model-name model-name) *model-registry*)))
    (when metadata (meta:model-metadata-fields metadata))))

(defun model-field (model-name slot-name)
  "Return a single slot-metadata by name, or NIL."
  (find slot-name (model-fields model-name)
        :key #'meta:slot-metadata-name
        :test (lambda (a b) (string= (symbol-name a) (symbol-name b)))))

(defun model-class (model-name)
  "Return the CLOS class for MODEL-NAME."
  (let ((metadata (gethash (resolve-model-name model-name) *model-registry*)))
    (when metadata (meta:model-metadata-class metadata))))

(defun model-purges (model-name)
  "The CDN cache tags that MODEL-NAME's :PURGES option lists, or NIL."
  (let ((metadata (gethash (resolve-model-name model-name) *model-registry*)))
    (when metadata (meta:model-metadata-purges metadata))))

(defun all-models ()
  "Return a list of all registered model name symbols."
  (loop :for name :being :the :hash-keys :of *model-registry* :collect name))

(defun field-verbose-name (f)
  "Return the verbose name, or auto-derive one from the slot name."
  (or (meta:slot-metadata-verbose-name f)
      (internal:humanize-symbol (meta:slot-metadata-name f))))

(macrolet ((define-field-readers (&body readers)
             `(progn
                ,@(loop for (name accessor . documentation) in readers
                        collect `(defun ,name (f)
                                   ,@documentation
                                   (,accessor f))))))
  (define-field-readers
    (field-name meta:slot-metadata-name)
    (field-col-type meta:slot-metadata-col-type)
    (field-help-text meta:slot-metadata-help-text)
    (field-validators meta:slot-metadata-validators)
    (field-choices meta:slot-metadata-choices)
    (field-blankp meta:slot-metadata-blankp)
    (field-editablep meta:slot-metadata-editablep)
    (field-widget meta:slot-metadata-widget)
    (field-foreign-key meta:slot-metadata-foreign-key
     "Return the target-model name string for an FK column, or NIL.")
    (field-upload-to meta:slot-metadata-upload-to
     "Return the key prefix of a :file field, or NIL.")))

;;; ----------------------------------------------------------------------
;;; Display labels.

(defgeneric record-label (object)
  (:documentation "A short, human-readable name for the model record OBJECT.
Shiso shows it wherever a record stands for itself: in the options of a
foreign-key <select>, and in the admin. Define a method on your model class
to choose another label."))

(defun label-field-p (field)
  "True when the model FIELD can name a record: a text column that a user
edits, other than a password, a file, a hidden value or a reference."
  (and (meta:slot-metadata-editablep field)
       (not (meta:slot-metadata-foreign-key field))
       (not (meta:slot-metadata-choices field))
       (not (member (meta:slot-metadata-widget field) '(:password :file :hidden)))
       (eq (column-value-type (meta:slot-metadata-col-type field)) 'string)))

(defmethod record-label (object)
  "The first non-empty text value among the editable text fields of the
model, else \"Model #id\". An object that is not a registered model's record
gives its printed form."
  (let* ((class (class-of object))
         (name (class-name class))
         (fields (and name (symbolp name) (model-fields name))))
    (if (null (resolve-model-name name))
        (princ-to-string object)
        (or (loop :for field :in fields
                  :for slot := (meta:slot-metadata-name field)
                  :when (and (label-field-p field)
                             (slot-boundp object slot)
                             (let ((value (slot-value object slot)))
                               (and (stringp value)
                                    (plusp (length (string-trim " " value))))))
                    :return (slot-value object slot))
            (format nil "~A #~A" (string-capitalize (symbol-name name))
                    (or (ignore-errors (mito:object-id object)) "?"))))))
