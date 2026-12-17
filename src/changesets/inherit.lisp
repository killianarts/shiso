(defpackage #:shiso/changesets/inherit
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:models #:shiso/models)
                    (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal))
  (:export
   #:model-changeset-fields))

(in-package #:shiso/changesets/inherit)

;;;; Changeset fields from DEFINE-MODEL metadata.

(defun col-type-field-type (col-type)
  "The changeset field type for the Mito COL-TYPE."
  (let* ((inner (models:unwrap-col-type col-type))
         (name (if (consp inner) (first inner) inner)))
    (case name
      (:text :text)
      ((:integer :int :bigint :smallint :serial :bigserial) :integer)
      ((:numeric :decimal :float :double :double-precision :real) :decimal)
      (:boolean :boolean)
      (:date :date)
      ((:timestamp :timestamptz :datetime) :datetime)
      (t :string))))

(defun model-field-options (model-name meta)
  "The field options that the model field META of MODEL-NAME implies."
  (let* ((name (models:field-name meta))
         (col-type (models:field-col-type meta))
         (inner (models:unwrap-col-type col-type))
         (widget (models:field-widget meta))
         (choices (models:field-choices meta))
         (target (models:field-foreign-key meta))
         (type (cond (choices :choice)
                     ((fields:widget-type widget))
                     (target :foreign-key)
                     (t (col-type-field-type col-type))))
         (help (models:field-help-text meta)))
    (list :type type
          :requiredp (and (not (eq type :boolean))
                          (not (models:field-blankp meta)))
          ;; A :FILE column holds a storage key, not what the user sends.
          :max-length (when (and (consp inner) (eq (first inner) :varchar)
                                 (not (eq type :file)))
                        (second inner))
          :upload-to (models:field-upload-to meta)
          :foreign-key (and (eq type :foreign-key) target)
          :choices choices
          :validators (models:field-validators meta)
          :widget widget
          :label (models:field-verbose-name meta)
          :label-id (i18n:message-id model-name name)
          :help-text help
          :help-id (when help (i18n:message-id model-name name "help"))
          :model-slot name
          :nullablep (models:nullable-col-type-p col-type))))

(defun merge-options (inherited override)
  "Lay the field options OVERRIDE over the INHERITED ones of a model field.
A declared validator replaces the inherited one of the same name, and the
rest are added. :MAX-LENGTH also replaces an inherited MAX-LENGTH validator."
  (flet ((given (key)
           (not (eq (getf override key :missing) :missing))))
    (let* ((declared (getf override :validators))
           (replaced (append (mapcar #'fields:validator-name declared)
                             (when (given :max-length)
                               '(shiso/validators:max-length))))
           (kept (remove-if (lambda (v)
                              (member (fields:validator-name v) replaced))
                            (getf inherited :validators)))
           ;; A new label or help text is not the old message's translation.
           (dropped (append (when (given :label) '(:label-id))
                            (when (given :help-text) '(:help-id))
                            (when (given :choices) '(:type)))))
      ;; The first occurrence of a key wins.
      (append (list :validators (append kept declared))
              override
              (internal:plist-remove-keys inherited dropped)))))

;;; Columns Mito adds itself. Naming one in :FIELDS or :EXCLUDE is harmless.
(defparameter *mito-columns* '("ID" "CREATED-AT" "UPDATED-AT"))

(defun named-p (name names)
  (and (member name names :test #'string=) t))

(defun check-model-field (field meta override place)
  "Check FIELD, built from the model field META and the OVERRIDE options."
  (let ((col-type (models:field-col-type meta)))
    (fields:check-field
     field place
     ;; DEFINE-MODEL has checked the model's own validators.
     :declared (getf override :validators)
     :column-length (models:column-length col-type)
     ;; An unknown column type becomes :STRING only for want of better.
     :check-type (or (getf override :type)
                     (fields:widget-type (models:field-widget meta))
                     (models:column-value-type col-type)))))

(defun model-changeset-fields (model-name &key fields exclude specs changeset)
  "Return the changeset fields for MODEL-NAME.

FIELDS and EXCLUDE list model field names; NIL FIELDS means every editable
one. SPECS is a list of (name . options) declarations: each overrides the
model field of that name, or adds a virtual field. Signal an error for a
name the model does not have, so a typo cannot expose an excluded field.
CHANGESET, the name of the definition, is for error messages.

Signal VALIDATOR-CONTRADICTION for validators that cannot work."
  (let ((metas (or (models:model-fields model-name)
                   (error "No model named ~A is registered." model-name)))
        (virtual-names (loop for (name . options) in specs
                             when (getf options :virtual)
                               collect (symbol-name name))))
    (flet ((check (names option)
             (dolist (name names)
               (unless (or (models:model-field model-name name)
                           (named-p (symbol-name name) *mito-columns*))
                 (error "~S names ~A, but the model ~A has no such field."
                        option name model-name)))))
      (check fields :fields)
      (check exclude :exclude))
    (let ((wanted (mapcar #'symbol-name fields))
          (unwanted (mapcar #'symbol-name exclude))
          (kind (if changeset "changeset" "a changeset for model"))
          (owner (or changeset model-name))
          (used '()))
      (append
       (loop for meta in metas
             for name = (symbol-name (models:field-name meta))
             for spec = (assoc name specs
                               :key #'symbol-name :test #'string=)
             when (and spec (named-p name unwanted) (not (named-p name virtual-names)))
               do (error "The field ~A is both declared and excluded." (car spec))
             when (and (not (named-p name virtual-names))
                       (or spec
                           (and (models:field-editablep meta)
                                (or (null wanted) (named-p name wanted))
                                (not (named-p name unwanted)))))
               collect (progn
                         (when spec (push spec used))
                         (check-model-field
                          (apply #'fields:make-changeset-field
                                 (models:field-name meta)
                                 (merge-options (model-field-options model-name meta)
                                                (rest spec)))
                          meta (rest spec) (list (models:field-name meta) kind owner))))
       (loop for spec in specs
             unless (member spec used)
               collect (fields:check-field
                        (apply #'fields:make-changeset-field spec)
                        (list (first spec) kind owner)))))))
