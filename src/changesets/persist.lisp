(defpackage #:shiso/changesets/persist
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:changeset #:shiso/changesets/changeset)
                    (#:models #:shiso/models))
  (:export
   #:save-changeset))

(in-package #:shiso/changesets/persist)

(defun column-value (field value record)
  "Return the value to store in RECORD for FIELD, and whether to store one."
  (cond
    ;; A password control is never prefilled, so blank means "no change".
    ((and (mito.dao.mixin:dao-synced record)
          (fields:password-field-p field)
          (fields:blank-value-p value))
     (values nil nil))
    ((and (equal value "") (fields:changeset-field-nullablep field))
     (values nil t))
    ;; A new record keeps its :initform. A nullable slot without one becomes
    ;; NIL, so that you can read it.
    ((and (null value)
          (not (mito.dao.mixin:dao-synced record))
          (not (eq (fields:changeset-field-type field) :boolean)))
     (values nil (and (fields:changeset-field-nullablep field)
                      (not (slot-boundp record (fields:changeset-field-model-slot field))))))
    (t (values value t))))

(defun save-changeset (changeset &rest server-values)
  "Create or update a record from the valid CHANGESET, and return it.

Writes only the changeset's model fields, so a request cannot set any other
column. SERVER-VALUES is a plist of further model fields that your code
computes, such as :PASSWORD-HASH. Never build it from submitted data.
Signal an error when the changeset is not valid or has no model."
  (unless (changeset:changeset-validp changeset)
    (error "Cannot save ~S: validate it with VALIDATE-CHANGESET, and save ~
only when it is valid." changeset))
  (let* ((model (or (changeset:changeset-model-name changeset)
                    (error "Cannot save ~S: its definition has no :MODEL."
                           changeset)))
         (record (or (changeset:changeset-instance changeset)
                     (make-instance (models:model-class model)))))
    (dolist (field (changeset:changeset-fields changeset))
      (let ((slot (fields:changeset-field-model-slot field)))
        (when slot
          (multiple-value-bind (value presentp)
              (changeset:cleaned-value changeset (fields:changeset-field-name field))
            (when presentp
              (multiple-value-bind (stored storep)
                  (column-value field value record)
                (when storep
                  (setf (slot-value record slot) stored))))))))
    (loop for (key value) on server-values by #'cddr
          for meta = (or (models:model-field model key)
                         (error "The model ~A has no field ~A." model key))
          do (setf (slot-value record (models:field-name meta)) value))
    (mito:save-dao record)
    record))
