(defpackage #:shiso/changesets/persist
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:changeset #:shiso/changesets/changeset)
                    (#:models #:shiso/models)
                    (#:uploads #:shiso/uploads)
                    (#:cdn #:shiso/cdn))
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

;;; Files. A :FILE field stores the upload under a new key, and keeps that key
;;; in its column. It does not touch the old file until the save is done.

(defun file-value-p (value)
  (or (uploads:uploaded-file-p value) (eq value :clear)))

(defun discard-old-file (entry)
  "Delete the file of ENTRY, a cons of a key and the backend that holds it. A
stale key that is not a valid one is no reason to fail a save."
  (destructuring-bind (key . backend) entry
    (when (and (stringp key) (plusp (length key)))
      (handler-case (uploads:delete-upload key :backend backend)
        (uploads:upload-invalid-key () nil)))))

(defun file-column-value (field value record)
  "The column value for the :FILE FIELD, whose cleaned VALUE is an upload or
:CLEAR. An upload is stored now.

Return three values: the column value, and two conses of a key and its
backend. The first cons names the file stored. The second names the file that
it replaces. The caller deletes the replaced file once the record is saved."
  (let* ((slot (fields:changeset-field-model-slot field))
         (backend (fields:changeset-field-storage field))
         (old (and (slot-boundp record slot) (slot-value record slot))))
    (cond
      ((eq value :clear)
       (values (if (fields:changeset-field-nullablep field) nil "")
               nil
               (and old (cons old backend))))
      (t
       (let ((key (uploads:store-upload
                   value :prefix (fields:changeset-field-upload-to field)
                         :backend backend)))
         (values key
                 (cons key backend)
                 (and old (not (equal key old)) (cons old backend))))))))

(defun save-changeset (changeset &rest server-values)
  "Create or update a record from the valid CHANGESET, and return it.

Writes only the changeset's model fields, so a request cannot set any other
column. SERVER-VALUES is a plist of further model fields that your code
computes, such as :PASSWORD-HASH. Never build it from submitted data.
Signal an error when the changeset is not valid or has no model.

When the model declares :PURGES, save the CDN cache tags it lists. In a
request that writes, the purge waits until the request's changes are saved."
  (unless (changeset:changeset-validp changeset)
    (error "Cannot save ~S: validate it with VALIDATE-CHANGESET, and save ~
only when it is valid." changeset))
  (let* ((model (or (changeset:changeset-model-name changeset)
                    (error "Cannot save ~S: its definition has no :MODEL."
                           changeset)))
         (record (or (changeset:changeset-instance changeset)
                     (make-instance (models:model-class model)))))
    (let ((new-keys '())
          (old-keys '())
          (saved nil))
      (unwind-protect
           (progn
             (dolist (field (changeset:changeset-fields changeset))
               (let ((slot (fields:changeset-field-model-slot field)))
                 (when slot
                   (multiple-value-bind (value presentp)
                       (changeset:cleaned-value changeset (fields:changeset-field-name field))
                     (when presentp
                       (if (file-value-p value)
                           ;; Neither an upload nor :CLEAR may reach the slot.
                           (multiple-value-bind (stored new old)
                               (file-column-value field value record)
                             (when new (push new new-keys))
                             (when old (push old old-keys))
                             (setf (slot-value record slot) stored))
                           (multiple-value-bind (stored storep)
                               (column-value field value record)
                             (when storep
                               (setf (slot-value record slot) stored)))))))))
             (loop for (key value) on server-values by #'cddr
                   for meta = (or (models:model-field model key)
                                  (error "The model ~A has no field ~A." model key))
                   do (setf (slot-value record (models:field-name meta)) value))
             (mito:save-dao record)
             (setf saved t)
             ;; The model's pages changed; in a request, this waits for the commit.
             (let ((tags (models:model-purges model)))
               (when tags
                 (cdn:purge-cdn :tags tags))))
        (if saved
            ;; The replaced files go once the record no longer names them.
            (mapc #'discard-old-file old-keys)
            ;; A save that fails leaves no new file behind.
            (dolist (entry new-keys)
              (ignore-errors (uploads:delete-upload (car entry) :backend (cdr entry)))))))
    record))
