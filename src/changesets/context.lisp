(defpackage #:shiso/changesets/context
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:models #:shiso/models)
                    (#:changeset #:shiso/changesets/changeset)
                    (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal)
                    (#:req #:lack/request)
                    (#:uploads #:shiso/uploads))
  (:export
   #:field-context
   #:changeset-field-contexts
   #:changeset-multipart-p
   #:request-params))

(in-package #:shiso/changesets/context)

;;;; The render state of each field as plain data: localized text and values
;;;; formatted for HTML controls. Markup belongs to the caller.

(defun localize (id fallback)
  "Translate the message ID, else FALLBACK when it looks like an id itself."
  (cond (id (i18n:translate id :default (or fallback id)))
        ((i18n:fluent-id-p fallback) (i18n:translate fallback :default fallback))
        (t fallback)))

(defun source-value (changeset field)
  "The value FIELD shows: the submitted one, else the record's, else the
default. The second value is true when it is the submitted one."
  (let ((instance (changeset:changeset-instance changeset))
        (slot (fields:changeset-field-model-slot field)))
    (cond
      ((or (changeset:changeset-submitted-p changeset)
           (changeset:changeset-validated-p changeset))
       (values (changeset:submitted-value changeset field) t))
      ((and instance slot (slot-boundp instance slot))
       (slot-value instance slot))
      (t (fields:changeset-field-default field)))))

(defun format-value (type value submittedp)
  "VALUE as the string that the control for a TYPE field carries. SUBMITTEDP
says that someone typed it, so a string stays exactly as it is."
  (typecase value
    (null "")
    ;; A stored date may carry a time, which a date control cannot show.
    (string (if (and (eq type :date) (not submittedp) (> (length value) 10))
                (subseq value 0 10)
                value))
    (local-time:timestamp
     (if (eq type :date)
         (local-time:format-timestring
          nil value :format '((:year 4) "-" (:month 2) "-" (:day 2)))
         (internal:format-datetime-local value)))
    ;; A database returns a decimal as a float or a ratio.
    ((or float ratio) (internal:format-decimal value))
    (t (fields:choice-value-string value))))

(defun checkedp (value)
  "True when VALUE, submitted or stored, stands for a ticked checkbox."
  (and value
       (handler-case (fields:cast-field-value :boolean value nil)
         (fields:invalid-value-error () nil))
       t))

(defun foreign-key-choices (field)
  "The records that the :FOREIGN-KEY FIELD may point to, as choices of the
id and the record's label, in id order. There are none without a database."
  (when mito:*connection*
    (let ((class (models:model-class (fields:changeset-field-foreign-key field))))
      (when class
        (mapcar (lambda (record)
                  (cons (mito:object-id record) (models:record-label record)))
                (mito:select-dao class (sxql:order-by :id)))))))

(defun field-choices (field)
  "The choices that FIELD offers: its own, or the records of its foreign key."
  (cond ((fields:changeset-field-choices field))
        ((and (eq (fields:changeset-field-type field) :foreign-key)
              (fields:changeset-field-foreign-key field))
         (foreign-key-choices field))))

(defun choice-contexts (field value)
  (mapcar (lambda (choice)
            (let ((string (fields:choice-value-string (car choice))))
              (list :value string
                    ;; A record's label is data, not a message id.
                    :label (if (eq (fields:changeset-field-type field) :foreign-key)
                               (cdr choice)
                               (localize nil (cdr choice)))
                    :selectedp (string-equal string value))))
          (field-choices field)))

(defun file-field-context (changeset field)
  "The keys of a field context that only a :FILE field has. A file control
is never prefilled, so :VALUE is \"\". :CURRENT-VALUE is the key of the file
that the record being edited holds, and :CURRENT-URL the URL that serves it.
:CLEAR-NAME is NIL unless there is a file to remove and the field is optional."
  (let* ((name (symbol-name (fields:changeset-field-name field)))
         (key (changeset:stored-file-key changeset field))
         (clear-name (format nil "~A-clear" (string-downcase name))))
    (list :current-value key
          :current-url (and key
                            (ignore-errors
                             (uploads:upload-url
                              key :backend (fields:changeset-field-storage field))))
          :clear-name (and key (not (fields:changeset-field-requiredp field))
                           clear-name)
          :clear-checkedp (and (changeset:clear-requested-p changeset field) t))))

(defun changeset-multipart-p (changeset)
  "True when CHANGESET has a file field, so that its form must use
enctype=\"multipart/form-data\"."
  (and (find :file (changeset:changeset-fields changeset)
             :key #'fields:resolve-widget)
       t))

(defun field-context (changeset designator)
  "Return a plist describing how to render the field DESIGNATOR of CHANGESET.

DESIGNATOR is a field, or a symbol or string naming one. The keys are:
  :name         the field's symbol
  :name-string  its name in lower case, for name= and id=
  :type         the field type
  :label        the localized label
  :help-text    the localized help text, or NIL
  :value        the string for the control; \"\" for a password
  :checkedp     for a checkbox, true when it is ticked
  :errors       the field's error strings, or NIL
  :requiredp    true when the field cannot be blank
  :widget       the widget keyword
  :max-length   the longest allowed text, or NIL
  :choices      for a choice field, (:value :label :selectedp) plists

A :file field also has:
  :current-value  the storage key of the file the record holds, or NIL
  :current-url    the URL that serves that file, or NIL
  :clear-name     the name of the checkbox that asks to remove the file, or
                  NIL when there is no file or the field is required
  :clear-checkedp true when that box came back ticked"
  (let* ((field (or (changeset:find-changeset-field changeset designator)
                    (error "No field named ~A in ~S." designator changeset)))
         (name (fields:changeset-field-name field))
         (type (fields:changeset-field-type field))
         (widget (fields:resolve-widget field))
         (checkbox (eq widget :checkbox))
         (help (fields:changeset-field-help-text field)))
    (multiple-value-bind (source submittedp) (source-value changeset field)
      (let ((value (cond ((member widget '(:password :file)) "")
                         (checkbox (if (checkedp source) "on" ""))
                         (t (format-value type source submittedp)))))
        (let ((context
                (list :name name
                      :name-string (string-downcase (symbol-name name))
                      :type type
                      :label (localize (fields:changeset-field-label-id field)
                                       (fields:changeset-field-label field))
                      :help-text (and help (localize (fields:changeset-field-help-id field) help))
                      :value value
                      :checkedp (and checkbox (checkedp source))
                      :errors (changeset:field-errors changeset name)
                      :requiredp (fields:changeset-field-requiredp field)
                      :widget widget
                      :max-length (and (fields:string-field-p field)
                                       (fields:changeset-field-max-length field))
                      :choices (choice-contexts field value))))
          (if (eq widget :file)
              (append context (file-field-context changeset field))
              context))))))

(defun changeset-field-contexts (changeset)
  "The FIELD-CONTEXT of each field of CHANGESET, in order."
  (mapcar (lambda (field) (field-context changeset field))
          (changeset:changeset-fields changeset)))

(defun param-value (value)
  "VALUE, a request parameter. A file part, which Lack gives as (stream
filename content-type), becomes an UPLOADED-FILE, or NIL when no one chose a
file."
  (if (and (consp value) (streamp (first value)))
      (let ((upload (uploads:upload-from-parameter value)))
        (if (uploads:empty-upload-p upload) nil upload))
      value))

(defun request-params ()
  "The current request's body parameters, as an alist of (name . value) for
the :DATA of CAST. A value is a string, or an UPLOADED-FILE for a file the
user chose. Signal an error outside a request."
  (let ((request shiso/requests:*request*))
    (unless request
      (error "REQUEST-PARAMS called outside a request."))
    (mapcar (lambda (pair)
              (cons (string-downcase (car pair)) (param-value (cdr pair))))
            (req:request-body-parameters request))))
