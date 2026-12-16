(defpackage #:shiso/changesets/context
  (:use #:cl)
  (:local-nicknames (#:fields #:shiso/changesets/fields)
                    (#:changeset #:shiso/changesets/changeset)
                    (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal)
                    (#:req #:lack/request))
  (:export
   #:field-context
   #:changeset-field-contexts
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

(defun choice-contexts (field value)
  (mapcar (lambda (choice)
            (let ((string (fields:choice-value-string (car choice))))
              (list :value string
                    :label (localize nil (cdr choice))
                    :selectedp (string-equal string value))))
          (fields:changeset-field-choices field)))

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
  :choices      for a choice field, (:value :label :selectedp) plists"
  (let* ((field (or (changeset:find-changeset-field changeset designator)
                    (error "No field named ~A in ~S." designator changeset)))
         (name (fields:changeset-field-name field))
         (type (fields:changeset-field-type field))
         (widget (fields:resolve-widget field))
         (checkbox (eq widget :checkbox))
         (help (fields:changeset-field-help-text field)))
    (multiple-value-bind (source submittedp) (source-value changeset field)
      (let ((value (cond ((eq widget :password) "")
                         (checkbox (if (checkedp source) "on" ""))
                         (t (format-value type source submittedp)))))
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
              :choices (choice-contexts field value))))))

(defun changeset-field-contexts (changeset)
  "The FIELD-CONTEXT of each field of CHANGESET, in order."
  (mapcar (lambda (field) (field-context changeset field))
          (changeset:changeset-fields changeset)))

(defun request-params ()
  "The current request's body parameters, as an alist of (name . value)
strings for the :DATA of CAST. Signal an error outside a request."
  (let ((request shiso/requests:*request*))
    (unless request
      (error "REQUEST-PARAMS called outside a request."))
    (mapcar (lambda (pair)
              (cons (string-downcase (car pair)) (cdr pair)))
            (req:request-body-parameters request))))
