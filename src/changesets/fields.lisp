(defpackage #:shiso/changesets/fields
  (:use #:cl)
  (:local-nicknames (#:val #:shiso/validators)
                    (#:models #:shiso/models)
                    (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal))
  (:export
   #:changeset-field
   #:make-changeset-field
   #:changeset-field-name
   #:changeset-field-type
   #:changeset-field-requiredp
   #:changeset-field-max-length
   #:changeset-field-choices
   #:changeset-field-validators
   #:changeset-field-widget
   #:changeset-field-label
   #:changeset-field-label-id
   #:changeset-field-help-text
   #:changeset-field-help-id
   #:changeset-field-default
   #:changeset-field-model-slot
   #:changeset-field-nullablep
   #:changeset-field-upload-to
   #:changeset-field-storage
   #:changeset-field-foreign-key
   ;; Coercion
   #:cast-value
   #:cast-field-value
   #:invalid-value
   #:invalid-value-error
   #:invalid-value-message
   #:blank-value-p
   #:string-field-p
   #:password-field-p
   ;; Widgets and choices
   #:resolve-widget
   #:register-widget-type
   #:widget-type
   #:choice-value-string
   ;; Validators
   #:field-validator-list
   #:validator-name
   #:check-field))

(in-package #:shiso/changesets/fields)

;;;; A changeset field: what a value is, and how to turn submitted text into
;;;; it. Nothing here knows about HTML.

(defclass changeset-field ()
  ((name       :initarg :name       :reader changeset-field-name)
   (type       :initarg :type       :reader changeset-field-type       :initform :string)
   (requiredp  :initarg :requiredp  :reader changeset-field-requiredp)
   (max-length :initarg :max-length :reader changeset-field-max-length :initform nil)
   (choices    :initarg :choices    :reader changeset-field-choices    :initform nil)
   (validators :initarg :validators :reader changeset-field-validators :initform nil)
   (widget     :initarg :widget     :reader changeset-field-widget     :initform nil)
   (label      :initarg :label      :reader changeset-field-label      :initform nil)
   (label-id   :initarg :label-id   :reader changeset-field-label-id   :initform nil)
   (help-text  :initarg :help-text  :reader changeset-field-help-text  :initform nil)
   (help-id    :initarg :help-id    :reader changeset-field-help-id    :initform nil)
   (default    :initarg :default    :reader changeset-field-default    :initform nil)
   ;; The model slot the value is saved to, or NIL for a virtual field.
   (model-slot :initarg :model-slot :reader changeset-field-model-slot :initform nil)
   (nullablep  :initarg :nullablep  :reader changeset-field-nullablep  :initform nil)
   ;; The key prefix of a :FILE field, such as "avatars/".
   (upload-to  :initarg :upload-to  :reader changeset-field-upload-to  :initform nil)
   ;; The storage backend of a :FILE field, or NIL for the current one.
   (storage    :initarg :storage    :reader changeset-field-storage    :initform nil)
   ;; The model that a :FOREIGN-KEY field points to: a name, or NIL.
   (foreign-key :initarg :foreign-key :reader changeset-field-foreign-key :initform nil)))

(defun normalize-choices (choices)
  "Return CHOICES as an alist of (value . label).
An element is (value . label), (value label), or a value on its own."
  (mapcar (lambda (choice)
            (cond ((not (consp choice))
                   (cons choice (if (symbolp choice)
                                    (internal:humanize-symbol choice)
                                    (princ-to-string choice))))
                  ((consp (cdr choice)) (cons (car choice) (cadr choice)))
                  (t choice)))
          choices))

(defun make-changeset-field (name &rest options)
  "Build the field NAME from OPTIONS, the field options of DEFINE-CHANGESET.
:INITIAL is another name for :DEFAULT, and :CHAR for the :STRING type. A
field with :CHOICES and no :TYPE is a :CHOICE field. :REQUIREDP defaults to
true, except for a :BOOLEAN field."
  (let* ((choices (normalize-choices (getf options :choices)))
         (type (or (getf options :type) (if choices :choice :string)))
         (type (if (eq type :char) :string type))
         (missing '#:missing)
         (requiredp (getf options :requiredp missing))
         (default (getf options :default missing)))
    (apply #'make-instance 'changeset-field
           :name name
           :type type
           :choices choices
           :requiredp (if (eq requiredp missing)
                          (not (eq type :boolean))
                          requiredp)
           :default (if (eq default missing) (getf options :initial) default)
           :label (or (getf options :label) (internal:humanize-symbol name))
           (internal:plist-remove-keys
            options '(:type :choices :requiredp :default :initial :label :virtual)))))

(defun string-field-p (field)
  "True when FIELD holds text, so that its blank value is \"\"."
  (and (member (changeset-field-type field) '(:string :text :email)) t))

(defun password-field-p (field)
  "True when FIELD is a password: never trimmed, never shown again."
  (eq (changeset-field-widget field) :password))

;;; ----------------------------------------------------------------------
;;; Widgets.

(internal:define-registry
  :var *widget-types*
  :documentation "Maps a widget keyword to the field type it implies for a model field."
  :register-fn (register-widget-type
                "Make model fields declared with :WIDGET use the changeset field TYPE.
Pair it with a CAST-FIELD-VALUE method when TYPE is your own."))

(defun widget-type (widget)
  "The field type registered for WIDGET, or NIL."
  (and widget (gethash widget *widget-types*)))

(register-widget-type :email :email)
(register-widget-type :file :file)

(defun resolve-widget (field)
  "Return the widget keyword for FIELD: its :WIDGET, else one for its type."
  (or (changeset-field-widget field)
      (case (changeset-field-type field)
        (:email    :email)
        (:text     :textarea)
        (:boolean  :checkbox)
        (:integer  :number)
        (:choice   :select)
        (:foreign-key :select)
        (:date     :date)
        (:datetime :datetime-local)
        (:file     :file)
        (t         :text-input))))

;;; ----------------------------------------------------------------------
;;; Coercion.

(define-condition invalid-value-error (error)
  ((message :initarg :message :reader invalid-value-message))
  (:report (lambda (c stream) (write-string (invalid-value-message c) stream))))

(defun invalid-value (message)
  "Reject the value being cast. MESSAGE is the error the field shows.
Call it from a CAST-FIELD-VALUE method."
  (error 'invalid-value-error :message message))

(defun reject-as (id default)
  (invalid-value (i18n:translate id :default default)))

(defun reject-value ()
  (reject-as "validators-invalid-value" "Enter a valid value."))

(defparameter *whitespace*
  (list #\Space #\Tab #\Newline #\Return #\Linefeed #\Page
        (code-char #xA0) (code-char #x3000))
  "The characters trimmed from text, including the no-break and ideographic spaces.")

(defun trim (string)
  (string-trim *whitespace* string))

(defun normalize-newlines (string)
  "Return STRING with each CRLF, as a textarea sends it, turned into a newline."
  (if (find #\Return string)
      (cl-ppcre:regex-replace-all "\\r\\n?" string (string #\Newline))
      string))

(defun choice-value-string (value)
  "The string that stands for the choice VALUE in HTML and in submitted data."
  (typecase value
    (null "")
    (string value)
    (symbol (string-downcase (symbol-name value)))
    (t (princ-to-string value))))

(defun find-choice (field raw)
  "The declared choice of FIELD that RAW names, or NIL.
Matches strings only: submitted text is never interned."
  (let ((wanted (choice-value-string raw))
        (choices (changeset-field-choices field)))
    (flet ((match (test)
             (find wanted choices
                   :key (lambda (c) (choice-value-string (car c)))
                   :test test)))
      (or (match #'string=) (match #'string-equal)))))

(defgeneric cast-field-value (type raw field)
  (:documentation "Turn RAW, a non-blank submitted value, into a value of TYPE.
Call INVALID-VALUE when RAW is no such value. To add a field type, define a
method that specializes TYPE with EQL on your own keyword."))

(defmethod cast-field-value (type raw field)
  (declare (ignore raw))
  (error "Unknown changeset field type ~S (field ~A). Define a ~
CAST-FIELD-VALUE method for it." type (changeset-field-name field)))

(defun cast-string (raw field)
  (unless (stringp raw)
    (reject-value))
  (if (password-field-p field)
      raw
      (trim (normalize-newlines raw))))

(defmethod cast-field-value ((type (eql :string)) raw field)
  (cast-string raw field))

(defmethod cast-field-value ((type (eql :text)) raw field)
  (cast-string raw field))

(defmethod cast-field-value ((type (eql :email)) raw field)
  (cast-string raw field))

(defparameter *integer-scanner* (cl-ppcre:create-scanner "^[+-]?[0-9]+\\z"))

(defun reject-integer ()
  (reject-as "validators-invalid-integer" "Enter a whole number."))

(defmethod cast-field-value ((type (eql :integer)) raw field)
  (declare (ignore field))
  (let ((number
          (typecase raw
            (integer raw)
            (string (let ((text (trim raw)))
                      ;; The length limit keeps PARSE-INTEGER cheap.
                      (if (and (<= (length text) 20)
                               (cl-ppcre:scan *integer-scanner* text))
                          (parse-integer text)
                          (reject-integer))))
            (t (reject-integer)))))
    ;; The widest integer column a database holds.
    (if (typep number '(signed-byte 64))
        number
        (reject-integer))))

(defmethod cast-field-value ((type (eql :boolean)) raw field)
  (declare (ignore field))
  (typecase raw
    ((eql t) t)
    (integer (not (zerop raw)))
    ;; A checkbox sends "on" or its value; a hidden input may send "false".
    (string (not (member (trim raw) '("false" "0" "off" "no") :test #'string-equal)))
    (t (reject-value))))

(defmethod cast-field-value ((type (eql :choice)) raw field)
  (let ((choice (and (typep raw '(or string symbol integer))
                     (find-choice field (if (stringp raw) (trim raw) raw)))))
    (if choice
        (car choice)
        (reject-as "validators-invalid-choice" "Select a valid choice."))))

;;; A foreign key is the id of a record of another model. The field accepts
;;; only an id that names a record that exists, so that a form cannot point
;;; at a row that is not there.

(defun reject-choice ()
  (reject-as "validators-invalid-choice" "Select a valid choice."))

(defun target-class (field)
  "The class of the model that the :FOREIGN-KEY FIELD points to."
  (let ((target (changeset-field-foreign-key field)))
    (or (and target (models:model-class target))
        (error "The field ~A has no foreign key target. Name a model with ~
:FOREIGN-KEY." (changeset-field-name field)))))

(defun string-key-p (class)
  "True when the primary key of the model CLASS holds text, not an integer."
  (let ((slot (find "ID" (mito.class:table-column-slots class)
                    :key (lambda (slot) (symbol-name (c2mop:slot-definition-name slot)))
                    :test #'string=)))
    (and slot
         (eq (models:column-value-type (mito.class:table-column-type slot))
             'string))))

(defmethod cast-field-value ((type (eql :foreign-key)) raw field)
  (let* ((class (target-class field))
         (key (if (string-key-p class)
                  (if (stringp raw) (trim raw) (reject-choice))
                  (handler-case (cast-field-value :integer raw field)
                    (invalid-value-error () (reject-choice))))))
    (if (mito:find-dao class :id key)
        key
        (reject-choice))))

(defparameter *decimal-scanner*
  (cl-ppcre:create-scanner "^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)\\z"))

(defun parse-decimal (text)
  "The exact rational that TEXT, a match of *DECIMAL-SCANNER*, spells."
  (let* ((unsigned (string-left-trim "+-" text))
         (point (position #\. unsigned))
         (fraction (if point (subseq unsigned (1+ point)) ""))
         (digits (concatenate 'string "0" (subseq unsigned 0 point) fraction))
         (number (/ (parse-integer digits) (expt 10 (length fraction)))))
    (if (char= (char text 0) #\-) (- number) number)))

(defun reject-decimal ()
  (reject-as "validators-invalid-decimal" "Enter a number."))

(defmethod cast-field-value ((type (eql :decimal)) raw field)
  (declare (ignore field))
  (let ((number
          (typecase raw
            (rational raw)
            (float (internal:exact-number raw))
            (string (let ((text (trim raw)))
                      ;; The length limit keeps the arithmetic cheap, and
                      ;; admits any float in plain notation.
                      (if (and (<= (length text) 400)
                               (cl-ppcre:scan *decimal-scanner* text))
                          (parse-decimal text)
                          (reject-decimal))))
            (t (reject-decimal)))))
    ;; An infinity has no rational. SQLite traps on a float past 64 bits,
    ;; so the limit stays well inside them.
    (if (and (rationalp number) (< (abs number) (expt 10 18)))
        number
        (reject-decimal))))

(defparameter *date-scanner*
  (cl-ppcre:create-scanner
   "^([0-9]{4})-([0-9]{2})-([0-9]{2})(?:[T ]([0-9]{2}):([0-9]{2})(?::([0-9]{2})(?:\\.([0-9]{1,9}))?)?(Z|[+-][0-9]{2}:?[0-9]{2})?)?\\z")
  "Groups: year, month, day, hour, minute, second, fraction, offset.")

(defun offset-seconds (offset)
  "The seconds east of UTC that OFFSET, such as \"+09:00\" or \"Z\", names."
  (cond ((null offset) nil)
        ((string= offset "Z") 0)
        (t (let ((digits (remove #\: (subseq offset 1))))
             (* (if (char= (char offset 0) #\-) -1 1)
                (+ (* 3600 (parse-integer digits :end 2))
                   (* 60 (parse-integer digits :start 2))))))))

(defun parse-timestamp (raw &key date-only)
  "Parse RAW, as a date or datetime-local control sends it, into a timestamp.
Return NIL when RAW is malformed. A time without an offset is in
LOCAL-TIME:*DEFAULT-TIMEZONE*, the zone SHISO formats it back in."
  (cl-ppcre:register-groups-bind (year month day hour minute second fraction offset)
      (*date-scanner* raw)
    (unless (and date-only hour)
      (flet ((number-of (text) (if text (parse-integer text) 0)))
        ;; ENCODE-TIMESTAMP signals for a month 13 or a 30th of February.
        (ignore-errors
         (let ((nsec (if fraction
                         (* (parse-integer fraction) (expt 10 (- 9 (length fraction))))
                         0))
               (seconds (offset-seconds offset)))
           (apply #'local-time:encode-timestamp
                  nsec (number-of second) (number-of minute) (number-of hour)
                  (number-of day) (number-of month) (number-of year)
                  (if seconds
                      (list :offset seconds)
                      (list :timezone local-time:*default-timezone*)))))))))

(defun cast-timestamp (raw &key date-only)
  (or (typecase raw
        (local-time:timestamp raw)
        (string (parse-timestamp (trim raw) :date-only date-only)))
      (if date-only
          (reject-as "validators-invalid-date" "Enter a valid date.")
          (reject-as "validators-invalid-datetime" "Enter a valid date and time."))))

(defmethod cast-field-value ((type (eql :date)) raw field)
  (declare (ignore field))
  (cast-timestamp raw :date-only t))

(defmethod cast-field-value ((type (eql :datetime)) raw field)
  (declare (ignore field))
  (cast-timestamp raw))

(defun blank-value-p (value)
  "True when VALUE is what a field without input holds. An upload with no
file, as a browser sends for a file control no one used, is blank."
  (or (null value) (equal value "")
      (and (shiso/uploads/upload:uploaded-file-p value)
           (shiso/uploads/upload:empty-upload-p value))
      ;; A file part as Lack makes it: (stream filename content-type).
      (and (consp value) (streamp (first value))
           (shiso/uploads/upload:empty-upload-p
            (shiso/uploads/upload:upload-from-parameter value)))))

(defmethod cast-field-value ((type (eql :file)) raw field)
  (declare (ignore field))
  (let ((file (typecase raw
                (shiso/uploads/upload:uploaded-file raw)
                (cons (shiso/uploads/upload:upload-from-parameter raw)))))
    (cond ((null file)
           (reject-as "validators-invalid-file" "Upload a valid file."))
          ;; A file control that no one used.
          ((shiso/uploads/upload:empty-upload-p file) nil)
          (t file))))

(defun cast-value (field raw)
  "Cast RAW, the submitted value of FIELD or NIL, to the field's type.
Blank input gives \"\" for a text field and NIL for any other. Signal
INVALID-VALUE-ERROR when RAW does not fit the type."
  (if (or (null raw)
          (and (stringp raw)
               (string= "" (if (password-field-p field) raw (trim raw))))
          ;; A file control that no one used still sends a part, with no name.
          (and (eq (changeset-field-type field) :file)
               (blank-value-p raw)))
      (if (string-field-p field) "" nil)
      (cast-field-value (changeset-field-type field) raw field)))

;;; ----------------------------------------------------------------------
;;; Validators.

(defun validator-name (designator)
  "The function a validator DESIGNATOR calls, used to spot duplicates."
  (if (consp designator) (car designator) designator))

(defun field-validator-list (field)
  "FIELD's validators, after those its type and options imply.
An implied validator is left out when the field already declares it.
Required fields need none: validation reports a blank one itself."
  (let ((declared (changeset-field-validators field))
        (implied nil))
    (flet ((imply (name designator)
             (unless (member name declared :key #'validator-name)
               (push designator implied))))
      (when (and (string-field-p field) (changeset-field-max-length field))
        (imply 'val:max-length
               (list 'val:max-length (changeset-field-max-length field))))
      (when (eq (changeset-field-type field) :email)
        (imply 'val:valid-email 'val:valid-email))
      (when (changeset-field-choices field)
        (imply 'val:one-of
               (list 'val:one-of (mapcar #'car (changeset-field-choices field))))))
    (append (nreverse implied) declared)))

(defun foreign-key-value-type (field)
  "The Lisp type of the keys of the model that the :FOREIGN-KEY FIELD points to:
STRING or INTEGER. It is NIL when the model is not known yet, because a
guess could contradict a validator that works."
  (let* ((target (changeset-field-foreign-key field))
         (class (and target (models:model-class target))))
    (when class
      (if (string-key-p class) 'string 'integer))))

(defun field-value-type (field)
  "The Lisp type of FIELD's cast values, or NIL for a choice, a foreign key to
an unknown model, or a type of your own."
  (case (changeset-field-type field)
    ((:string :text :email) 'string)
    (:integer 'integer)
    (:foreign-key (foreign-key-value-type field))
    (:decimal 'rational)
    (:boolean 'boolean)
    (:file 'shiso/uploads/upload:uploaded-file)
    ((:date :datetime) 'local-time:timestamp)))

(defun check-field (field place &key (declared (changeset-field-validators field))
                                     column-length (check-type t))
  "Signal VALIDATOR-CONTRADICTION when the validators of FIELD cannot work,
and return FIELD otherwise. PLACE is (field kind owner), for the error. DECLARED is
the validators that the changeset itself lists. COLUMN-LENGTH is the size of
the model column. CHECK-TYPE is false when the field's type is a guess."
  (let ((limit (and (changeset-field-max-length field)
                    (list (list :max-length (changeset-field-max-length field))))))
    (when check-type
      (val:check-value-type place declared (field-value-type field)))
    (val:check-column-length place (append limit declared) column-length)
    (val:check-bounds place (append (and (string-field-p field) limit)
                                    (field-validator-list field))))
  field)
