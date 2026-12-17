(defpackage #:shiso/admin/registry
  (:use #:cl)
  (:local-nicknames (#:models #:shiso/models)
                    (#:cs #:shiso/changesets)
                    (#:internal #:shiso/internal))
  (:export
   #:admin-config
   #:admin-model-name
   #:admin-list-display
   #:admin-list-filter
   #:admin-search-fields
   #:admin-fieldsets
   #:admin-fields
   #:admin-exclude
   #:admin-readonly
   #:admin-per-page
   #:admin-ordering
   #:admin-changeset
   #:*admin-registry*
   #:register-admin
   #:get-admin
   #:all-registered-admins
   #:define-admin
   ;; Field names
   #:mito-column-name-p
   #:find-admin-field
   #:ordering-term
   #:check-readonly-contract))

(in-package #:shiso/admin/registry)

(defclass admin-config ()
  ((model-name   :initarg :model-name   :reader admin-model-name)
   (list-display :initarg :list-display :reader admin-list-display :initform nil)
   (list-filter  :initarg :list-filter  :reader admin-list-filter  :initform nil)
   (search-fields :initarg :search-fields :reader admin-search-fields :initform nil)
   (fieldsets    :initarg :fieldsets    :reader admin-fieldsets    :initform nil)
   (fields       :initarg :fields       :reader admin-fields       :initform nil)
   (exclude      :initarg :exclude      :reader admin-exclude      :initform nil)
   (readonly     :initarg :readonly     :reader admin-readonly     :initform nil)
   (per-page     :initarg :per-page     :reader admin-per-page     :initform 25)
   (ordering     :initarg :ordering     :reader admin-ordering     :initform nil)
   ;; The name of a DEFINE-CHANGESET to use for the add and edit forms.
   (changeset    :initarg :changeset    :reader admin-changeset    :initform nil)))

(internal:define-registry
  :var *admin-registry*
  :parameter t
  :documentation "Maps model name symbols to admin-config instances."
  :list-fn (all-registered-admins
            "Return a list of all registered admin model names as strings."))

(defun resolve-admin-name (name)
  "Resolve NAME (symbol or string) to the canonical model name symbol.
Signals an error if no model with that name is registered."
  (or (models:get-model-name name)
      (error "No model named ~A is registered; define the model with ~
              define-model before registering an admin for it."
             name)))

;;; ----------------------------------------------------------------------
;;; Field names. An option such as :LIST-DISPLAY names model fields, and the
;;; columns that Mito adds. Registration rejects any other name, so that a typo
;;; shows at load time and not as a broken page.

(defparameter *mito-columns* '("ID" "CREATED-AT" "UPDATED-AT")
  "The columns that Mito adds to every model.")

(defun mito-column-name-p (name)
  "True when NAME, a symbol or string, names a column that Mito adds."
  (and (member (string name) *mito-columns* :test #'string-equal) t))

(defun find-admin-field (model-name name)
  "The model field of MODEL-NAME that NAME, a symbol or string, names, or NIL.
The match ignores case. It does not find the columns that Mito adds."
  (find (string name) (models:model-fields model-name)
        :key (lambda (field) (symbol-name (models:field-name field)))
        :test #'string-equal))

(defun ordering-term (term)
  "Split TERM, an :ORDERING entry such as TITLE or -TITLE, into the field
name as a string and :ASC or :DESC."
  (let ((name (string term)))
    (if (and (> (length name) 1) (char= (char name 0) #\-))
        (values (subseq name 1) :desc)
        (values name :asc))))

(defun check-names (model option names &key test (what "a field"))
  "Signal an error unless each of NAMES, the value of OPTION, names a field of
MODEL or a column that Mito adds. When TEST is given, it must also accept the
model field, which is NIL for a column that Mito adds."
  (dolist (name names)
    (unless (typep name '(or symbol string))
      (error "The admin for ~A has ~S in ~S, which is not a field name."
             model name option))
    (let ((field (find-admin-field model name)))
      (unless (or field (mito-column-name-p name))
        (error "The admin for ~A has ~S in ~S, but ~A has no such field."
               model name option model))
      (when (and test (not (funcall test field)))
        (error "The admin for ~A has ~S in ~S, which must be ~A."
               model name option what)))))

(defun text-field-p (field)
  "True when FIELD is a model field that holds text."
  (and field
       (eq (models:column-value-type (models:field-col-type field)) 'string)))

(defun check-fieldsets (model fieldsets)
  "Signal an error unless each of FIELDSETS is (\"Title\" (field ...))."
  (dolist (entry fieldsets)
    (unless (and (consp entry)
                 (stringp (first entry))
                 (consp (rest entry))
                 (listp (second entry))
                 (null (cddr entry)))
      (error "The admin for ~A has the :FIELDSETS entry ~S. Write each as ~
(\"Title\" (field1 field2 ...))." model entry))))

(defun form-field-names (model initargs)
  "The names, as strings, of the fields that the auto-generated form of MODEL
holds under INITARGS: the editable fields that :FIELDS and :EXCLUDE leave in,
less the :READONLY ones, and then the :READONLY fields, which it shows."
  (let ((fields (mapcar #'string (getf initargs :fields)))
        (exclude (mapcar #'string (getf initargs :exclude)))
        (readonly (mapcar #'string (getf initargs :readonly))))
    (flet ((named-p (name names) (member name names :test #'string-equal)))
      (append
       (loop :for field :in (models:model-fields model)
             :for name := (symbol-name (models:field-name field))
             :when (and (models:field-editablep field)
                        (or (null fields) (named-p name fields))
                        (not (named-p name exclude))
                        (not (named-p name readonly)))
               :collect name)
       readonly))))

(defun changeset-field-names (changeset-name)
  "The names, as strings, of the fields of the changeset CHANGESET-NAME, and
true when they are known. A changeset that is not defined yet, or that cannot
be built, has no known names."
  (let ((changeset (and (cs:changeset-defined-p changeset-name)
                        (ignore-errors (cs:cast changeset-name)))))
    (if changeset
        (values (mapcar (lambda (field) (symbol-name (cs:changeset-field-name field)))
                        (cs:changeset-fields changeset))
                t)
        (values nil nil))))

(defun check-fieldset-names (model initargs on-form)
  "Signal an error for a :FIELDSETS name that is not in ON-FORM, the names of the
fields on the form of MODEL. A field that the form leaves out, such as an
excluded one, has no row to show. To show a field as text, list it in :READONLY."
  (loop :for (nil names) :in (getf initargs :fieldsets)
        :do (dolist (name names)
              (unless (typep name 'symbol)
                (error "The admin for ~A has ~S in :FIELDSETS, which is not a ~
field name." model name))
              (unless (member (string name) on-form :test #'string-equal)
                (error "The admin for ~A has ~A in :FIELDSETS, but ~:*~A is ~
not on its form. A field that :FIELDS, :EXCLUDE or the model leaves out has ~
no row. To show a field as text, add it to :READONLY." model name)))))

(defun normalize-ordering (ordering)
  "ORDERING, a symbol or a list of symbols, as a list."
  (if (listp ordering) ordering (list ordering)))

(defun check-admin-options (model initargs)
  "Signal an error for an option of the admin for MODEL that cannot work."
  (let ((changeset (getf initargs :changeset)))
    (check-names model :list-display (getf initargs :list-display))
    (check-names model :list-filter (getf initargs :list-filter))
    (check-names model :search-fields (getf initargs :search-fields)
                 :test #'text-field-p :what "a text field")
    (check-names model :ordering
                 (mapcar (lambda (term)
                           (if (typep term '(or symbol string))
                               (ordering-term term)
                               term))
                         (normalize-ordering (getf initargs :ordering))))
    (check-names model :readonly (getf initargs :readonly))
    (check-fieldsets model (getf initargs :fieldsets))
    ;; A changeset may add fields of its own, so it settles its fieldsets.
    ;; One that is not defined yet is checked when the form builds.
    (if changeset
        (multiple-value-bind (names knownp) (changeset-field-names changeset)
          (when knownp
            (check-fieldset-names model initargs
                                  (append names
                                          (mapcar #'string (getf initargs :readonly))))))
        (check-fieldset-names model initargs (form-field-names model initargs)))
    (let ((per-page (getf initargs :per-page 25)))
      (unless (typep per-page '(integer 1))
        (error "The admin for ~A has :PER-PAGE ~S, which is not a positive ~
integer." model per-page)))))

(defun check-readonly-contract (model changeset-name readonly &optional changeset)
  "Signal an error when the admin of MODEL lists a field as :READONLY that the
changeset CHANGESET-NAME edits. A readonly field is shown and never accepted, so
it cannot also be a field of the form. Pass CHANGESET, an instance, when you
have one; else it is built, and a changeset that cannot be built is skipped."
  (when (and readonly changeset-name)
    (let* ((changeset (or changeset
                          (and (cs:changeset-defined-p changeset-name)
                               (ignore-errors (cs:cast changeset-name)))))
           (editable (and changeset
                          (mapcar (lambda (field) (symbol-name (cs:changeset-field-name field)))
                                  (cs:changeset-fields changeset))))
           (clash (remove-if-not (lambda (name)
                                   (member (string name) editable :test #'string-equal))
                                 readonly)))
      (when clash
        (error "The admin for ~A lists ~{~A~^, ~} as :READONLY, but the ~
changeset ~S accepts ~:[it~;them~]. Remove ~:*~:[the field~;the fields~] from ~
the changeset, or from :READONLY."
               model clash changeset-name (rest clash))))))

(defun register-admin (model-name &rest initargs)
  "Register a model for admin CRUD with optional configuration.
The model must already be defined via define-model. A :CHANGESET chooses its
own fields, so giving :FIELDS or :EXCLUDE with it is an error. Every field
name in an option must name a field of the model, or a column that Mito adds.
Nothing is registered when an option is wrong."
  (let ((canonical (resolve-admin-name model-name))
        (ignored (loop :for key :in '(:fields :exclude)
                       :when (getf initargs key)
                         :collect key)))
    (when (and (getf initargs :changeset) ignored)
      (error "The admin for ~A has :CHANGESET and also ~{~S~^ and ~}. The ~
changeset chooses the fields, so declare them in its (:model ...) option."
             canonical ignored))
    (check-admin-options canonical initargs)
    (check-readonly-contract canonical (getf initargs :changeset)
                             (getf initargs :readonly))
    (setf (getf initargs :ordering) (normalize-ordering (getf initargs :ordering)))
    (setf (gethash canonical *admin-registry*)
          (apply #'make-instance 'admin-config
                 :model-name canonical initargs))))

(defun get-admin (model-name)
  "Return the admin-config for MODEL-NAME, or signal an error."
  (let ((canonical (resolve-admin-name model-name)))
    (or (gethash canonical *admin-registry*)
        (error "No admin registered for model ~A" model-name))))

(defmacro define-admin (model-name &body options)
  "Register a model for admin with customization options.

OPTIONS may include:
  (:list-display field1 field2 ...)
  (:list-filter field1 field2 ...)
  (:search-fields field1 field2 ...)
  (:fieldsets (\"Group\" (field1 field2)) ...)
  (:fields field1 field2 ...)
  (:exclude field1 field2 ...)
  (:readonly field1 field2 ...)
  (:per-page n)
  (:ordering field1 -field2 ...)
  (:changeset name)

:CHANGESET names a model-backed changeset to use for the add and edit forms.
Its (:model ...) option chooses the fields, so you cannot combine it with
:FIELDS or :EXCLUDE.

A minus sign puts a field in descending order: (:ordering -pinned title)
lists pinned records first, then sorts by title. :READONLY fields appear on
the form as text and are never accepted from it. :FIELDSETS groups the form's
fields under titles.

The model must already be defined (and its defining file loaded) before
the define-admin form is loaded; otherwise registration signals an error."
  (let ((initargs nil))
    (dolist (opt options)
      (destructuring-bind (key &rest vals) opt
        (case key
          (:per-page
           (push :per-page initargs)
           (push (first vals) initargs))
          (:ordering
           (push :ordering initargs)
           (push `',vals initargs))
          (:changeset
           (push :changeset initargs)
           (push `',(first vals) initargs))
          (:fieldsets
           (push :fieldsets initargs)
           (push `',vals initargs))
          (otherwise
           (push key initargs)
           (push `',vals initargs)))))
    `(register-admin ',model-name ,@(nreverse initargs))))
