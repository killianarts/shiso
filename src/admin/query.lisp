(defpackage #:shiso/admin/query
  (:use #:cl)
  (:local-nicknames (#:models #:shiso/models)
                    (#:reg #:shiso/admin/registry)
                    (#:i18n #:shiso/i18n)
                    (#:internal #:shiso/internal))
  (:export
   ;; Columns
   #:column
   #:column-name
   #:column-slot
   #:column-type
   #:column-field
   #:column-kind
   #:resolve-columns
   #:column-value
   ;; A page of a model's list
   #:admin-list
   #:list-columns
   #:list-items
   #:list-total
   #:list-page
   #:list-pages
   #:list-search
   #:list-order
   #:list-filters
   #:list-references
   #:load-references
   #:list-base
   #:list-order-param
   #:run-list-query
   #:list-href
   #:order-link
   #:order-direction
   ;; Filters
   #:filter
   #:filter-column
   #:filter-options
   #:filter-active
   #:filter-param
   #:option-value
   #:option-label))

(in-package #:shiso/admin/query)

;;;; The query behind a model's list page: search, filters, ordering and
;;;; pagination. Nothing here renders HTML.
;;;;
;;;; Every column name in the SQL comes from the model's own metadata, and
;;;; every value from the request is a bound parameter. A request parameter
;;;; picks among the columns and options that the model offers. It never names
;;;; a column itself, and it is never interned.

;;; ----------------------------------------------------------------------
;;; Columns.

(defstruct (column (:constructor make-column (name slot sql type field kind)))
  "A column of a model that the admin may show, sort or filter by."
  name   ; string -- lower case, as in URLs
  slot   ; symbol -- the slot of the record
  sql    ; string -- the name of the database column
  type   ; the Mito column type
  field  ; the model's slot-metadata, or NIL for a column that Mito adds
  kind)  ; :boolean, :choice, :foreign-key, :text or :other

(defun column-kind-of (field type)
  (cond ((null field) :other)
        ((models:field-choices field) :choice)
        ((models:field-foreign-key field) :foreign-key)
        ((eq (let ((inner (models:unwrap-col-type type)))
               (if (consp inner) (first inner) inner))
             :boolean)
         :boolean)
        ((eq (models:column-value-type type) 'string) :text)
        (t :other)))

(defun find-column (model-name name)
  "The column of MODEL-NAME that NAME, a string, names, or NIL."
  (let* ((class (models:model-class model-name))
         (slot (find name (mito.class:table-column-slots class)
                     :key (lambda (slot) (symbol-name (c2mop:slot-definition-name slot)))
                     :test #'string-equal)))
    (when slot
      (let* ((slot-name (c2mop:slot-definition-name slot))
             (field (reg:find-admin-field model-name (symbol-name slot-name)))
             (type (mito.class:table-column-type slot)))
        (make-column (string-downcase (symbol-name slot-name))
                     slot-name
                     (mito.class:table-column-name slot)
                     type
                     field
                     (column-kind-of field type))))))

(defun resolve-columns (model-name names)
  "The columns for NAMES, symbols or strings. Signal an error for a name that
MODEL-NAME has no column for."
  (mapcar (lambda (name)
            (or (find-column model-name (string name))
                (error "The model ~A has no column ~A." model-name name)))
          names))

(defun column-value (item column)
  "The value that the record ITEM holds for COLUMN, and true when it has one."
  (if (slot-boundp item (column-slot column))
      (values (slot-value item (column-slot column)) t)
      (values nil nil)))

;;; ----------------------------------------------------------------------
;;; Request parameters.

(defun param (params name)
  "The string that PARAMS, an alist of (name . value), holds for NAME, or NIL."
  (let ((value (cdr (assoc name params :test #'string=))))
    (and (stringp value) value)))

(defun filter-param (column)
  "The name of the query parameter that filters by COLUMN."
  (concatenate 'string "filter-" (column-name column)))

(defparameter *max-search-length* 200
  "The longest search text that the list uses.")

(defun search-text (params)
  "The text to search for, trimmed, or NIL when there is none."
  (let* ((raw (or (param params "q") ""))
         (text (string-trim '(#\Space #\Tab #\Newline #\Return)
                            (subseq raw 0 (min (length raw) *max-search-length*)))))
    (and (plusp (length text)) text)))

(defun page-number (params)
  "The requested page number. A value that is not a number gives 1, and a
number too big to count is a very large page, which the caller clamps."
  (let ((raw (param params "page")))
    (cond ((not (and raw (plusp (length raw)) (every #'digit-char-p raw))) 1)
          ((> (length raw) 18) (expt 10 18))
          (t (max 1 (parse-integer raw))))))

;;; ----------------------------------------------------------------------
;;; SQL.

(defun driver-type ()
  (dbi:connection-driver-type mito:*connection*))

(defun quote-identifier (name)
  "NAME as a quoted SQL identifier: in backticks for MySQL, else in double
quotes."
  (let ((quote (if (eq (driver-type) :mysql) "`" "\"")))
    (format nil "~A~A~A" quote
            (cl-ppcre:regex-replace-all (cl-ppcre:quote-meta-chars quote) name
                                        (format nil "~A~A" quote quote))
            quote)))

(defparameter *like-escape* #\!
  "The character that escapes a wild card in the search pattern. A backslash
would mean different things to different databases.")

(defun escape-like (text)
  "TEXT with the characters that LIKE treats as wild cards, and the escape
character itself, escaped, to match with ESCAPE '!'."
  (with-output-to-string (out)
    (loop :for char :across text
          :do (when (member char (list #\% #\_ *like-escape*))
                (write-char *like-escape* out))
              (write-char char out))))

(defun search-clause (columns text)
  "The SQL for a case-insensitive match of TEXT against COLUMNS, and its
binds, or NIL when there is nothing to match."
  (when (and text columns)
    (let ((pattern (format nil "%~A%" (escape-like text))))
      (values
       (format nil "(~{~A~^ OR ~})"
               (mapcar (lambda (column)
                         (format nil "LOWER(~A) LIKE LOWER(?) ESCAPE '~A'"
                                 (quote-identifier (column-sql column))
                                 *like-escape*))
                       columns))
       (mapcar (constantly pattern) columns)))))

(defun bind-boolean (value)
  "VALUE, true or false, as the connected database takes a boolean."
  (mito.conversion:convert-for-driver-type (driver-type) :boolean value))

;;; ----------------------------------------------------------------------
;;; Filters. A filter offers a few options, each with a value for the URL and a
;;; value to bind. A request that names an option that is not offered is
;;; ignored: it is no reason to fail.

(defstruct (filter (:constructor make-filter (column options active)))
  column    ; the column
  options   ; a list of options, plists of :value :label :bind
  active)   ; the option that the request chose, or NIL

(defun option-value (option) (getf option :value))
(defun option-label (option) (getf option :label))

(defparameter *max-filter-values* 50
  "The most distinct values that a filter on a plain column offers.")

(defun localized (label)
  "LABEL, translated when it names a message."
  (if (and (stringp label) (i18n:fluent-id-p label))
      (i18n:translate label :default label)
      label))

(defun boolean-options ()
  (list (list :value "1" :bind (bind-boolean t)
              :label (i18n:translate "admin-yes" :default "Yes"))
        (list :value "0" :bind (bind-boolean nil)
              :label (i18n:translate "admin-no" :default "No"))))

(defun choice-options (column)
  (mapcar (lambda (choice)
            (let ((value (shiso/changesets:choice-value-string (car choice))))
              (list :value value :bind value :label (localized (cdr choice)))))
          (models:field-choices (column-field column))))

(defun foreign-key-options (column)
  (let ((class (models:model-class (models:field-foreign-key (column-field column)))))
    (when class
      (mapcar (lambda (record)
                (list :value (princ-to-string (mito:object-id record))
                      :bind (mito:object-id record)
                      :label (models:record-label record)))
              (mito:select-dao class (sxql:order-by :id))))))

(defun distinct-options (model-name column)
  "The distinct values that the database holds for COLUMN, as options."
  (let* ((table (quote-identifier (mito.class:table-name (models:model-class model-name))))
         (sql (quote-identifier (column-sql column)))
         (rows (mito:retrieve-by-sql
                (format nil "SELECT DISTINCT ~A FROM ~A WHERE ~A IS NOT NULL ORDER BY ~A LIMIT ~D"
                        sql table sql sql *max-filter-values*))))
    ;; A blank value has no link to follow, because an empty parameter means
    ;; no filter.
    (loop :for row :in rows
          :for value := (second row)
          :unless (equal (princ-to-string value) "")
            :collect (list :value (princ-to-string value) :bind value
                           :label (princ-to-string value)))))

(defun options-for (model-name column)
  "The options that a filter on COLUMN offers."
  (ecase (column-kind column)
    (:boolean (boolean-options))
    (:choice (choice-options column))
    (:foreign-key (foreign-key-options column))
    ((:text :other) (distinct-options model-name column))))

(defun build-filter (model-name column params)
  (let* ((options (options-for model-name column))
         (wanted (param params (filter-param column)))
         (active (and wanted (plusp (length wanted))
                      (find wanted options :key #'option-value :test #'string=))))
    (make-filter column options active)))

(defun filter-clause (filters)
  "The SQL that the active FILTERS imply, and its binds."
  (let ((clauses '()) (binds '()))
    (dolist (filter filters)
      (when (filter-active filter)
        (push (format nil "~A = ?" (quote-identifier (column-sql (filter-column filter))))
              clauses)
        (push (getf (filter-active filter) :bind) binds)))
    (values (nreverse clauses) (nreverse binds))))

;;; ----------------------------------------------------------------------
;;; Ordering.

(defun same-column-p (a b)
  (string= (column-name a) (column-name b)))

(defun default-order (model-name config)
  "The sort that CONFIG's :ORDERING names, as (column . direction) conses."
  (loop :for term :in (reg:admin-ordering config)
        :collect (multiple-value-bind (name direction) (reg:ordering-term term)
                   (cons (find-column model-name name) direction))))

(defun requested-order (params columns)
  "The sort that ?o= asks for, as ((column . direction)) and the parameter, or
NIL when it is absent or names no displayed column."
  (let ((raw (param params "o")))
    (when (and raw (plusp (length raw)))
      (let* ((descending (char= (char raw 0) #\-))
             (name (if descending (subseq raw 1) raw))
             (column (find name columns :key #'column-name :test #'string=)))
        (when column
          (values (list (cons column (if descending :desc :asc)))
                  raw))))))

(defun order-sql (terms id-column)
  "ORDER BY for TERMS, ending with the id so that pages stay stable."
  (format nil "ORDER BY ~{~A~^, ~}"
          (mapcar (lambda (term)
                    (format nil "~A ~A" (quote-identifier (column-sql (car term)))
                            (if (eq (cdr term) :desc) "DESC" "ASC")))
                  (if (find id-column terms :key #'car :test #'same-column-p)
                      terms
                      (append terms (list (cons id-column :asc)))))))

;;; ----------------------------------------------------------------------
;;; The list.

(defstruct (admin-list (:conc-name list-))
  model-name
  base         ; the path of the list, without a query
  columns      ; the columns to show
  items        ; the records on this page
  total        ; how many records match
  page pages
  per-page
  search       ; the text searched for, or NIL
  order        ; the effective sort: a list of (column . :asc|:desc)
  order-param  ; the ?o= value in use, or NIL
  filters      ; a list of FILTERs
  references)  ; a hash table: a column's name to a table of id -> record

(defun order-direction (list column)
  "How LIST is sorted by COLUMN, when COLUMN is the first sort: :ASC or :DESC.
NIL when the list is sorted by something else first."
  (let ((term (first (list-order list))))
    (and term (same-column-p (car term) column) (cdr term))))

(defun load-references (model-name columns items)
  "For each foreign-key column of COLUMNS, the records that ITEMS point to,
read in one query for each column. Return a hash table keyed by column name."
  (declare (ignorable model-name))
  (let ((tables (make-hash-table :test 'equal)))
    (when (and items mito:*connection*)
      (dolist (column columns)
        (when (eq (column-kind column) :foreign-key)
          (let* ((class (models:model-class (models:field-foreign-key (column-field column))))
                 (ids (remove-duplicates
                       (loop :for item :in items
                             :for id := (column-value item column)
                             :when id :collect id)))
                 (table (make-hash-table :test 'equal)))
            (when (and class ids)
              (dolist (record (mito:select-dao class (sxql:where (list :in :id ids))))
                (setf (gethash (mito:object-id record) table) record)))
            (setf (gethash (column-name column) tables) table)))))
    tables))

(defun run-list-query (model-name config params columns base)
  "Run the query for the list page of MODEL-NAME, and return an ADMIN-LIST.
PARAMS is the request's query, an alist of (name . value). COLUMNS are the
columns to show. BASE is the path of the list page."
  (let* ((class (models:model-class model-name))
         (table (quote-identifier (mito.class:table-name class)))
         (id (find-column model-name "id"))
         (filter-columns (resolve-columns model-name (reg:admin-list-filter config)))
         (filters (mapcar (lambda (column) (build-filter model-name column params))
                          filter-columns))
         (search-columns (resolve-columns model-name (reg:admin-search-fields config)))
         (text (and search-columns (search-text params)))
         (per-page (reg:admin-per-page config)))
    (multiple-value-bind (requested order-param) (requested-order params columns)
      (let ((order (or requested (default-order model-name config)
                       (list (cons id :asc)))))
        (multiple-value-bind (search-sql search-binds) (search-clause search-columns text)
          (multiple-value-bind (filter-sql filter-binds) (filter-clause filters)
            (let* ((clauses (append (and search-sql (list search-sql)) filter-sql))
                   (binds (append search-binds filter-binds))
                   (where (if clauses
                              (format nil " WHERE ~{~A~^ AND ~}" clauses)
                              ""))
                   (total (or (getf (first (mito:retrieve-by-sql
                                            (format nil "SELECT COUNT(*) AS ~A FROM ~A~A"
                                                    (quote-identifier "count") table where)
                                            :binds binds))
                                    :count)
                              0))
                   (pages (max 1 (ceiling total per-page)))
                   (page (min (page-number params) pages))
                   (items (mito:select-by-sql
                           class
                           (format nil "SELECT * FROM ~A~A ~A LIMIT ? OFFSET ?"
                                   table where (order-sql order id))
                           :binds (append binds
                                          (list per-page (* per-page (1- page)))))))
              (make-admin-list :model-name model-name :base base :columns columns
                               :items items :total total :page page :pages pages
                               :per-page per-page :search text
                               :order order :order-param order-param
                               :filters filters
                               :references (load-references model-name columns items)))))))))

;;; ----------------------------------------------------------------------
;;; Links. A link keeps the search, the sort and the filters that are in use,
;;; and changes the parts that you name. A new search, sort or filter starts
;;; again at the first page.

(defun encode (string)
  (quri:url-encode string))

(defun list-href (list &key page (search nil search-p) (order nil order-p)
                         (filter nil filter-p) (filter-value nil))
  "The URL of LIST's page PAGE, keeping its search, sort and filters.
SEARCH and ORDER replace the search text and the ?o= sort when given. FILTER
is a column, with FILTER-VALUE its new value, a string or NIL for none."
  (let ((parts '()))
    (flet ((add (name value)
             (when (and value (plusp (length value)))
               (push (format nil "~A=~A" name (encode value)) parts))))
      (add "q" (if search-p search (list-search list)))
      (add "o" (if order-p order (list-order-param list)))
      (dolist (f (list-filters list))
        (add (filter-param (filter-column f))
             (if (and filter-p (same-column-p (filter-column f) filter))
                 filter-value
                 (and (filter-active f) (option-value (filter-active f))))))
      (when (and page (> page 1))
        (add "page" (princ-to-string page))))
    (format nil "~A~@[?~{~A~^&~}~]" (list-base list) (nreverse parts))))

(defun order-link (list column)
  "The URL that sorts LIST by COLUMN, ascending, or descending when it is
already sorted by COLUMN ascending."
  (list-href list :order (if (eq (order-direction list column) :asc)
                             (format nil "-~A" (column-name column))
                             (column-name column))))
