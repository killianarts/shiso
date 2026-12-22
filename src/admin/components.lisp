(defpackage #:shiso/admin/components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:models #:shiso/models)
                    (#:internal #:shiso/internal)
                    (#:cs #:shiso/changesets)
                    (#:i18n #:shiso/i18n)
                    (#:reg #:shiso/admin/registry)
                    (#:query #:shiso/admin/query)
                    (#:uploads #:shiso/uploads))
  (:import-from #:shiso/components
                #:ac-csrf-input)
  (:export
   #:ac-admin-page
   #:ac-admin-table
   #:ac-admin-nav
   #:ac-admin-notice
   #:ac-admin-list
   #:ac-admin-errors
   #:ac-admin-field
   #:ac-admin-form
   #:delete-form
   #:format-display-value
   #:column-label
   #:notice-message))

(in-package #:shiso/admin/components)

;;;; Display values. A list cell and a read-only field show a value the same
;;;; way, so both call FORMAT-DISPLAY-VALUE.

(defparameter *empty* "—"
  "What the admin shows for a value that a record does not have.")

(defun column-label (model-name column)
  "The localized heading for COLUMN, a column of the model called MODEL-NAME."
  (let ((field (query:column-field column)))
    (if field
        (i18n:translate (i18n:message-id model-name (models:field-name field))
                        :default (models:field-verbose-name field))
        (i18n:translate (i18n:message-id model-name (query:column-name column))
                        :default (internal:humanize-symbol (query:column-slot column))))))

(defun format-timestamp (timestamp date-only)
  (local-time:format-timestring
   nil timestamp
   :timezone local-time:*default-timezone*
   :format (if date-only
               '(:year "-" (:month 2) "-" (:day 2))
               '(:year "-" (:month 2) "-" (:day 2) " " (:hour 2) ":" (:min 2)))))

(defun choice-label (column value)
  "The localized label of the choice that VALUE stores, else VALUE as text."
  (let* ((text (shiso/changesets:choice-value-string value))
         (choice (find text (models:field-choices (query:column-field column))
                       :key (lambda (choice) (shiso/changesets:choice-value-string (car choice)))
                       :test #'string=)))
    (if choice
        (let ((label (cdr choice)))
          (if (and (stringp label) (i18n:fluent-id-p label))
              (i18n:translate label :default label)
              label))
        text)))

(defun foreign-key-display (column value references)
  "The label of the record that VALUE, an id, names, and the URL of its admin
page when its model has one. Return the id itself when the record is gone."
  (let* ((target (models:field-foreign-key (query:column-field column)))
         (table (and references (gethash (query:column-name column) references)))
         (record (and table (gethash value table))))
    (cond ((null record) (princ-to-string value))
          (t (values (models:record-label record)
                     (let ((name (models:get-model-name target)))
                       (and name
                            (gethash name reg:*admin-registry*)
                            (shiso/utils:url "shiso-admin:model-instance-rebuild"
                                             :model (string-downcase (symbol-name name))
                                             :id value))))))))

(defun file-display (value)
  "The file name of the stored file VALUE, and the URL that serves it."
  (values (let ((slash (position #\/ value :from-end t)))
            (if slash (subseq value (1+ slash)) value))
          (ignore-errors (uploads:upload-url value))))

(defun format-display-value (column value &key (boundp t) references)
  "VALUE, held by a record for COLUMN, as text to show. A second value is a URL
when the text should link to one. BOUNDP is false for a record that does not
have a value yet. REFERENCES is the table that RUN-LIST-QUERY loads."
  (let ((kind (query:column-kind column))
        (field (query:column-field column)))
    (cond
      ((not boundp) *empty*)
      ((and field (eq (models:field-widget field) :password)) "••••••••")
      ((eq kind :boolean) (if value
                              (i18n:translate "admin-yes" :default "Yes")
                              (i18n:translate "admin-no" :default "No")))
      ((null value) *empty*)
      ((eq kind :choice) (choice-label column value))
      ((eq kind :foreign-key) (foreign-key-display column value references))
      ((and (stringp value) (zerop (length value))) *empty*)
      ((and field (eq (models:field-widget field) :file) (stringp value))
       (file-display value))
      ((typep value 'local-time:timestamp)
       (format-timestamp value (eq (models:unwrap-col-type (query:column-type column)) :date)))
      ((typep value '(or float ratio)) (internal:format-decimal value))
      ((eq value t) (i18n:translate "admin-yes" :default "Yes"))
      (t (princ-to-string value)))))

;;;; Notices. The address says only which notice to show, never its text.

(defparameter *notices*
  '(("created" "admin-notice-created" "Created.")
    ("saved" "admin-notice-saved" "Saved.")
    ("deleted" "admin-notice-deleted" "Deleted."))
  "The notices that ?notice= may ask for: a name, a message id and its text.")

(defun notice-message (name)
  "The localized text of the notice called NAME, or NIL when there is no such
notice. NAME is a string from the address; it is only compared."
  (let ((entry (and (stringp name) (assoc name *notices* :test #'string=))))
    (and entry (i18n:translate (second entry) :default (third entry)))))

(ah:define-component ac-admin-notice (&key message children)
  (declare (ignore children))
  (when message
    (ah:</> (div :class "flash-success admin-notice" :role "status" message))))

;;;; The page.

(defun model-link (name)
  (shiso/utils:url "shiso-admin:model-instance-list" :model (string-downcase name)))

(defun nav-items (model-names active)
  (loop :for name :in model-names
        :for current := (and active (string-equal active (string name)))
        :collect (ah:</> (li (a :href (model-link name)
                               :class (when current "active")
                               :aria-current (when current "page")
                               (string-capitalize name))))))

(ah:define-component ac-admin-nav (&key model-names active)
  (let ((brand (i18n:translate "admin-nav-title" :default "Admin")))
    (ah:</>
     (nav :class "admin-nav"
       (div :class "admin-nav-header"
         (a :href (shiso/utils:url "shiso-admin:index") (strong brand)))
       ;; Below 768px the menu folds into a <details>, which needs no script.
       ;; Above it, the same links show as a plain list.
       (details :class "admin-nav-menu"
         (summary (i18n:translate "admin-menu" :default "Models"))
         (ul :class "admin-nav-list" (nav-items model-names active)))
       (ul :class "admin-nav-list admin-nav-wide" (nav-items model-names active))
       ;; Signing out changes the session, so it's a POST with the CSRF token.
       (form :class "admin-logout" :method "POST" :action shiso/auth/guards:*logout-url*
         (ac-csrf-input)
         (button :type "submit"
           (i18n:translate "admin-sign-out" :default "Sign out")))))))

(defparameter *admin-css* "
*, *::before, *::after { box-sizing: border-box; }
body { font-family: system-ui, sans-serif; margin: 0; display: flex; min-height: 100vh; }
a { color: #2563eb; }
.admin-nav { width: 220px; background: #1a1a2e; color: #eee; padding: 1rem; flex-shrink: 0; }
.admin-nav-header { margin-bottom: 1.5rem; }
.admin-nav-header a { color: #eee; text-decoration: none; font-size: 1.25rem; }
.admin-nav-list { list-style: none; padding: 0; margin: 0; }
.admin-nav-list li { margin-bottom: 0.5rem; }
.admin-nav-list a { color: #ccc; text-decoration: none; display: block; padding: 0.25rem 0.5rem; border-radius: 4px; }
.admin-nav-list a:hover { color: #fff; }
.admin-nav-list a.active { color: #fff; background: #33335c; font-weight: 600; }
.admin-nav-menu { display: none; }
.admin-nav-menu summary { cursor: pointer; padding: 0.25rem 0; color: #ccc; }
.admin-logout { margin: 1.5rem 0 0; border-top: 1px solid #33335c; padding-top: 1rem; }
.admin-logout button { font: inherit; color: #ccc; background: none; border: 0; border-radius: 4px; padding: 0.25rem 0.5rem; cursor: pointer; }
.admin-logout button:hover { color: #fff; }
.admin-content { flex: 1; min-width: 0; padding: 2rem; }
.admin-header { margin-bottom: 1.5rem; display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap; }
.admin-header h1 { margin: 0; }
.admin-toolbar { display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap; margin-bottom: 1rem; }
.admin-search { display: flex; gap: 0.5rem; flex-wrap: wrap; }
.admin-search input[type=search] { padding: 0.5rem; border: 1px solid #ccc; border-radius: 4px; min-width: 14rem; }
.admin-list-layout { display: flex; gap: 1.5rem; align-items: flex-start; }
.admin-list-main { flex: 1; min-width: 0; order: 1; }
.admin-filters { width: 14rem; flex-shrink: 0; order: 2; }
.admin-filter { margin-bottom: 1rem; }
.admin-filter h3 { font-size: 0.875rem; margin: 0 0 0.25rem; text-transform: uppercase; color: #555; }
.admin-filter ul { list-style: none; padding: 0; margin: 0; }
.admin-filter a { display: block; padding: 0.125rem 0.5rem; text-decoration: none; border-left: 3px solid transparent; }
.admin-filter a.active { font-weight: 600; border-left-color: #3b82f6; background: #eff6ff; }
.admin-table-wrap { overflow-x: auto; }
table.admin-table { width: 100%; border-collapse: collapse; }
.admin-table th, .admin-table td { padding: 0.5rem 1rem; text-align: left; border-bottom: 1px solid #ddd; }
.admin-table th { background: #f5f5f5; font-weight: 600; white-space: nowrap; }
.admin-table th a { color: inherit; text-decoration: none; }
.admin-table th a:hover { text-decoration: underline; }
.admin-table tr:hover { background: #fafafa; }
.admin-row-actions { white-space: nowrap; }
.admin-empty { padding: 2rem 1rem; text-align: center; color: #666; border: 1px dashed #ccc; border-radius: 4px; }
.admin-pagination { display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap; margin-top: 1rem; color: #555; }
.admin-pagination .pages { display: flex; gap: 0.5rem; align-items: center; }
.admin-pagination .disabled { color: #aaa; }
.form-group { margin-bottom: 1rem; }
.form-group label, .form-label { display: block; font-weight: 600; margin-bottom: 0.25rem; }
.form-group input, .form-group textarea, .form-group select { width: 100%; padding: 0.5rem; border: 1px solid #ccc; border-radius: 4px; }
.form-group textarea { min-height: 120px; }
.form-group input[type=checkbox] { width: auto; margin-right: 0.5rem; }
.form-readonly .readonly-value { padding: 0.5rem 0; color: #333; }
.admin-fieldset { border: 1px solid #ddd; border-radius: 4px; margin: 0 0 1.5rem; padding: 1rem; }
.admin-fieldset legend { font-weight: 600; padding: 0 0.5rem; }
.has-errors input, .has-errors textarea, .has-errors select { border-color: #e53e3e; }
.field-errors { list-style: none; padding: 0; margin: 0.25rem 0 0; color: #e53e3e; font-size: 0.875rem; }
.help-text { color: #666; font-size: 0.875rem; margin: 0.25rem 0 0; }
.btn { display: inline-block; padding: 0.5rem 1rem; border: none; border-radius: 4px; cursor: pointer; text-decoration: none; font-size: 0.875rem; }
.btn-primary { background: #3b82f6; color: #fff; }
.btn-primary:hover { background: #2563eb; }
.btn-secondary { background: #e5e7eb; color: #111; }
.btn-danger { background: #e53e3e; color: #fff; }
.btn-danger:hover { background: #c53030; }
.flash-success { background: #c6f6d5; color: #22543d; padding: 0.75rem 1rem; border-radius: 4px; margin-bottom: 1rem; }
.flash-error { background: #fed7d7; color: #742a2a; padding: 0.75rem 1rem; border-radius: 4px; margin-bottom: 1rem; }
.admin-actions { display: flex; gap: 0.5rem; }
.delete-form { display: inline; margin: 0; }
.admin-form-actions { display: flex; gap: 0.5rem; align-items: center; margin-top: 1rem; }
@media (max-width: 767px) {
  body { flex-direction: column; }
  .admin-nav { width: 100%; padding: 0.75rem 1rem; }
  .admin-nav-header { margin-bottom: 0.5rem; }
  .admin-nav-menu { display: block; }
  .admin-nav-wide { display: none; }
  .admin-logout { margin-top: 0.5rem; padding-top: 0.5rem; }
  .admin-content { padding: 1rem; }
  .admin-list-layout { flex-direction: column; }
  .admin-filters { width: 100%; order: 1; }
  .admin-list-main { width: 100%; order: 2; }
}
")

(ah:define-component ac-admin-page (&key title model-names active notice children)
  (let ((names (or model-names nil)))
    (ah:</>
     (html :lang (i18n:locale-html-lang (i18n:current-locale))
       (head
         (meta :charset "utf-8")
         (meta :name "viewport"
           :content "width=device-width, initial-scale=1")
         (title (i18n:translate "admin-page-title"
                                :title title
                                :default (format nil "~A — Admin" title)))
         (style *admin-css*))
       (body
         (ac-admin-nav :model-names names :active active)
         (div :class "admin-content"
           (ac-admin-notice :message notice)
           (div :class "admin-header"
             (h1 title))
           children))))))

;;;; The list.

(defun sort-indicator (list column)
  (case (query:order-direction list column)
    (:asc " ▲")
    (:desc " ▼")))

(defun column-headers (list model-name)
  (loop :for column :in (query:list-columns list)
        :for direction := (query:order-direction list column)
        :collect (ah:</>
                  (th :aria-sort (case direction (:asc "ascending") (:desc "descending"))
                    (a :href (query:order-link list column) :class "sort-link"
                      (column-label model-name column)
                      (sort-indicator list column))))))

(defun table-cells (list item)
  (loop :for column :in (query:list-columns list)
        :collect (multiple-value-bind (value boundp) (query:column-value item column)
                   (multiple-value-bind (text href)
                       (format-display-value column value
                                             :boundp boundp
                                             :references (query:list-references list))
                     (if href
                         (ah:</> (td (a :href href text)))
                         (ah:</> (td text)))))))

(defun delete-form (action)
  "A form that deletes a record after the user confirms."
  (ah:</>
   (form :class "delete-form" :method "POST" :action action
     :data-confirm (i18n:translate "admin-delete-confirm"
                                   :default "Delete this record? This cannot be undone.")
     :onsubmit "return confirm(this.dataset.confirm)"
     (ac-csrf-input)
     (button :type "submit" :class "btn btn-danger"
       (i18n:translate "admin-delete" :default "Delete")))))

(defun table-rows (list model-name)
  (loop :for item :in (query:list-items list)
        :for id := (mito:object-id item)
        :collect (ah:</>
                  (tr (table-cells list item)
                      (td :class "admin-row-actions"
                        (a :href (shiso/utils:url "shiso-admin:model-instance-rebuild"
                                                  :model model-name :id id)
                           :class "btn btn-primary"
                          (i18n:translate "admin-edit" :default "Edit"))
                        " "
                        (delete-form (shiso/utils:url "shiso-admin:model-instance-delete"
                                                      :model model-name :id id)))))))

(ah:define-component ac-admin-table (&key list model-name children)
  (declare (ignore children))
  (ah:</>
   (div :class "admin-table-wrap"
     (table :class "admin-table"
       (thead (tr (column-headers list model-name)
                  (th (i18n:translate "admin-actions" :default "Actions"))))
       (tbody (table-rows list model-name))))))

(ah:define-component ac-admin-search (&key list children)
  (declare (ignore children))
  (ah:</>
   (form :class "admin-search" :method "GET" :action (query:list-base list) :role "search"
     (input :type "search" :name "q" :value (query:list-search list)
       :aria-label (i18n:translate "admin-search" :default "Search"))
     (when (query:list-order-param list)
       (ah:</> (input :type "hidden" :name "o" :value (query:list-order-param list))))
     (loop :for filter :in (query:list-filters list)
           :when (query:filter-active filter)
             :collect (ah:</> (input :type "hidden"
                                :name (query:filter-param (query:filter-column filter))
                                :value (query:option-value (query:filter-active filter)))))
     (button :type "submit" :class "btn btn-primary"
       (i18n:translate "admin-search" :default "Search"))
     (when (query:list-search list)
       (ah:</> (a :href (query:list-href list :search "") :class "btn btn-secondary"
                 (i18n:translate "admin-search-clear" :default "Clear")))))))

(defun filter-links (list filter)
  (let ((column (query:filter-column filter)))
    (cons (ah:</> (li (a :href (query:list-href list :filter column :filter-value nil)
                        :class (unless (query:filter-active filter) "active")
                        (i18n:translate "admin-filter-all" :default "All"))))
          (loop :for option :in (query:filter-options filter)
                :collect (ah:</>
                          (li (a :href (query:list-href list :filter column
                                                             :filter-value (query:option-value option))
                               :class (when (eq option (query:filter-active filter)) "active")
                               (query:option-label option))))))))

(ah:define-component ac-admin-filters (&key list model-name children)
  (declare (ignore children))
  (when (query:list-filters list)
    (ah:</>
     (aside :class "admin-filters"
       (loop :for filter :in (query:list-filters list)
             :collect (ah:</>
                       (div :class "admin-filter"
                         (h3 (i18n:translate "admin-filter-by"
                                             :column (column-label model-name (query:filter-column filter))
                                             :default (format nil "By ~A"
                                                              (column-label model-name
                                                                            (query:filter-column filter)))))
                         (ul (filter-links list filter)))))))))

(defun page-link (list page label current-p)
  "A link to PAGE of LIST, or plain text when it would stay on the same page."
  (if current-p
      (ah:</> (span :class "disabled" label))
      (ah:</> (a :href (query:list-href list :page page) label))))

(ah:define-component ac-admin-pagination (&key list children)
  (declare (ignore children))
  (let ((page (query:list-page list))
        (pages (query:list-pages list))
        (total (query:list-total list)))
    (ah:</>
     (nav :class "admin-pagination"
       :aria-label (i18n:translate "admin-pagination" :default "Pages")
       (span :class "count"
         (i18n:translate "admin-records" :count total
                                         :default (format nil "~D record~:P" total)))
       (when (> pages 1)
         (ah:</>
          (span :class "pages"
            (page-link list 1 (i18n:translate "admin-first" :default "« First") (= page 1))
            (page-link list (1- page) (i18n:translate "admin-previous" :default "‹ Previous")
                       (= page 1))
            (span (i18n:translate "admin-page-of" :page page :pages pages
                                                  :default (format nil "Page ~D of ~D" page pages)))
            (page-link list (1+ page) (i18n:translate "admin-next" :default "Next ›")
                       (= page pages))
            (page-link list pages (i18n:translate "admin-last" :default "Last »")
                       (= page pages)))))))))

(ah:define-component ac-admin-list (&key list model-name searchp children)
  "The search bar, filters, table and pages of LIST, a result of RUN-LIST-QUERY.
SEARCHP is true when the model has search fields."
  (declare (ignore children))
  (let ((filtering (or (query:list-search list)
                       (some #'query:filter-active (query:list-filters list)))))
    (ah:</>
     (div :class "admin-list"
       (div :class "admin-toolbar"
         (when searchp
           (ac-admin-search :list list)))
       (div :class "admin-list-layout"
         (ac-admin-filters :list list :model-name model-name)
         (div :class "admin-list-main"
           (if (zerop (query:list-total list))
               (ah:</>
                (div :class "admin-empty"
                  (p (if filtering
                         (i18n:translate "admin-no-matches"
                                         :default "No records match your search or filters.")
                         (i18n:translate "admin-empty" :default "There are no records yet.")))
                  (when filtering
                    (ah:</> (a :href (query:list-base list)
                              (i18n:translate "admin-filters-clear"
                                              :default "Show all records"))))))
               (ac-admin-table :list list :model-name model-name))
           (ac-admin-pagination :list list)))))))

;;;; Forms. These render any changeset from its field contexts, so the admin
;;;; needs no markup of its own per model.

(ah:define-component ac-admin-errors (&key errors class children)
  (declare (ignore children))
  (when errors
    (ah:</> (ul :class class
              (loop :for message :in errors
                    :collect (ah:</> (li message)))))))

(defun input-type (widget)
  "The type= of the <input> for WIDGET."
  (case widget
    ((:email :url :number :date :datetime-local)
     (string-downcase (symbol-name widget)))
    (t "text")))

(defun control (field)
  "The form control for FIELD, a plist from SHISO:FIELD-CONTEXT."
  (let ((name (getf field :name-string))
        (value (getf field :value))
        (widget (getf field :widget))
        (max-length (getf field :max-length)))
    (case widget
      (:textarea
       (ah:</> (textarea :name name :id name :maxlength max-length value)))
      (:checkbox
       (ah:</> (input :type "checkbox" :name name :id name
                 :checked (getf field :checkedp))))
      (:select
       (ah:</> (select :name name :id name
                 (option :value "" "---")
                 (loop :for choice :in (getf field :choices)
                       :collect (ah:</>
                                 (option :value (getf choice :value)
                                   :selected (getf choice :selectedp)
                                   (getf choice :label)))))))
      ;; A file control is never prefilled. The page shows the stored file,
      ;; and an optional one may be removed.
      (:file
       (let ((key (getf field :current-value))
             (url (getf field :current-url))
             (clear-name (getf field :clear-name)))
         (ah:</>
          (div :class "file-control"
            (when key
              (ah:</> (p :class "file-current"
                        (i18n:translate "admin-file-current" :default "Current file:")
                        " "
                        (if url
                            (ah:</> (a :href url key))
                            key))))
            (when clear-name
              (ah:</> (label :class "file-clear" :for clear-name
                        (input :type "checkbox" :name clear-name :id clear-name
                          :checked (getf field :clear-checkedp))
                        (i18n:translate "admin-file-clear" :default "Remove this file"))))
            (input :type "file" :name name :id name)))))
      ;; A password is never sent back to the page.
      (:password
       (ah:</> (input :type "password" :name name :id name)))
      (:hidden
       (ah:</> (input :type "hidden" :name name :id name :value value)))
      (t
       (ah:</> (input :type (input-type widget) :name name :id name
                 :value value
                 :maxlength max-length
                 ;; Without a step, browsers reject a time with seconds, and
                 ;; a number with a fraction.
                 :step (cond ((eq widget :datetime-local) "1")
                             ((and (eq widget :number)
                                   (eq (getf field :type) :decimal))
                              "any"))))))))

(defun readonly-row (field)
  "A field that the form shows and never accepts: its label and its value.
FIELD is the plist that READONLY-CONTEXT builds."
  (let ((name (getf field :name-string))
        (href (getf field :href))
        (display (getf field :display)))
    (ah:</>
     (div :class "form-group form-readonly" :id (concatenate 'string "form-row-" name)
       (div :class "form-label" (getf field :label))
       (div :class "readonly-value"
         (if href
             (ah:</> (a :href href display))
             display))))))

(ah:define-component ac-admin-field (&key field children)
  "One field with its label, help text and errors."
  (declare (ignore children))
  (let* ((name (getf field :name-string))
         (errors (getf field :errors))
         (help (getf field :help-text))
         (widget (getf field :widget))
         (row-id (concatenate 'string "form-row-" name))
         (row-class (if errors "form-group has-errors" "form-group"))
         (help-block (when help
                       (ah:</> (p :class "help-text" help))))
         (error-block (ah:</> (ac-admin-errors :class "field-errors"
                                               :errors errors))))
    (cond
      ((getf field :readonly) (readonly-row field))
      (t
       (case widget
         ;; A hidden input has no label, but its errors must still show.
         (:hidden (ah:</> (<> (control field) error-block)))
         (:checkbox
          (ah:</> (div :class row-class :id row-id
                    (label (control field) (getf field :label))
                    help-block
                    error-block)))
         (t
          (ah:</> (div :class row-class :id row-id
                    (label :for name (getf field :label))
                    (control field)
                    help-block
                    error-block))))))))

(defun field-groups (fields fieldsets)
  "Arrange FIELDS, plists with a :NAME-STRING, as the list of groups that
FIELDSETS, a list of (title (name ...)), asks for. A group is (title . fields)
and its title is NIL when it has none. Editable fields that no fieldset names
come last, as do readonly fields, so that no field you declare is left off the
form."
  (if (null fieldsets)
      (list (cons nil fields))
      (let ((used '()))
        (append
         (loop :for (title names) :in fieldsets
               :collect (cons title
                              (loop :for name :in names
                                    :for text := (string-downcase (string name))
                                    :for field := (find text fields
                                                        :key (lambda (f) (getf f :name-string))
                                                        :test #'string=)
                                    :unless field
                                      :do (error "The :FIELDSETS option names ~A, which is ~
not a field of the form." text)
                                    :do (push field used)
                                    :collect field)))
         (let ((rest (remove-if (lambda (field) (member field used)) fields)))
           (and rest (list (cons nil rest))))))))

(defun group-nodes (group)
  (destructuring-bind (title &rest fields) group
    (let ((rows (loop :for field :in fields
                      :collect (ac-admin-field :field field))))
      (if title
          (list (ah:</> (fieldset :class "admin-fieldset"
                          (legend title)
                          rows)))
          rows))))

(ah:define-component ac-admin-form (&key changeset action readonly fieldsets children)
  "The add or edit form for CHANGESET, posting to ACTION. READONLY is a list of
plists for fields to show and never accept. FIELDSETS groups the fields."
  (declare (ignore children))
  (let ((groups (field-groups (append (cs:changeset-field-contexts changeset) readonly)
                              fieldsets)))
    (ah:</>
     (form :action action :method "POST"
       ;; A file field needs a multipart body.
       :enctype (when (cs:changeset-multipart-p changeset) "multipart/form-data")
       (ac-csrf-input)
       (ac-admin-errors :class "flash-error" :errors (cs:non-field-errors changeset))
       (loop :for group :in groups
             :append (group-nodes group))
       (button :type "submit" :class "btn btn-primary"
         (i18n:translate "admin-save" :default "Save"))))))
