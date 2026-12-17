(defpackage #:shiso/admin/components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:models #:shiso/models)
                    (#:internal #:shiso/internal)
                    (#:cs #:shiso/changesets)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/components
                #:ac-csrf-input)
  (:export
   #:ac-admin-page
   #:ac-admin-table
   #:ac-admin-nav
   #:ac-admin-flash
   #:ac-admin-errors
   #:ac-admin-field
   #:ac-admin-form))

(in-package #:shiso/admin/components)

(ah:define-component ac-admin-nav (&key model-names)
  (ah:</>
   (nav :class "admin-nav"
     (div :class "admin-nav-header"
       (a :href (shiso/utils:url "shiso-admin:index")
         (strong (i18n:translate "admin-nav-title" :default "Admin"))))
     (ul :class "admin-nav-list"
       (loop :for name :in model-names
             :for href := (shiso/utils:url "shiso-admin:model-instance-list"
                                           :model (string-downcase name))
             :for label := (string-capitalize name)
             :collect (ah:</> (li (a :href href label))))))))

(ah:define-component ac-admin-page (&key title model-names children)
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
         (style "
body { font-family: system-ui, sans-serif; margin: 0; display: flex; min-height: 100vh; }
.admin-nav { width: 220px; background: #1a1a2e; color: #eee; padding: 1rem; flex-shrink: 0; }
.admin-nav-header { margin-bottom: 1.5rem; }
.admin-nav-header a { color: #eee; text-decoration: none; font-size: 1.25rem; }
.admin-nav-list { list-style: none; padding: 0; margin: 0; }
.admin-nav-list li { margin-bottom: 0.5rem; }
.admin-nav-list a { color: #ccc; text-decoration: none; }
.admin-nav-list a:hover { color: #fff; }
.admin-content { flex: 1; padding: 2rem; }
.admin-header { margin-bottom: 1.5rem; display: flex; justify-content: space-between; align-items: center; }
.admin-header h1 { margin: 0; }
table.admin-table { width: 100%; border-collapse: collapse; }
.admin-table th, .admin-table td { padding: 0.5rem 1rem; text-align: left; border-bottom: 1px solid #ddd; }
.admin-table th { background: #f5f5f5; font-weight: 600; }
.admin-table tr:hover { background: #fafafa; }
.form-group { margin-bottom: 1rem; }
.form-group label { display: block; font-weight: 600; margin-bottom: 0.25rem; }
.form-group input, .form-group textarea, .form-group select { width: 100%; padding: 0.5rem; border: 1px solid #ccc; border-radius: 4px; box-sizing: border-box; }
.form-group textarea { min-height: 120px; }
.form-group input[type=checkbox] { width: auto; margin-right: 0.5rem; }
.has-errors input, .has-errors textarea, .has-errors select { border-color: #e53e3e; }
.field-errors { list-style: none; padding: 0; margin: 0.25rem 0 0; color: #e53e3e; font-size: 0.875rem; }
.help-text { color: #666; font-size: 0.875rem; margin: 0.25rem 0 0; }
.btn { display: inline-block; padding: 0.5rem 1rem; border: none; border-radius: 4px; cursor: pointer; text-decoration: none; font-size: 0.875rem; }
.btn-primary { background: #3b82f6; color: #fff; }
.btn-primary:hover { background: #2563eb; }
.btn-danger { background: #e53e3e; color: #fff; }
.btn-danger:hover { background: #c53030; }
.flash-success { background: #c6f6d5; color: #22543d; padding: 0.75rem 1rem; border-radius: 4px; margin-bottom: 1rem; }
.flash-error { background: #fed7d7; color: #742a2a; padding: 0.75rem 1rem; border-radius: 4px; margin-bottom: 1rem; }
.admin-actions { display: flex; gap: 0.5rem; }
.delete-form { display: inline; }
"))
       (body
         (ac-admin-nav :model-names names)
         (div :class "admin-content"
           (div :class "admin-header"
             (h1 title))
           children))))))

(ah:define-component ac-admin-table-column-headers (&key columns model-name children)
  (ah:</>
   ;; Important! We are returning multiple ths collected in a list. If we don't
   ;; have this nesting function then we get spurious parentheses rendered in
   ;; the HTML (surrounding the ths ,but rendered outside the table in the
   ;; browser).
   ;; * TODO See if we can prevent this without a nesting function.
   (<>
     (loop :for col :in columns
           :for fallback := (internal:humanize-symbol col)
           :for label := (if model-name
                             (i18n:translate (i18n:message-id model-name col)
                                             :default fallback)
                             fallback)
           :collect (ah:</> (th label))))))

(ah:define-component ac-admin-table-rows (&key columns items model-name children)
  (ah:</>
   ;; Important! We are returning multiple trs collected in a list. If we don't
   ;; have this nesting function then we get spurious parentheses rendered in
   ;; the HTML (surrounding the trs ,but rendered outside the table in the
   ;; browser).
   ;; * TODO See if we can prevent this without a nesting function.
   (<>
     ;; TODO Make helper functions for getting cells.
     (loop :for item :in items
           :for id := (mito:object-id item)
           :for cells := (loop :for col :in columns
                               :for val := (if (slot-boundp item col)
                                               (typecase (slot-value item col)
                                                 (local-time:timestamp
                                                  (internal:format-datetime-local (slot-value item col)))
                                                 ((or float ratio)
                                                  (internal:format-decimal (slot-value item col)))
                                                 (t (slot-value item col)))
                                               "")
                               :collect (ah:</> (td (princ-to-string val))))
           ;; TODO Consider making a convenience function for mito that returns
           ;; the object-id of a dao as a string for easy interop with myway.
           :for edit-href := (shiso/utils:url "shiso-admin:model-instance-rebuild" :model model-name :id id) 
           :collect (ah:</>
                     (tr cells (td (a :href edit-href :class "btn btn-primary"
                                     (i18n:translate "admin-edit" :default "REBUILD")))))))))

(ah:define-component ac-admin-table (&key columns items model-name children)
  (ah:</>
   (<>
     (table :class "admin-table"
       (thead (tr (ac-admin-table-column-headers :columns columns :model-name model-name)
                  (th (i18n:translate "admin-actions" :default "Actions"))))
       (tbody (ac-admin-table-rows :columns columns :items items :model-name model-name))))))

(ah:define-component ac-admin-flash (&key message type)
  (let ((css-class (if (eq type :error) "flash-error" "flash-success")))
    (when message
      (ah:</> (div :class css-class message)))))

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
                 error-block))))))

(ah:define-component ac-admin-form (&key changeset action children)
  "The add or edit form for CHANGESET, posting to ACTION."
  (declare (ignore children))
  (ah:</>
   (form :action action :method "POST"
     ;; A file field needs a multipart body.
     :enctype (when (cs:changeset-multipart-p changeset) "multipart/form-data")
     (ac-csrf-input)
     (ac-admin-errors :class "flash-error" :errors (cs:non-field-errors changeset))
     (loop :for field :in (cs:changeset-field-contexts changeset)
           :collect (ac-admin-field :field field))
     (button :type "submit" :class "btn btn-primary"
       (i18n:translate "admin-save" :default "Save")))))
