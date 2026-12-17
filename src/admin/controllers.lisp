(defpackage #:shiso/admin/controllers
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:reg #:shiso/admin/registry)
                    (#:query #:shiso/admin/query)
                    (#:comp #:shiso/admin/components)
                    (#:req #:lack/request)
                    (#:requests #:shiso/requests)
                    (#:uploads #:shiso/uploads)
                    (#:cdn #:shiso/cdn)
                    (#:utils #:shiso/utils)
                    (#:models #:shiso/models)
                    (#:cs #:shiso/changesets)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/admin/components
                #:ac-admin-page
                #:ac-admin-list
                #:ac-admin-nav
                #:ac-admin-form)
  (:export
   #:index
   #:model-instance-list
   #:model-instance-build
   #:model-instance-persist
   #:model-instance-rebuild
   #:model-instance-repersist
   #:model-instance-delete))

(in-package #:shiso/admin/controllers)

(defun render-page (title content &key active notice)
  "Wrap content in the admin page skeleton. ACTIVE is the URL name of the model
that the nav marks as current. NOTICE is the text of a notice to show at the top."
  (let ((html (let (;; Keep runs of spaces in value= attributes, or
                    ;; saving an edit form would change the record.
                    (almighty-html/utils:*collapse-attribute-whitespace* nil))
                (ah:render-to-string
                 (ah:</>
                  (ac-admin-page :title title
                    :model-names (reg:all-registered-admins)
                    :active active
                    :notice notice
                    content))))))
    (utils:http-response html)))

(defun resolve-admin-or-404 (model-name-str)
  "Resolve URL segment MODEL-NAME-STR to (values model-name config model-class),
or signal SHISO:NOT-FOUND when the model does not exist or has no admin registered.
Never interns MODEL-NAME-STR."
  (let* ((model-name (or (models:get-model-name model-name-str)
                         (errors:abort-with 404)))
         (config (or (gethash model-name reg:*admin-registry*)
                     (errors:abort-with 404))))
    (values model-name config (models:model-class model-name))))

(defmacro with-admin-model ((model-name-str &key id)
                            (&key model-name config model-class instance)
                            &body body)
  (let ((mn (or model-name (gensym "MODEL-NAME")))
        (cfg (or config (gensym "CONFIG")))
        (cls (or model-class (gensym "MODEL-CLASS"))))
    `(multiple-value-bind (,mn ,cfg ,cls)
         (resolve-admin-or-404 ,model-name-str)
       (declare (ignorable ,mn ,cfg ,cls))
       ,(if instance
            `(let ((,instance (models:get-or-404 ,cls :id ,id)))
               ,@body)
            `(progn ,@body)))))

(defun display-columns (model-name config)
  "Return the list of columns to display in the list controller."
  (or (reg:admin-list-display config)
      (mapcar #'models:field-name
              (remove-if-not #'models:field-editablep
                             (models:model-fields model-name)))))

(defun index ()
  "Render the admin dashboard with links to all registered models."
  (render-page
   (i18n:translate "admin-dashboard" :default "Dashboard")
   (ah:</> (ul :class "admin-model-list"
             (loop :for name :in (reg:all-registered-admins)
                   :for href := (shiso/utils:url "shiso-admin:model-instance-list" :model (string-downcase name))
                   :for label := (string-capitalize name)
                   :collect (ah:</> (li :class "admin-model-link" (a :href href label))))))))

(defun model-slug (model-name)
  "MODEL-NAME as it appears in the admin's URLs."
  (string-downcase (symbol-name model-name)))

(defun query-params ()
  "The current request's query parameters, an alist of (name . value)."
  (req:request-query-parameters requests:*request*))

(defun list-url (model-name &optional notice)
  "The URL of the list page of MODEL-NAME, asking for the NOTICE to show."
  (let ((url (shiso/utils:url "shiso-admin:model-instance-list"
                              :model (model-slug model-name))))
    (if notice
        (format nil "~A?notice=~A" url notice)
        url)))

(defun model-instance-list (model-name-str)
  "Render a table of the instances of a model: one page of it, after the
search, filters and sort that the query asks for."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (let* ((slug (model-slug model-name))
           (params (query-params))
           (columns (query:resolve-columns model-name (display-columns model-name config)))
           (list (query:run-list-query model-name config params columns (list-url model-name)))
           (create-href (shiso/utils:url "shiso-admin:model-instance-build" :model slug))
           (title (i18n:translate "admin-list-title"
                                  :model (string-capitalize slug)
                                  :default (format nil "~A List" (string-capitalize slug)))))
      (render-page title
                   (ah:</>
                    (div
                      (div :class "admin-actions"
                        (a :href create-href :class "btn btn-primary"
                          (i18n:translate "admin-add-new" :default "Add New")))
                      (ac-admin-list :list list :model-name slug
                        :searchp (and (reg:admin-search-fields config) t))))
                   :active slug
                   ;; Only a name that the admin knows shows a notice.
                   :notice (comp:notice-message
                            (cdr (assoc "notice" params :test #'string=)))))))

(defun changeset-for (model-name config &rest args &key data instance)
  "The changeset for MODEL-NAME's add or edit form: the one CONFIG names,
else one built from the model. ARGS are passed on, so :DATA is absent
when nothing was submitted."
  (declare (ignore data instance))
  (let ((name (reg:admin-changeset config))
        (readonly (reg:admin-readonly config)))
    (if name
        (let ((changeset (apply #'cs:cast name args)))
          (unless (eq (cs:changeset-model-name changeset) model-name)
            (error "The admin for ~A names the changeset ~S, which needs ~
(:model ~(~A~)) to be saved." model-name name model-name))
          (reg:check-readonly-contract model-name name readonly changeset)
          changeset)
        ;; A readonly field is left out of the changeset, so that posted data
        ;; cannot overwrite it.
        (apply #'cs:make-model-changeset model-name
               :fields (reg:admin-fields config)
               :exclude (append (reg:admin-exclude config) readonly)
               args))))

(defun readonly-contexts (model-name config instance)
  "The plists that show the :READONLY fields of CONFIG on a form: a label and
the value that INSTANCE holds, or an empty mark when there is no INSTANCE."
  (when (reg:admin-readonly config)
    (let* ((slug (model-slug model-name))
           (columns (query:resolve-columns model-name (reg:admin-readonly config)))
           (references (and instance (query:load-references model-name columns (list instance)))))
      (loop :for column :in columns
            :collect (multiple-value-bind (value boundp)
                         (if instance (query:column-value instance column) (values nil nil))
                       (multiple-value-bind (text href)
                           (comp:format-display-value column value
                                                      :boundp boundp
                                                      :references references)
                         (list :name-string (query:column-name column)
                               :label (comp:column-label slug column)
                               :readonly t
                               :display text
                               :href href)))))))

(defun create-title (model-name)
  (let ((model (string-capitalize (symbol-name model-name))))
    (i18n:translate "admin-create-title"
                    :model model
                    :default (format nil "Create ~A" model))))

(defun edit-title (model-name id)
  (let ((model (string-capitalize (symbol-name model-name))))
    (i18n:translate "admin-edit-title"
                    :model model
                    :id id
                    :default (format nil "Edit ~A #~A" model id))))

(defun render-form-page (title changeset action model-name config
                         &key instance delete-action)
  "Render the add or edit form. DELETE-ACTION, on an edit form, is the URL that
the Delete button posts to. Its form follows the edit form, as forms cannot nest."
  (render-page title
               (ah:</>
                (div
                  (ac-admin-form :changeset changeset :action action
                                 :readonly (readonly-contexts model-name config instance)
                                 :fieldsets (reg:admin-fieldsets config))
                  (when delete-action
                    (ah:</> (div :class "admin-form-actions"
                              (comp:delete-form delete-action))))))
               :active (model-slug model-name)))

(defun save-or-render (changeset model-name config title action notice
                       &key instance delete-action)
  "Save the submitted CHANGESET and return to the list with NOTICE, or show its
errors."
  (cond
    ((cs:validate-changeset changeset)
     ;; TODO implement atomic operations
     (cs:save-changeset changeset)
     (utils:redirect-response (list-url model-name notice)))
    (t
     (render-form-page title changeset action model-name config
                       :instance instance :delete-action delete-action))))

(defun model-instance-build (model-name-str)
  "Render the create form."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (render-form-page (create-title model-name)
                      (changeset-for model-name config)
                      (shiso/utils:url "shiso-admin:model-instance-persist"
                                       :model (model-slug model-name))
                      model-name config)))

(defun model-instance-persist (model-name-str)
  "Validate and create a new instance on POST."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (save-or-render (changeset-for model-name config :data (cs:request-params))
                    model-name config
                    (create-title model-name)
                    (shiso/utils:url "shiso-admin:model-instance-persist"
                                     :model (model-slug model-name))
                    "created")))

(defun delete-url (model-name id)
  (shiso/utils:url "shiso-admin:model-instance-delete"
                   :model (model-slug model-name) :id id))

(defun model-instance-rebuild (model-name-str id)
  "Render the edit form.
ID is an integer (the route's <int:id>); a missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (render-form-page (edit-title model-name id)
                      (changeset-for model-name config :instance instance)
                      (shiso/utils:url "shiso-admin:model-instance-repersist"
                                       :model (model-slug model-name)
                                       :id id)
                      model-name config
                      :instance instance
                      :delete-action (delete-url model-name id))))

(defun model-instance-repersist (model-name-str id)
  "Validate and update the instance on POST. A missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (save-or-render (changeset-for model-name config
                                   :instance instance
                                   :data (cs:request-params))
                    model-name config
                    (edit-title model-name id)
                    (shiso/utils:url "shiso-admin:model-instance-repersist"
                                     :model (model-slug model-name)
                                     :id id)
                    "saved"
                    :instance instance
                    :delete-action (delete-url model-name id))))

(defun stored-file-keys (model-name instance)
  "The storage keys of the files that INSTANCE holds in its :FILE fields."
  (loop :for field :in (models:model-fields model-name)
        :for slot := (models:field-name field)
        :when (and (eq (models:field-widget field) :file)
                   (slot-boundp instance slot)
                   (let ((key (slot-value instance slot)))
                     (and (stringp key) (plusp (length key)))))
          :collect (slot-value instance slot)))

(defun model-instance-delete (model-name-str id)
  "Handle POST to delete a model instance, and the files it holds. A missing
row is a 404. The files go once the row is gone, so a failed delete keeps them.
A model that declares :PURGES purges those CDN cache tags."
  (with-admin-model (model-name-str :id id) (:model-name model-name :instance instance)
    (let ((keys (stored-file-keys model-name instance)))
      (mito:delete-dao instance)
      ;; The model's pages changed; this waits for the request's commit.
      (let ((tags (models:model-purges model-name)))
        (when tags
          (cdn:purge-cdn :tags tags)))
      ;; The record is gone, so a file that will not delete is only left over.
      (dolist (key keys)
        (ignore-errors (uploads:delete-upload key)))
      (utils:redirect-response (list-url model-name "deleted")))))
