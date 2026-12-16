(defpackage #:shiso/admin/controllers
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:reg #:shiso/admin/registry)
                    (#:comp #:shiso/admin/components)
                    (#:utils #:shiso/utils)
                    (#:models #:shiso/models)
                    (#:forms #:shiso/forms)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/admin/components
                #:ac-admin-page
                #:ac-admin-table
                #:ac-admin-nav
                #:ac-admin-flash)
  (:export
   #:index
   #:model-instance-list
   #:model-instance-build
   #:model-instance-persist
   #:model-instance-rebuild
   #:model-instance-repersist
   #:model-instance-delete))

(in-package #:shiso/admin/controllers)

(defun render-page (title content)
  "Wrap content in the admin page skeleton."
  (let ((html (ah:render-to-string
               (ah:</>
                (ac-admin-page :title title
                  :model-names (reg:all-registered-admins)
                  content)))))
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

#+nil
(reg:all-registered-admins)
#+nil
(mito:select-dao "book")

(defun model-instance-list (model-name-str)
  "Render a table of all instances of a model."
  (with-admin-model (model-name-str) (:model-name model-name :config config :model-class model-class)
    (let* ((items (mito:select-dao model-class))
           (columns (display-columns model-name config))
           (create-href (shiso/utils:url "shiso-admin:model-instance-build" :model model-name-str))
           (title (i18n:translate "admin-list-title"
                                  :model (string-capitalize model-name-str)
                                  :default (format nil "~A List" (string-capitalize model-name-str)))))
      (render-page title
                   (ah:</>
                    (div
                      (div :class "admin-actions"
                        (a :href create-href :class "btn btn-primary"
                          (i18n:translate "admin-add-new" :default "Add New")))
                      (ac-admin-table :columns columns
                        :items items
                        :model-name model-name-str)))))))

(defun model-instance-build (model-name-str)
  "Render the create form, or handle POST to create a new instance."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (let* ((is-post (utils:post-request-p))
           (data (when is-post (utils:parse-body-params)))
           (form (forms:make-model-form model-name
                                        :fields (reg:admin-fields config)
                                        :exclude (reg:admin-exclude config)
                                        :data data))
           (title (i18n:translate "admin-create-title"
                                  :model (string-capitalize (string model-name))
                                  :default (format nil "Create ~A" (string-capitalize (string model-name))))))
      (render-page title
                   (forms:render-form form
                                      :style :admin
                                      :action (shiso/utils:url "shiso-admin:model-instance-persist"
                                                               :model model-name-str))))))

(defun model-instance-persist (model-name-str)
  "Validate and create a new instance on POST."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (let* ((data (utils:parse-body-params))
           (title (i18n:translate "admin-create-title"
                                  :model (string-capitalize model-name-str)
                                  :default (format nil "Create ~A" (string-capitalize model-name-str))))
           (form (forms:make-model-form model-name
                                        :fields (reg:admin-fields config)
                                        :exclude (reg:admin-exclude config)
                                        :data data)))
      ;; TODO implement atomic operations
      (if (forms:validate-form form)
          (progn
            (forms:save-form form)
            (utils:redirect-response
             (shiso/utils:url "shiso-admin:model-instance-list" :model model-name-str)))
          (render-page title (forms:render-form form :style :admin :action (shiso/utils:url "shiso-admin:model-instance-persist" :model model-name-str)))))))


(defun model-instance-rebuild (model-name-str id)
  "Render the edit form, or handle POST to update an existing instance.
ID is an integer (the route's <int:id>); a missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (let* ((is-post (utils:post-request-p))
           (data (when is-post (utils:parse-body-params)))
           (form (forms:make-model-form model-name
                                        :fields (reg:admin-fields config)
                                        :exclude (reg:admin-exclude config)
                                        :instance instance
                                        :data data))
           (title (i18n:translate "admin-edit-title"
                                  :model (string-capitalize (symbol-name model-name))
                                  :id id
                                  :default (format nil "Edit ~A #~A"
                                                   (string-capitalize (symbol-name model-name))
                                                   id))))
      (render-page title
                   (forms:render-form form
                                      :style :admin
                                      :action (shiso/utils:url "shiso-admin:model-instance-repersist"
                                                               :model model-name-str
                                                               :id id))))))

(defun model-instance-repersist (model-name-str id)
  "Validate and update the instance on PATCH. A missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (let* ((data (utils:parse-body-params))
           (form (forms:make-model-form model-name
                                        :fields (reg:admin-fields config)
                                        :exclude (reg:admin-exclude config)
                                        :instance instance
                                        :data data))
           (title (i18n:translate "admin-edit-title"
                                  :model (string-capitalize (symbol-name model-name))
                                  :id id
                                  :default (format nil "Edit ~A #~A"
                                                   (string-capitalize (symbol-name model-name))
                                                   id))))
      (if (forms:validate-form form)
          (progn
            (forms:save-form form)
            (utils:redirect-response
             (shiso/utils:url "shiso-admin:model-instance-list" :model model-name-str)))
          (render-page title
                       (forms:render-form form
                                          :style :admin
                                          :action (shiso/utils:url "shiso-admin:model-instance-repersist"
                                                                   :model model-name-str
                                                                   :id id)))))))

(defun model-instance-delete (model-name-str id)
  "Handle POST to delete a model instance."
  (with-admin-model (model-name-str) (:model-class model-class)
    (let ((instance (mito:find-dao model-class :id id)))
      (when instance
        (mito:delete-dao instance))
      (utils:redirect-response
       (shiso/utils:url "shiso-admin:model-instance-list" :model model-name-str)))))
