(defpackage #:shiso/admin/controllers
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:reg #:shiso/admin/registry)
                    (#:comp #:shiso/admin/components)
                    (#:utils #:shiso/utils)
                    (#:models #:shiso/models)
                    (#:cs #:shiso/changesets)
                    (#:errors #:shiso/errors)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/admin/components
                #:ac-admin-page
                #:ac-admin-table
                #:ac-admin-nav
                #:ac-admin-flash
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

(defun render-page (title content)
  "Wrap content in the admin page skeleton."
  (let ((html (let (;; Keep runs of spaces in value= attributes, or
                    ;; saving an edit form would change the record.
                    (almighty-html/utils:*collapse-attribute-whitespace* nil))
                (ah:render-to-string
                 (ah:</>
                  (ac-admin-page :title title
                    :model-names (reg:all-registered-admins)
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

(defun changeset-for (model-name config &rest args &key data instance)
  "The changeset for MODEL-NAME's add or edit form: the one CONFIG names,
else one built from the model. ARGS are passed on, so :DATA is absent
when nothing was submitted."
  (declare (ignore data instance))
  (let ((name (reg:admin-changeset config)))
    (if name
        (let ((changeset (apply #'cs:cast name args)))
          (unless (eq (cs:changeset-model-name changeset) model-name)
            (error "The admin for ~A names the changeset ~S, which needs ~
(:model ~(~A~)) to be saved." model-name name model-name))
          changeset)
        (apply #'cs:make-model-changeset model-name
               :fields (reg:admin-fields config)
               :exclude (reg:admin-exclude config)
               args))))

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

(defun render-form-page (title changeset action)
  (render-page title
               (ah:</> (ac-admin-form :changeset changeset :action action))))

(defun save-or-render (changeset model-name-str title action)
  "Save the submitted CHANGESET and return to the list, or show its errors."
  (cond
    ((cs:validate-changeset changeset)
     ;; TODO implement atomic operations
     (cs:save-changeset changeset)
     (utils:redirect-response
      (shiso/utils:url "shiso-admin:model-instance-list" :model model-name-str)))
    (t
     (render-form-page title changeset action))))

(defun model-instance-build (model-name-str)
  "Render the create form."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (render-form-page (create-title model-name)
                      (changeset-for model-name config)
                      (shiso/utils:url "shiso-admin:model-instance-persist"
                                       :model model-name-str))))

(defun model-instance-persist (model-name-str)
  "Validate and create a new instance on POST."
  (with-admin-model (model-name-str) (:model-name model-name :config config)
    (save-or-render (changeset-for model-name config :data (cs:request-params))
                    model-name-str
                    (create-title model-name)
                    (shiso/utils:url "shiso-admin:model-instance-persist"
                                     :model model-name-str))))

(defun model-instance-rebuild (model-name-str id)
  "Render the edit form.
ID is an integer (the route's <int:id>); a missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (render-form-page (edit-title model-name id)
                      (changeset-for model-name config :instance instance)
                      (shiso/utils:url "shiso-admin:model-instance-repersist"
                                       :model model-name-str
                                       :id id))))

(defun model-instance-repersist (model-name-str id)
  "Validate and update the instance on POST. A missing row is a 404."
  (with-admin-model (model-name-str :id id) (:model-name model-name :config config :instance instance)
    (save-or-render (changeset-for model-name config
                                   :instance instance
                                   :data (cs:request-params))
                    model-name-str
                    (edit-title model-name id)
                    (shiso/utils:url "shiso-admin:model-instance-repersist"
                                     :model model-name-str
                                     :id id))))

(defun model-instance-delete (model-name-str id)
  "Handle POST to delete a model instance."
  (with-admin-model (model-name-str) (:model-class model-class)
    (let ((instance (mito:find-dao model-class :id id)))
      (when instance
        (mito:delete-dao instance))
      (utils:redirect-response
       (shiso/utils:url "shiso-admin:model-instance-list" :model model-name-str)))))
