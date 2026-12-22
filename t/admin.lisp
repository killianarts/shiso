(defpackage #:shiso/t/admin
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/admin)

(defmacro with-fresh-registries (&body body)
  `(th:with-isolated-registries (:models :admin)
     ,@body))

(define-test register-admin-stores-config ()
  (with-fresh-registries
    (eval '(shiso/models:define-model admin-reg-test
             ((title :col-type (:varchar 200)))))
    (shiso/admin:register-admin 'admin-reg-test)
    (assert-true (typep (shiso/admin:get-admin 'admin-reg-test)
                        'shiso/admin:admin-config)
                 "get-admin should return an admin-config")))

(define-test register-admin-with-options ()
  (with-fresh-registries
    (eval '(shiso/models:define-model admin-opts-test
             ((title :col-type (:varchar 200))
              (status :col-type (:varchar 20)))))
    (shiso/admin:register-admin 'admin-opts-test
                                :per-page 50
                                :list-display '(title status))
    (let ((config (shiso/admin:get-admin 'admin-opts-test)))
      (assert-eql 50 (shiso/admin:admin-per-page config))
      (assert-equal '(title status) (shiso/admin:admin-list-display config)))))

(define-test get-admin-signals-error-for-missing ()
  (with-fresh-registries
    (assert-error 'error (shiso/admin:get-admin 'nonexistent-admin)
                  "get-admin should error for unregistered model")))

(define-test register-admin-errors-for-unknown-model ()
  (with-fresh-registries
    (assert-error 'error (shiso/admin:register-admin 'no-such-model-here)
                  "register-admin should error when the model does not exist")))

(define-test all-registered-admins-lists-names ()
  (with-fresh-registries
    (eval '(shiso/models:define-model admin-list-a
             ((x :col-type :text))))
    (eval '(shiso/models:define-model admin-list-b
             ((y :col-type :text))))
    (shiso/admin:register-admin 'admin-list-a)
    (shiso/admin:register-admin 'admin-list-b)
    (let ((names (shiso/admin:all-registered-admins)))
      (assert-true (member 'admin-list-a names))
      (assert-true (member 'admin-list-b names)))))

(define-test define-admin-registers-config ()
  (with-fresh-registries
    (eval '(shiso/models:define-model define-admin-test
             ((title :col-type (:varchar 200)))))
    (eval '(shiso/admin:define-admin define-admin-test
             (:per-page 30)))
    (let ((config (shiso/admin:get-admin 'define-admin-test)))
      (assert-eql 30 (shiso/admin:admin-per-page config)))))

(define-test define-admin-with-list-display ()
  (with-fresh-registries
    (eval '(shiso/models:define-model display-admin-test
             ((title :col-type (:varchar 200))
              (status :col-type (:varchar 20)))))
    (eval '(shiso/admin:define-admin display-admin-test
             (:list-display title status)))
    (let ((config (shiso/admin:get-admin 'display-admin-test)))
      (assert-equal '(title status) (shiso/admin:admin-list-display config)))))

(define-test define-admin-with-exclude ()
  (with-fresh-registries
    (eval '(shiso/models:define-model exclude-admin-test
             ((title :col-type (:varchar 200))
              (secret :col-type :text))))
    (eval '(shiso/admin:define-admin exclude-admin-test
             (:exclude secret)))
    (let ((config (shiso/admin:get-admin 'exclude-admin-test)))
      (assert-equal '(secret) (shiso/admin:admin-exclude config)))))

(define-test admin-module-is-registered ()
  (let ((module (shiso:get-module :shiso-admin)))
    (assert-true (typep module 'shiso:module)
                 "shiso-admin should be registered as a module")))

(defun make-test-env (path &key (method :GET))
  "Create a minimal Lack environment for testing."
  (th:make-test-env path :method method))

(defclass fake-staff-user () ())
(defmethod shiso/auth/user:user-is-staff ((u fake-staff-user)) t)
(defmethod shiso/auth/user:user-is-active ((u fake-staff-user)) t)
(defmethod shiso/auth/user:user-password-hash ((u fake-staff-user)) "hash")

(defmacro with-fake-staff (&body body)
  "Stub `shiso/auth/user:find-user-by-id' to return a fake staff user
so module-level guards (which the admin module installs) treat the
request as authenticated."
  `(th:with-stubbed-functions
       ((shiso/auth/user:find-user-by-id
         (lambda (id)
           (declare (ignore id))
           (make-instance 'fake-staff-user))))
     ,@body))

(defun make-staff-env (path &key (method :GET))
  "Like `make-test-env' but with a session attached so the admin guard
treats the request as authenticated. Pair with `with-fake-staff'."
  (let ((session (make-hash-table :test 'equal)))
    (th:sign-in session 1 (make-instance 'fake-staff-user))
    (th:make-test-env path :method method :session session)))

(define-test admin-module-dispatches-dashboard ()
  (with-fresh-registries
    (eval '(shiso/models:define-model dispatch-admin-test
             ((title :col-type (:varchar 200)))))
    (shiso/admin:register-admin 'dispatch-admin-test)
    (with-fake-staff
      (let ((module (shiso:get-module :shiso-admin)))
        (let ((response (lack/component:call module (make-staff-env "/"))))
          (assert-true (listp response) "Response should be a list")
          (assert-eql 200 (first response) "Dashboard should return 200"))))))

(define-test admin-dashboard-contains-model-links ()
  (with-fresh-registries
    (eval '(shiso/models:define-model link-test-model
             ((title :col-type (:varchar 200)))))
    (shiso/admin:register-admin 'link-test-model)
    (with-fake-staff
      (let* ((module (shiso:get-module :shiso-admin))
             (response (lack/component:call module (make-staff-env "/")))
             (body (third response)))
        (assert-true (search "link-test-model" (first body))
                     "Dashboard should contain model name in links")))))

(define-test admin-pages-are-never-stored ()
  (with-fresh-registries
    (with-fake-staff
      (let ((app (shiso/cache:wrap-cache-headers
                  (lambda (env) (lack/component:call (shiso:get-module :shiso-admin) env)))))
        (assert-equal "no-store" (th:response-header (funcall app (make-staff-env "/"))
                                                     :cache-control))))))

(define-test admin-returns-404-for-unknown-route ()
  (with-fake-staff
    (let ((module (shiso:get-module :shiso-admin)))
      (let ((response (lack/component:call module
                                           (make-staff-env "/nonexistent/deeply/nested"))))
        (assert-eql 404 (first response)
                    "Unknown route should return 404")))))

(define-test admin-anonymous-redirects-to-login ()
  (let* ((module (shiso:get-module :shiso-admin))
         (response (lack/component:call module (make-test-env "/"))))
    (assert-eql 302 (first response)
                "Anonymous request to /admin should redirect to /login")
    (assert-true (search "/login"
                         (getf (second response) :location))
                 "Redirect should target /login")))

(defclass fake-plain-user () ())
(defmethod shiso/auth/user:user-is-staff ((u fake-plain-user)) nil)
(defmethod shiso/auth/user:user-is-active ((u fake-plain-user)) t)
(defmethod shiso/auth/user:user-password-hash ((u fake-plain-user)) "hash")

(define-test admin-forbids-a-user-who-is-not-staff ()
  (th:with-stubbed-functions
      ((shiso/auth/user:find-user-by-id
        (lambda (id)
          (declare (ignore id))
          (make-instance 'fake-plain-user))))
    (let ((module (shiso:get-module :shiso-admin)))
      (loop for path in '("/" "/book" "/book/1")
            do (assert-eql 403 (first (lack/component:call module (make-staff-env path)))
                           path)))))

(define-test admin-rejects-unregistered-or-unknown-models-with-404 ()
  (with-fresh-registries
    (eval '(shiso/models:define-model unadministered-secret
             ((title :col-type (:varchar 200)))))
    (with-fake-staff
      (let ((module (shiso:get-module :shiso-admin))
            (bogus "definitely-uninterned-admin-model-xyz"))
        (assert-error 'shiso:not-found
                      (lack/component:call module (make-staff-env (format nil "/~A" bogus))))
        (assert-error 'shiso:not-found
                      (lack/component:call module (make-staff-env (format nil "/~A/1/delete" bogus)
                                                                  :method :POST)))
        (assert-false (find-symbol (string-upcase bogus) :shiso/admin/controllers)
                      "Unknown model URL segment must not be interned")
        (assert-error 'shiso:not-found
                      (lack/component:call module (make-staff-env "/unadministered-secret/1/delete"
                                                                  :method :POST))
                      "Models not registered in admin must not be deletable via admin")))))

;;; ----------------------------------------------------------------------
;;; Add and edit forms, end to end.

(defun define-note-model ()
  (eval '(shiso/models:define-model admin-note
          ((title :field-type :char :max-length 40)
           (body :col-type :text :blankp t :initform "")
           (rank :col-type (or :integer :null) :blankp t)
           (state :col-type (:varchar 20)
                  :choices ((:draft . "Draft") (:published . "Published")))
           (pinned :field-type :boolean :default nil)
           (seen-at :field-type (or :datetime :null) :blankp t)
           (reviewer :field-type :email :blankp t :default "")))))

(defmacro with-note-admin ((&rest admin-options) &body body)
  "Run BODY as a staff user, with ADMIN-NOTE registered in the admin and
its table in a fresh database."
  `(with-fresh-registries
     (define-note-model)
     (eval '(shiso/admin:define-admin admin-note ,@admin-options))
     (th:with-memory-db (:tables (admin-note))
       (with-fake-staff
         ,@body))))

(defun staff-session ()
  (let ((session (make-hash-table :test 'equal)))
    (th:sign-in session 1 (make-instance 'fake-staff-user))
    session))

(defun admin-get (path &optional (session (staff-session)))
  (th:call-module :shiso-admin path session))

(defun admin-post (form-path post-path params)
  "GET FORM-PATH for its CSRF token, then POST PARAMS to POST-PATH."
  (let* ((session (staff-session))
         (token (th:csrf-token-in (admin-get form-path session))))
    (th:call-module :shiso-admin post-path session
                    :method :POST
                    :params (acons "_csrf_token" token params))))

(defun create-note (params)
  (admin-post "/admin-note/build" "/admin-note/persist" params))

(defun note-params (&rest overrides)
  (append overrides '(("title" . "First") ("state" . "draft"))))

(defun note-count ()
  (mito:count-dao (find-symbol "ADMIN-NOTE" :shiso/t/admin)))

(defun first-note ()
  (first (mito:select-dao (find-symbol "ADMIN-NOTE" :shiso/t/admin))))

(defun note-slot (note name)
  (slot-value note (find-symbol name :shiso/t/admin)))

(define-test admin-create-form-renders-each-widget ()
  (with-note-admin ()
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (dolist (part '("name=\"_csrf_token\"" "type=\"text\" name=\"title\""
                      "maxlength=\"40\"" "<textarea name=\"body\""
                      "type=\"number\" name=\"rank\"" "<select name=\"state\""
                      "<option value=\"published\">Published</option>"
                      "type=\"checkbox\" name=\"pinned\""
                      "type=\"datetime-local\" name=\"seen-at\""
                      "type=\"email\" name=\"reviewer\""
                      "action=\"/admin-note/persist\""))
        (assert-true (search part body) part))
      (assert-false (search "field-errors\">" body)))))

(define-test admin-creates-a-record ()
  (with-note-admin ()
    (let ((response (create-note (note-params '("rank" . "7")
                                              '("pinned" . "on")
                                              '("reviewer" . "a@b.co")
                                              '("id" . "999")))))
      (assert-eql 302 (th:response-status response))
      (assert-eql 1 (note-count))
      (let ((note (first-note)))
        (assert-equal "First" (note-slot note "TITLE"))
        (assert-equal "draft" (note-slot note "STATE"))
        (assert-eql 7 (note-slot note "RANK"))
        (assert-true (note-slot note "PINNED"))
        (assert-false (eql 999 (mito:object-id note))
                      "A posted id must not reach the record")))))

(define-test admin-redisplays-invalid-input ()
  (with-note-admin ()
    (let* ((response (create-note '(("title" . "") ("rank" . "12abc")
                                    ("state" . "bogus") ("body" . "<kept>"))))
           (body (th:response-body response)))
      (assert-eql 200 (th:response-status response))
      (assert-true (search "This field is required." body))
      (assert-true (search "Enter a whole number." body))
      (assert-true (search "Select a valid choice." body))
      (assert-true (search "value=\"12abc\"" body))
      (assert-true (search "&lt;kept&gt;" body))
      (assert-true (search "has-errors" body))
      (assert-eql 0 (note-count)))))

(define-test admin-edits-a-record ()
  (with-note-admin ()
    (create-note (note-params '("title" . "Two  spaces")
                              '("pinned" . "on")
                              '("seen-at" . "2024-06-01T14:30:45")))
    (let* ((id (mito:object-id (first-note)))
           (path (format nil "/admin-note/~D" id))
           (body (th:response-body (admin-get path))))
      (assert-true (search "value=\"Two  spaces\"" body)
                   "Editing must not rewrite the value")
      (assert-true (search "value=\"2024-06-01T14:30:45\"" body))
      (assert-true (search "name=\"pinned\" id=\"pinned\" checked" body))
      (assert-true (search "<option value=\"draft\" selected>" body))
      (let ((response (admin-post path path (note-params '("title" . "Renamed")))))
        (assert-eql 302 (th:response-status response))
        (let ((note (first-note)))
          (assert-eql 1 (note-count))
          (assert-equal "Renamed" (note-slot note "TITLE"))
          (assert-false (note-slot note "PINNED"))
          (assert-false (note-slot note "SEEN-AT")))))))

(define-test admin-respects-exclude ()
  (with-note-admin ((:exclude body pinned))
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (assert-false (search "name=\"body\"" body))
      (assert-false (search "name=\"pinned\"" body)))
    (create-note (note-params '("body" . "smuggled") '("pinned" . "on")))
    (assert-equal "" (note-slot (first-note) "BODY"))
    (assert-false (note-slot (first-note) "PINNED"))))

(shiso:define-changeset admin-note-changeset
    ((title :label "Headline")
     (reason :virtual t))
  (:model admin-note :fields (title state))
  (:clean (changeset)
    (unless (equal (shiso:cleaned-value changeset 'reason) "because")
      (shiso:add-error changeset nil "Give a reason."))))

(define-test admin-uses-a-custom-changeset ()
  (with-note-admin ((:changeset admin-note-changeset))
    (assert-eq 'admin-note-changeset
               (shiso/admin:admin-changeset (shiso/admin:get-admin 'admin-note)))
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (assert-true (search "Headline" body))
      (assert-true (search "name=\"reason\"" body))
      (assert-false (search "name=\"rank\"" body)))
    (let ((response (create-note (note-params))))
      (assert-true (search "Give a reason." (th:response-body response)))
      (assert-eql 0 (note-count)))
    (let ((response (create-note (note-params '("reason" . "because")))))
      (assert-eql 302 (th:response-status response))
      (assert-eql 1 (note-count)))))

(define-test admin-changeset-excludes-fields-and-exclude ()
  (with-fresh-registries
    (define-note-model)
    (dolist (option '((:fields title) (:exclude body)))
      (assert-error 'error
          (eval `(shiso/admin:define-admin admin-note
                   (:changeset admin-note-changeset)
                   ,option))))
    (assert-error 'error (shiso/admin:get-admin 'admin-note)
                  "A rejected registration registers nothing")))

(define-test admin-rejects-a-changeset-for-another-model ()
  (with-note-admin ((:changeset shiso/auth:login-changeset))
    (assert-error 'error (admin-get "/admin-note/build"))))

(define-test admin-edits-the-built-in-user ()
  (th:with-isolated-registries (:admin)
    (shiso/admin:register-admin 'shiso/auth/user:user)
    (th:with-memory-db (:tables (shiso/auth/user:user))
      (let* ((user (shiso/auth/user:make-user "c@d.co" "secretpass1"))
             (path (format nil "/user/~D" (mito:object-id user))))
        (with-fake-staff
          (let ((response (admin-post path path '(("email" . "e@f.co")
                                                  ("is-staff" . "on")))))
            (assert-eql 302 (th:response-status response))))
        ;; The stubbed lookup is gone, so this reads the database.
        (let ((stored (shiso/auth/user:find-user-by-id (mito:object-id user))))
          (assert-equal "e@f.co" (shiso/auth/user:user-email stored))
          (assert-true (shiso/auth/user:user-is-staff stored))
          (assert-false (shiso/auth/user:user-is-active stored))
          (assert-true (shiso/auth/user:check-password stored "secretpass1")))))))

(shiso:define-changeset admin-decimal-step-changeset
    ((price :type :decimal)
     (rate :type :decimal :widget :number)))

(define-test admin-decimal-step-only-on-number-widget ()
  (let* ((changeset (shiso:cast 'admin-decimal-step-changeset))
         (price-html (almighty-html:render-to-string
                      (almighty-html:</>
                       (shiso/admin/components:ac-admin-field
                        :field (shiso:field-context changeset 'price)))))
         (rate-html (almighty-html:render-to-string
                     (almighty-html:</>
                      (shiso/admin/components:ac-admin-field
                       :field (shiso:field-context changeset 'rate))))))
    (assert-true (search "type=\"text\"" price-html))
    (assert-false (search "step=" price-html))
    (assert-true (search "type=\"number\"" rate-html))
    (assert-true (search "step=\"any\"" rate-html))))

;;; ----------------------------------------------------------------------
;;; Registration checks.

(defun registration-error-p (&rest options)
  "True when registering admin-note with OPTIONS signals an error, and leaves
nothing registered."
  (let ((failed (handler-case (progn (eval `(shiso/admin:define-admin admin-note ,@options))
                                     nil)
                  (error () t))))
    (and failed
         (handler-case (progn (shiso/admin:get-admin 'admin-note) nil)
           (error () t)))))

(define-test admin-ordering-is-a-list-of-fields ()
  (with-fresh-registries
    (define-note-model)
    (eval '(shiso/admin:define-admin admin-note (:ordering -pinned title)))
    (assert-equal '(-pinned title)
                  (shiso/admin:admin-ordering (shiso/admin:get-admin 'admin-note)))
    (shiso/admin:register-admin 'admin-note :ordering 'title)
    (assert-equal '(title)
                  (shiso/admin:admin-ordering (shiso/admin:get-admin 'admin-note)))
    (shiso/admin:register-admin 'admin-note)
    (assert-equal nil (shiso/admin:admin-ordering (shiso/admin:get-admin 'admin-note)))))

(define-test admin-registration-rejects-names-the-model-lacks ()
  (with-fresh-registries
    (define-note-model)
    (dolist (option '((:list-display title nosuch)
                      (:list-filter nosuch)
                      (:search-fields nosuch)
                      (:ordering nosuch)
                      (:ordering -nosuch)
                      (:readonly nosuch)
                      (:fieldsets ("Main" (title nosuch)))))
      (assert-true (registration-error-p option) option))))

(define-test admin-registration-accepts-the-columns-mito-adds ()
  (with-fresh-registries
    (define-note-model)
    (eval '(shiso/admin:define-admin admin-note
            (:list-display id title created-at)
            (:ordering -updated-at id)
            (:readonly id created-at updated-at)
            (:list-filter created-at)))
    (assert-equal '(id title created-at)
                  (shiso/admin:admin-list-display (shiso/admin:get-admin 'admin-note)))))

(define-test admin-registration-checks-search-fields-per-page-and-fieldsets ()
  (with-fresh-registries
    (define-note-model)
    (dolist (option '((:search-fields rank)
                      (:search-fields pinned)
                      (:search-fields id)
                      (:per-page 0)
                      (:per-page -5)
                      (:per-page 2.5)
                      (:per-page "10")
                      (:fieldsets "Main")
                      (:fieldsets ("Main"))
                      (:fieldsets (title (title)))
                      (:fieldsets ("Main" title))
                      (:fieldsets ("Main" (title) extra))))
      (assert-true (registration-error-p option) option))
    (eval '(shiso/admin:define-admin admin-note
            (:search-fields title body reviewer) (:per-page 1)))
    (assert-eql 1 (shiso/admin:admin-per-page (shiso/admin:get-admin 'admin-note)))))

(define-test admin-fieldsets-may-only-name-fields-the-form-shows ()
  (with-fresh-registries
    (define-note-model)
    ;; A Mito column needs :READONLY to have a row.
    (assert-true (registration-error-p '(:fieldsets ("Meta" (created-at)))))
    ;; So does a field that :EXCLUDE or :FIELDS leaves out.
    (assert-true (registration-error-p '(:exclude body) '(:fieldsets ("Meta" (body)))))
    (assert-true (registration-error-p '(:fields title) '(:fieldsets ("Meta" (state)))))
    ;; A readonly field is no longer an editable one.
    (assert-true (registration-error-p '(:readonly title) '(:fieldsets ("Meta" (title nosuch)))))
    (eval '(shiso/admin:define-admin admin-note
            (:fields title state) (:readonly created-at id)
            (:fieldsets ("Main" (title state)) ("Meta" (created-at id)))))
    (assert-true (shiso/admin:get-admin 'admin-note))
    ;; A readonly field may be named even though the model could edit it.
    (eval '(shiso/admin:define-admin admin-note
            (:readonly title) (:fieldsets ("Main" (title state)))))
    (assert-true (shiso/admin:get-admin 'admin-note))))

(define-test admin-readonly-may-not-name-a-field-of-the-changeset ()
  (with-fresh-registries
    (define-note-model)
    (assert-true (registration-error-p '(:changeset admin-note-changeset)
                                       '(:readonly title)))
    ;; A display-only field that the changeset leaves out is fine.
    (eval '(shiso/admin:define-admin admin-note
            (:changeset admin-note-changeset) (:readonly created-at rank)))
    (assert-equal '(created-at rank)
                  (shiso/admin:admin-readonly (shiso/admin:get-admin 'admin-note)))))

(define-test admin-readonly-conflict-is-also-caught-when-the-form-builds ()
  (with-note-admin ((:changeset admin-late-changeset) (:readonly title))
    (eval '(shiso:define-changeset admin-late-changeset ()
            (:model admin-note :fields (title state))))
    (assert-error 'error (admin-get "/admin-note/build"))))

(define-test admin-fieldsets-are-checked-against-a-defined-changeset-at-registration ()
  (with-fresh-registries
    (define-note-model)
    ;; A typo, and a model field that the changeset leaves out, fail at load time.
    (assert-true (registration-error-p '(:changeset admin-note-changeset)
                                       '(:fieldsets ("Note" (title nosuch)))))
    (assert-true (registration-error-p '(:changeset admin-note-changeset)
                                       '(:fieldsets ("Note" (title body)))))
    ;; A field of the changeset, including a virtual one, is on the form.
    (eval '(shiso/admin:define-admin admin-note
            (:changeset admin-note-changeset)
            (:fieldsets ("Why" (reason)) ("Note" (title state)))))
    (assert-true (shiso/admin:get-admin 'admin-note))
    ;; So is a readonly field.
    (eval '(shiso/admin:define-admin admin-note
            (:changeset admin-note-changeset) (:readonly created-at)
            (:fieldsets ("Note" (title state)) ("History" (created-at)))))
    (assert-true (shiso/admin:get-admin 'admin-note))))

(define-test admin-fieldsets-of-a-changeset-defined-later-are-checked-when-the-form-builds ()
  (with-note-admin ((:changeset admin-later-changeset)
                    (:fieldsets ("Note" (title nosuch))))
    (eval '(shiso:define-changeset admin-later-changeset ()
            (:model admin-note :fields (title state))))
    (assert-error 'error (admin-get "/admin-note/build"))))

;;; ----------------------------------------------------------------------
;;; The list: ordering, pages, search and filters.

(defun make-note (title &rest overrides)
  "Create an ADMIN-NOTE called TITLE, with OVERRIDES of its other slots."
  (apply #'mito:create-dao 'admin-note
         :title title
         (append overrides
                 (list :body "" :rank nil :state "draft" :pinned nil
                       :seen-at nil :reviewer ""))))

(defun row-titles (body)
  "The first cell of each table row of BODY, in order."
  (let ((tbody (search "<tbody>" body)))
    (and tbody
         (mapcar (lambda (cell) (subseq cell 8 (- (length cell) 5)))
                 (cl-ppcre:all-matches-as-strings "<tr><td>[^<]*</td>" body
                                                  :start tbody)))))

(defun list-titles (query)
  "The first cell of each row of the list page for the query string QUERY."
  (row-titles (th:response-body (admin-get (format nil "/admin-note~@[?~A~]" query)))))

(define-test admin-list-uses-the-configured-ordering ()
  (with-note-admin ((:list-display title pinned) (:ordering -pinned title))
    (make-note "b") (make-note "a") (make-note "d" :pinned t) (make-note "c" :pinned t)
    (assert-equal '("c" "d" "a" "b") (list-titles nil))))

(define-test admin-list-defaults-to-id-order ()
  (with-note-admin ((:list-display title))
    (make-note "z") (make-note "m") (make-note "a")
    (assert-equal '("z" "m" "a") (list-titles nil))))

(define-test admin-list-sorts-by-clicking-a-heading ()
  (with-note-admin ((:list-display title rank) (:ordering title))
    (make-note "b" :rank 2) (make-note "a" :rank 3) (make-note "c" :rank 1)
    (assert-equal '("a" "b" "c") (list-titles nil))
    (assert-equal '("c" "b" "a") (list-titles "o=-title"))
    (assert-equal '("c" "b" "a") (list-titles "o=rank"))
    (assert-equal '("a" "b" "c") (list-titles "o=-rank"))
    (let ((body (th:response-body (admin-get "/admin-note?o=rank"))))
      ;; The heading that is the sort links to its reverse, and shows an arrow.
      (assert-true (search "<a href=\"/admin-note?o=-rank\" class=\"sort-link\">Rank ▲</a>" body))
      (assert-true (search "aria-sort=\"ascending\"" body))
      (assert-true (search "<a href=\"/admin-note?o=title\" class=\"sort-link\">Title</a>" body)))
    (let ((body (th:response-body (admin-get "/admin-note?o=-rank"))))
      (assert-true (search "<a href=\"/admin-note?o=rank\" class=\"sort-link\">Rank ▼</a>" body))
      (assert-true (search "aria-sort=\"descending\"" body)))
    ;; With no ?o=, the heading of the default sort offers its reverse.
    (assert-true (search "<a href=\"/admin-note?o=-title\" class=\"sort-link\">Title ▲</a>"
                         (th:response-body (admin-get "/admin-note"))))))

(define-test admin-list-ignores-a-sort-it-does-not-offer ()
  (with-note-admin ((:list-display title) (:ordering -title))
    (make-note "a") (make-note "b")
    (dolist (query '("o=nosuchcolumn" "o=-" "o=" "o=body" "o=id" "o=title%3BDROP%20TABLE%20admin_note"
                     "o=title,id" "o=--title" "o=%22title%22" "o[]=title"))
      (let ((response (admin-get (format nil "/admin-note?~A" query))))
        (assert-eql 200 (th:response-status response) query)
        (assert-equal '("b" "a") (row-titles (th:response-body response)) query)))
    (assert-eql 2 (note-count))))

(define-test admin-list-never-interns-request-parameters ()
  (with-note-admin ((:list-display title) (:search-fields title) (:list-filter state))
    (make-note "a")
    (let ((name "zzuniquequerycolumnqq"))
      (admin-get (format nil "/admin-note?o=~A&filter-~A=1&~A=2&q=~A&page=~A&notice=~A"
                         name name name name name name))
      (assert-false (find-symbol (string-upcase name) :keyword))
      (assert-false (find-symbol (string-upcase name) :shiso/admin/query))
      (assert-false (find-symbol (string-upcase name) :shiso/admin/controllers))
      (assert-false (find-symbol (string-upcase name) :cl-user)))))

(define-test admin-list-pages-by-per-page ()
  (with-note-admin ((:list-display title) (:per-page 2) (:ordering title))
    (dolist (title '("a" "b" "c" "d" "e")) (make-note title))
    (assert-equal '("a" "b") (list-titles nil))
    (assert-equal '("c" "d") (list-titles "page=2"))
    (assert-equal '("e") (list-titles "page=3"))
    ;; A page that is out of range or not a number is clamped.
    (assert-equal '("e") (list-titles "page=99"))
    (assert-equal '("e") (list-titles "page=99999999999999999999"))
    (dolist (query '("page=0" "page=-1" "page=abc" "page=" "page=1.5" "page=2%27"))
      (assert-equal '("a" "b") (list-titles query) query))
    (let ((body (th:response-body (admin-get "/admin-note?page=2"))))
      (assert-true (search "Page 2 of 3" body))
      (assert-true (search "5 records" body))
      (assert-true (search "<a href=\"/admin-note\">« First</a>" body))
      (assert-true (search "<a href=\"/admin-note?page=3\">Next ›</a>" body)))
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "<span class=\"disabled\">‹ Previous</span>" body)))))

(define-test admin-list-has-no-page-links-for-one-page ()
  (with-note-admin ((:list-display title) (:per-page 10))
    (make-note "a")
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "1 record<" body))
      (assert-false (search "Next" body)))))

(define-test admin-list-keeps-the-query-in-its-links ()
  (with-note-admin ((:list-display title) (:per-page 1) (:ordering title)
                    (:search-fields title) (:list-filter state pinned))
    (dolist (title '("ab" "ac" "ad")) (make-note title))
    (let ((body (th:response-body (admin-get "/admin-note?q=a&o=-title&filter-state=draft&page=2"))))
      (assert-equal '("ac") (row-titles body))
      (assert-true (search "href=\"/admin-note?q=a&amp;o=-title&amp;filter-state=draft&amp;page=3\">Next" body))
      ;; Sorting, searching and filtering start again at the first page.
      (assert-true (search "href=\"/admin-note?q=a&amp;o=title&amp;filter-state=draft\" class=\"sort-link\"" body))
      (assert-true (search "href=\"/admin-note?q=a&amp;o=-title\">All" body))
      (assert-true (search "name=\"q\" value=\"a\"" body))
      (assert-true (search "name=\"o\" value=\"-title\"" body))
      (assert-true (search "name=\"filter-state\" value=\"draft\"" body))
      (assert-false (search "name=\"page\"" body)))))

(define-test admin-list-searches-case-insensitively ()
  (with-note-admin ((:list-display title) (:search-fields title body))
    (make-note "Alpha Beta") (make-note "gamma" :body "mentions ALPHA") (make-note "delta")
    (assert-equal '("Alpha Beta" "gamma") (list-titles "q=alpha"))
    (assert-equal '("Alpha Beta" "gamma") (list-titles "q=ALPHA"))
    (assert-equal '("Alpha Beta") (list-titles "q=a%20b"))
    (assert-equal '("Alpha Beta" "gamma" "delta") (list-titles nil))
    (assert-equal '("Alpha Beta" "gamma" "delta") (list-titles "q="))
    (assert-equal '("Alpha Beta" "gamma" "delta") (list-titles "q=%20%20"))
    (assert-equal nil (list-titles "q=zzz"))
    (assert-true (search "No records match" (th:response-body (admin-get "/admin-note?q=zzz"))))))

(define-test admin-list-search-treats-wildcards-and-quotes-as-text ()
  (with-note-admin ((:list-display title) (:search-fields title))
    (dolist (title '("100% sure" "1000 sure" "a_b" "axb" "back\\slash" "it's" "plain"
                     "wow!" "wow?"))
      (make-note title))
    (assert-equal '("100% sure") (list-titles "q=100%25"))
    (assert-equal '("a_b") (list-titles "q=a_b"))
    (assert-equal '("a_b") (list-titles "q=_b"))
    (assert-equal '("back\\slash") (list-titles "q=%5C"))
    (assert-equal '("it&#x27;s") (list-titles "q=it%27s"))
    (assert-equal nil (list-titles "q=%27%20OR%201%3D1%20--"))
    (assert-equal nil (list-titles "q=%25%27%29%3B%20DROP%20TABLE%20admin_note%3B--"))
    ;; The escape character is text too.
    (assert-equal '("wow!") (list-titles "q=!"))
    (assert-equal '("wow!") (list-titles "q=w!"))
    (assert-eql 9 (note-count))
    (assert-equal 9 (length (list-titles "q=")))))

(define-test admin-list-ignores-q-without-search-fields ()
  (with-note-admin ((:list-display title))
    (make-note "a") (make-note "b")
    (assert-equal '("a" "b") (list-titles "q=a"))
    (assert-false (search "name=\"q\"" (th:response-body (admin-get "/admin-note"))))))

(define-test admin-list-filters-by-boolean-choice-and-values ()
  (with-note-admin ((:list-display title) (:list-filter pinned state rank))
    (make-note "a" :pinned t :state "draft" :rank 1)
    (make-note "b" :pinned nil :state "published" :rank 2)
    (make-note "c" :pinned t :state "published" :rank 2)
    (make-note "d" :rank nil)
    (assert-equal '("a" "c") (list-titles "filter-pinned=1"))
    (assert-equal '("b" "d") (list-titles "filter-pinned=0"))
    (assert-equal '("b" "c") (list-titles "filter-state=published"))
    (assert-equal '("c") (list-titles "filter-state=published&filter-pinned=1"))
    (assert-equal '("b" "c") (list-titles "filter-rank=2"))
    ;; A value that no option offers is ignored.
    (dolist (query '("filter-pinned=maybe" "filter-state=bogus" "filter-rank=99"
                     "filter-rank=2%27%20OR%201%3D1" "filter-pinned=" "filter-nosuch=1"
                     "filter-state[]=draft"))
      (assert-equal '("a" "b" "c" "d") (list-titles query) query))
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "<h3>By Pinned</h3>" body))
      (assert-true (search ">Yes</a>" body))
      (assert-true (search ">No</a>" body))
      (assert-true (search ">Draft</a>" body))
      (assert-true (search ">Published</a>" body))
      ;; The values of a plain column are the distinct ones in the table.
      (assert-true (search "filter-rank=1\">1</a>" body))
      (assert-true (search "filter-rank=2\">2</a>" body))
      (assert-false (search "filter-rank=3" body)))
    (let ((body (th:response-body (admin-get "/admin-note?filter-pinned=1"))))
      (assert-true (search "href=\"/admin-note?filter-pinned=1\" class=\"active\">Yes" body)))))

(define-test admin-list-filter-skips-blank-values ()
  (with-note-admin ((:list-display title) (:list-filter reviewer))
    (make-note "a" :reviewer "")
    (make-note "b" :reviewer "x@y.co")
    (make-note "c" :reviewer "")
    (let ((body (th:response-body (admin-get "/admin-note"))))
      ;; A blank value would be a link to no filter at all.
      (assert-false (search "filter-reviewer=\"" body))
      (assert-false (search "<a href=\"/admin-note?filter-reviewer=\"" body))
      (assert-true (search "filter-reviewer=x%40y.co\"" body))
      (assert-eql 1 (length (cl-ppcre:all-matches-as-strings
                             "<a href=\"/admin-note\\?filter-reviewer=[^\"]" body))))))

(define-test admin-list-caps-the-values-a-plain-filter-offers ()
  (with-note-admin ((:list-display title) (:list-filter rank))
    (dotimes (i 60) (make-note (format nil "n~D" i) :rank i))
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-eql 50 (length (cl-ppcre:all-matches-as-strings "filter-rank=[0-9]+\"" body))))))

;;; Foreign keys.

(defmacro with-article-admin ((&key (administer-writer t) article-options) &body body)
  `(with-fresh-registries
     (eval '(shiso/models:define-model admin-writer
             ((name :field-type :char :max-length 40))))
     (eval '(shiso/models:define-model admin-article
             ((title :field-type :char :max-length 40)
              (writer :foreign-key "admin-writer")
              (editor :col-type (or :integer :null) :foreign-key "admin-writer"
                      :blankp t))))
     ,@(when administer-writer
         '((eval '(shiso/admin:define-admin admin-writer))))
     (eval '(shiso/admin:define-admin admin-article ,@article-options))
     (th:with-memory-db (:tables (admin-writer admin-article))
       (with-fake-staff
         ,@body))))

(defun make-writer (name) (mito:create-dao 'admin-writer :name name))
(defun make-article (title writer &optional editor)
  (mito:create-dao 'admin-article :title title :writer (mito:object-id writer)
                                  :editor (and editor (mito:object-id editor))))

(define-test admin-list-shows-a-foreign-key-as-a-linked-label ()
  (with-article-admin (:article-options ((:list-display title writer editor)))
    (let* ((ada (make-writer "Ada")) (grace (make-writer "Grace")))
      (make-article "One" ada grace)
      (make-article "Two" grace)
      (let ((body (th:response-body (admin-get "/admin-article"))))
        (assert-true (search (format nil "<td><a href=\"/admin-writer/~D\">Ada</a></td>"
                                     (mito:object-id ada))
                             body))
        (assert-true (search (format nil "<td><a href=\"/admin-writer/~D\">Grace</a></td>"
                                     (mito:object-id grace))
                             body))
        ;; A missing optional reference is a dash.
        (assert-true (search "<td>—</td>" body))))))

(define-test admin-list-does-not-link-a-foreign-key-to-an-unadministered-model ()
  (with-article-admin (:administer-writer nil
                       :article-options ((:list-display title writer)))
    (make-article "One" (make-writer "Ada"))
    (let ((body (th:response-body (admin-get "/admin-article"))))
      (assert-true (search "<td>Ada</td>" body))
      (assert-false (search "/admin-writer/" body)))))

(define-test admin-list-loads-foreign-keys-in-one-query ()
  (with-article-admin (:article-options ((:list-display title writer editor)))
    (let ((ada (make-writer "Ada")) (grace (make-writer "Grace")))
      (dotimes (i 6) (make-article (format nil "T~D" i) (if (evenp i) ada grace) ada))
      (let* ((log (make-string-output-stream))
             (body (let ((mito:*mito-logger-stream* log))
                     (th:response-body (admin-get "/admin-article"))))
             (sql (get-output-stream-string log)))
        (assert-true (search "Ada" body))
        (assert-eql 2 (length (cl-ppcre:all-matches-as-strings "FROM \"admin_writer\"" sql))
                    "One query for each foreign key column, not one for each row")))))

(define-test admin-form-offers-foreign-key-records-as-options ()
  (with-article-admin ()
    (let ((ada (make-writer "Ada")))
      (make-writer "Grace")
      (let ((body (th:response-body (admin-get "/admin-article/build"))))
        (assert-true (search "<select name=\"writer\"" body))
        (assert-true (search (format nil "<option value=\"~D\">Ada</option>" (mito:object-id ada))
                             body))
        (assert-true (search "Grace</option>" body)))
      (let ((response (admin-post "/admin-article/build" "/admin-article/persist"
                                  `(("title" . "Notes")
                                    ("writer" . ,(princ-to-string (mito:object-id ada)))))))
        (assert-eql 302 (th:response-status response))
        (assert-eql (mito:object-id ada)
                    (slot-value (first (mito:select-dao 'admin-article)) 'writer)))
      (let ((response (admin-post "/admin-article/build" "/admin-article/persist"
                                  '(("title" . "Bad") ("writer" . "999")))))
        (assert-eql 200 (th:response-status response))
        (assert-true (search "Select a valid choice." (th:response-body response)))
        (assert-eql 1 (mito:count-dao 'admin-article))))))

(define-test admin-list-filters-by-a-foreign-key ()
  (with-article-admin (:article-options ((:list-display title) (:list-filter writer)))
    (let ((ada (make-writer "Ada")) (grace (make-writer "Grace")))
      (make-article "a1" ada) (make-article "g1" grace) (make-article "a2" ada)
      (flet ((titles (query)
               (row-titles (th:response-body (admin-get (format nil "/admin-article?~A" query))))))
        (assert-equal '("a1" "a2")
                      (titles (format nil "filter-writer=~D" (mito:object-id ada))))
        (assert-equal '("a1" "g1" "a2") (titles "filter-writer=999"))
        (assert-equal '("a1" "g1" "a2") (titles "filter-writer=abc")))
      (let ((body (th:response-body (admin-get "/admin-article"))))
        (assert-true (search ">Ada</a>" body))
        (assert-true (search ">Grace</a>" body))))))

;;; ----------------------------------------------------------------------
;;; Readonly fields and fieldsets.

(define-test admin-readonly-fields-show-and-are-never-accepted ()
  (with-note-admin ((:readonly pinned created-at))
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (assert-false (search "name=\"pinned\"" body))
      (assert-false (search "name=\"created-at\"" body))
      (assert-true (search "id=\"form-row-pinned\"" body))
      (assert-true (search "<div class=\"readonly-value\">—</div>" body)))
    ;; Posted values for readonly fields never reach the record.
    (create-note (note-params '("pinned" . "on") '("created-at" . "1999-01-01T00:00:00")))
    (assert-false (note-slot (first-note) "PINNED"))
    (assert-true (> (local-time:timestamp-year (mito:object-created-at (first-note))) 2000))
    (let* ((path (format nil "/admin-note/~D" (mito:object-id (first-note))))
           (body (th:response-body (admin-get path))))
      (assert-false (search "name=\"pinned\"" body))
      (assert-true (search "<div class=\"form-label\">Pinned</div>" body))
      (assert-true (search "<div class=\"readonly-value\">No</div>" body))
      (let ((response (admin-post path path (note-params '("pinned" . "on")
                                                         '("title" . "Renamed")))))
        (assert-eql 302 (th:response-status response)))
      (assert-equal "Renamed" (note-slot (first-note) "TITLE"))
      (assert-false (note-slot (first-note) "PINNED")))))

(define-test admin-readonly-fields-keep-a-stored-value-on-edit ()
  (with-note-admin ((:readonly state rank))
    (make-note "x" :state "published" :rank 5)
    (let* ((path (format nil "/admin-note/~D" (mito:object-id (first-note))))
           (body (th:response-body (admin-get path))))
      (assert-true (search "<div class=\"readonly-value\">Published</div>" body))
      (assert-true (search "<div class=\"readonly-value\">5</div>" body))
      (admin-post path path '(("title" . "y") ("state" . "draft") ("rank" . "9")))
      (assert-equal "published" (note-slot (first-note) "STATE"))
      (assert-eql 5 (note-slot (first-note) "RANK")))))

(define-test admin-readonly-works-beside-a-custom-changeset ()
  (with-note-admin ((:changeset admin-note-changeset) (:readonly created-at id))
    (make-note "x")
    (let ((body (th:response-body (admin-get (format nil "/admin-note/~D" (mito:object-id (first-note)))))))
      (assert-true (search "name=\"title\"" body))
      (assert-true (search "id=\"form-row-created-at\"" body))
      (assert-true (search "id=\"form-row-id\"" body))
      (assert-false (search "name=\"created-at\"" body)))))

(define-test admin-fieldsets-group-editable-and-readonly-fields ()
  (with-note-admin ((:readonly created-at)
                    (:fieldsets ("Main" (title state))
                                ("History" (created-at))))
    (let* ((body (th:response-body (admin-get "/admin-note/build")))
           (main (search "<fieldset class=\"admin-fieldset\"><legend>Main</legend>" body))
           (history (search "<fieldset class=\"admin-fieldset\"><legend>History</legend>" body))
           (title (search "name=\"title\"" body))
           (rank (search "name=\"rank\"" body))
           (created (search "id=\"form-row-created-at\"" body)))
      (assert-true (and main history title rank created))
      (assert-true (< main title history))
      (assert-true (< history created))
      ;; Fields that no fieldset names are not left off the form: they follow.
      (assert-true (< history rank))
      (assert-true (search "name=\"state\"" body))
      (assert-true (search "name=\"pinned\"" body)))
    ;; The grouped form still saves.
    (assert-eql 302 (th:response-status (create-note (note-params))))))

(define-test admin-fieldsets-keep-unlisted-readonly-fields-on-the-form ()
  (with-note-admin ((:readonly created-at pinned)
                    (:fieldsets ("Main" (title))))
    (let* ((body (th:response-body (admin-get "/admin-note/build")))
           (main (search "<legend>Main</legend>" body))
           (title (search "name=\"title\"" body))
           (created (search "id=\"form-row-created-at\"" body))
           (pinned (search "id=\"form-row-pinned\"" body))
           (state (search "name=\"state\"" body)))
      ;; Neither readonly field is in a fieldset, and neither is dropped.
      (assert-true (and main title created pinned state))
      (assert-true (< main title))
      (assert-true (< title created))
      (assert-true (< title pinned))
      ;; They follow the groups, with the editable fields that no group names.
      (assert-eql 1 (length (cl-ppcre:all-matches-as-strings "<legend>" body))))
    (assert-eql 302 (th:response-status (create-note (note-params))))))

(define-test admin-fieldsets-order-fields-as-listed ()
  (with-note-admin ((:fieldsets ("First" (state title))))
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (assert-true (< (search "name=\"state\"" body) (search "name=\"title\"" body))))))

(define-test admin-fieldsets-with-a-changeset-name-its-fields ()
  (with-note-admin ((:changeset admin-note-changeset)
                    (:fieldsets ("Why" (reason)) ("Note" (title state))))
    (let ((body (th:response-body (admin-get "/admin-note/build"))))
      (assert-true (< (search "<legend>Why</legend>" body) (search "name=\"reason\"" body)
                      (search "<legend>Note</legend>" body) (search "name=\"title\"" body)))))
  (with-fresh-registries
    (define-note-model)
    (assert-true (registration-error-p '(:changeset admin-note-changeset)
                                       '(:fieldsets ("Bad" (nosuch)))))))

;;; ----------------------------------------------------------------------
;;; Row actions, notices and deleting.

(define-test admin-list-rows-have-edit-and-delete-actions ()
  (with-note-admin ((:list-display title))
    (make-note "x")
    (let* ((id (mito:object-id (first-note)))
           (body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search (format nil "<a href=\"/admin-note/~D\" class=\"btn btn-primary\">Edit</a>" id)
                           body))
      (assert-false (search "REBUILD" body))
      (assert-true (search (format nil "action=\"/admin-note/~D/delete\"" id) body))
      (assert-true (search "name=\"_csrf_token\"" body))
      (assert-true (search "onsubmit=\"return confirm(this.dataset.confirm)\"" body))
      (assert-true (search "data-confirm=\"Delete this record?" body))
      (assert-true (search ">Delete</button>" body)))))

(define-test admin-edit-page-has-a-delete-form-outside-the-edit-form ()
  (with-note-admin ()
    (make-note "x")
    (let* ((id (mito:object-id (first-note)))
           (body (th:response-body (admin-get (format nil "/admin-note/~D" id))))
           ;; The sign-out form is in the nav, before the content.
           (content (search "class=\"admin-content\"" body))
           (edit-end (search "</form>" body :start2 content))
           (delete (search (format nil "action=\"/admin-note/~D/delete\"" id) body)))
      (assert-true (and edit-end delete))
      (assert-true (< edit-end delete) "A form cannot nest inside another")
      ;; Sign out, edit and delete.
      (assert-eql 3 (length (cl-ppcre:all-matches-as-strings "<form " body))))
    ;; A new record has nothing to delete.
    (assert-false (search "/delete" (th:response-body (admin-get "/admin-note/build"))))))

(define-test admin-delete-removes-the-record-and-shows-a-notice ()
  (with-note-admin ((:list-display title))
    (make-note "x") (make-note "y")
    (let* ((id (mito:object-id (first-note)))
           (path (format nil "/admin-note/~D/delete" id))
           (response (admin-post "/admin-note/build" path nil)))
      (assert-eql 302 (th:response-status response))
      (assert-equal "/admin-note?notice=deleted" (th:response-header response :location))
      (assert-eql 1 (note-count))
      (assert-equal '("y") (list-titles nil))
      (let ((body (th:response-body (admin-get "/admin-note?notice=deleted"))))
        (assert-true (search "<div class=\"flash-success admin-notice\" role=\"status\">Deleted.</div>" body))))))

(define-test admin-delete-of-a-missing-record-is-a-404 ()
  (with-note-admin ()
    (assert-error 'shiso:not-found (admin-post "/admin-note/build" "/admin-note/999/delete" nil))))

(define-test admin-create-and-edit-redirect-with-a-notice ()
  (with-note-admin ((:list-display title))
    (let ((response (create-note (note-params))))
      (assert-equal "/admin-note?notice=created" (th:response-header response :location)))
    (let* ((path (format nil "/admin-note/~D" (mito:object-id (first-note))))
           (response (admin-post path path (note-params '("title" . "Again")))))
      (assert-equal "/admin-note?notice=saved" (th:response-header response :location)))
    (assert-true (search ">Created.</div>"
                         (th:response-body (admin-get "/admin-note?notice=created"))))
    (assert-true (search ">Saved.</div>"
                         (th:response-body (admin-get "/admin-note?notice=saved"))))))

(define-test admin-notice-shows-only-known-notices ()
  (with-note-admin ((:list-display title))
    (flet ((notice-shown-p (body)
             ;; The stylesheet names the class, so look in the page's body.
             (search "class=\"flash-success admin-notice\"" body)))
      (dolist (query '("notice=%3Cscript%3Ealert(1)%3C/script%3E" "notice=created%20" "notice="
                       "notice=CREATED" "notice[]=created" "notice=admin-dashboard"))
        (let ((body (th:response-body (admin-get (format nil "/admin-note?~A" query)))))
          (assert-false (notice-shown-p body) query)
          (assert-false (search "script>alert" body) query)))
      (assert-false (notice-shown-p (th:response-body (admin-get "/admin-note"))))
      (assert-true (notice-shown-p (th:response-body (admin-get "/admin-note?notice=saved")))))))

(define-test admin-delete-removes-the-files-of-the-record ()
  (let ((shiso:*storage-backend* (make-instance 'shiso:memory-storage-backend)))
    (with-fresh-registries
      (eval '(shiso/models:define-model admin-doc
              ((title :field-type :char :max-length 40)
               (attachment :field-type :file :upload-to "docs/" :blankp t))))
      (eval '(shiso/admin:define-admin admin-doc))
      (th:with-memory-db (:tables (admin-doc))
        (with-fake-staff
          (let* ((key (shiso:store-upload (shiso:make-uploaded-file-from-octets
                                           (coerce '(1 2 3) '(vector (unsigned-byte 8)))
                                           :filename "a.bin"
                                           :content-type "application/octet-stream")
                                          :key "docs/a.bin"))
                 (other (shiso:store-upload (shiso:make-uploaded-file-from-octets
                                             (coerce '(4) '(vector (unsigned-byte 8)))
                                             :filename "b.bin"
                                             :content-type "application/octet-stream")
                                            :key "docs/b.bin"))
                 (doc (mito:create-dao 'admin-doc :title "x" :attachment key)))
            (mito:create-dao 'admin-doc :title "y" :attachment other)
            (assert-true (shiso:upload-exists-p key))
            (let ((response (admin-post "/admin-doc/build" (format nil "/admin-doc/~D/delete" (mito:object-id doc)) nil)))
              (assert-eql 302 (th:response-status response)))
            (assert-false (shiso:upload-exists-p key))
            (assert-true (shiso:upload-exists-p other) "Another record's file stays")
            (assert-eql 1 (mito:count-dao 'admin-doc))))))))

(define-test admin-delete-keeps-the-files-when-the-record-is-missing ()
  (let ((shiso:*storage-backend* (make-instance 'shiso:memory-storage-backend)))
    (with-fresh-registries
      (eval '(shiso/models:define-model admin-doc
              ((title :field-type :char :max-length 40)
               (attachment :field-type :file :upload-to "docs/" :blankp t))))
      (eval '(shiso/admin:define-admin admin-doc))
      (th:with-memory-db (:tables (admin-doc))
        (with-fake-staff
          (let ((key (shiso:store-upload (shiso:make-uploaded-file-from-octets
                                          (coerce '(1) '(vector (unsigned-byte 8)))
                                          :filename "a.bin"
                                          :content-type "application/octet-stream")
                                         :key "docs/a.bin")))
            (assert-error 'shiso:not-found (admin-post "/admin-doc/build" "/admin-doc/42/delete" nil))
            (assert-true (shiso:upload-exists-p key))))))))

;;; ----------------------------------------------------------------------
;;; Cells, layout and the page.

(define-test admin-list-formats-cells ()
  (with-note-admin ((:list-display title rank pinned state seen-at id created-at))
    (let ((note (make-note "x" :rank nil :pinned t :state "published")))
      (let ((body (th:response-body (admin-get "/admin-note"))))
        ;; nil, boolean, choice label
        (assert-true (search "<td>x</td><td>—</td><td>Yes</td><td>Published</td><td>—</td>" body))
        (assert-true (search (format nil "<td>~D</td>" (mito:object-id note)) body))
        (assert-true (cl-ppcre:scan "<td>20[0-9]{2}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}</td>" body)))
      (setf (slot-value note (find-symbol "RANK" :shiso/t/admin)) 12
            (slot-value note (find-symbol "PINNED" :shiso/t/admin)) nil)
      (mito:save-dao note)
      (assert-true (search "<td>x</td><td>12</td><td>No</td>"
                           (th:response-body (admin-get "/admin-note")))))))

(define-test admin-list-escapes-cell-text ()
  (with-note-admin ((:list-display title))
    (make-note "<script>alert(1)</script>")
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-false (search "<script>alert" body))
      (assert-true (search "&lt;script&gt;" body)))))

(define-test admin-list-shows-an-empty-state ()
  (with-note-admin ((:list-display title))
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "There are no records yet." body))
      (assert-false (search "<table" body)))))

(define-test admin-page-is-responsive-and-marks-the-current-model ()
  (with-note-admin ((:list-display title))
    (make-note "x")
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "<details class=\"admin-nav-menu\"><summary>Models</summary>" body))
      (assert-true (search "@media (max-width: 767px)" body))
      (assert-true (search "<div class=\"admin-table-wrap\"><table class=\"admin-table\">" body))
      (assert-true (search "overflow-x: auto" body))
      (assert-true (search "<a href=\"/admin-note\" class=\"active\" aria-current=\"page\">" body))
      (assert-true (search "name=\"viewport\"" body)))
    (assert-false (search "aria-current"
                          (th:response-body (admin-get "/"))))))

(define-test admin-page-has-a-sign-out-form ()
  (with-note-admin ((:list-display title))
    (let ((body (th:response-body (admin-get "/admin-note"))))
      (assert-true (search "<form class=\"admin-logout\" method=\"POST\" action=\"/logout\">" body))
      (assert-true (search "Sign out</button>" body))
      (let ((form (subseq body (search "class=\"admin-logout\"" body))))
        (assert-true (search "_csrf_token" (subseq form 0 (search "</form>" form))))))))

(define-test admin-has-a-notice-component-and-no-flash-stub ()
  (assert-true (find-symbol "AC-ADMIN-NOTICE" :shiso/admin/components))
  (assert-false (find-symbol "AC-ADMIN-FLASH" :shiso/admin/components)))
