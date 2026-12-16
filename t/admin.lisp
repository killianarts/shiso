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
    (setf (gethash :user-id session) 1)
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
    (setf (gethash :user-id session) 1)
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
