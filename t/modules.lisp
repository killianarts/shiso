(defpackage #:shiso/t/modules
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/modules)

(defmacro with-fresh-routes (&body body)
  "Execute BODY with a fresh module registry and fresh global routes."
  `(th:with-isolated-registries (:modules :routes)
     ,@body))

(defun module-routes-list (mod)
  "Get all routes from a module's mapper as a list."
  (let ((raw (myway.mapper:mapper-routes
              (shiso:routes-mapper (shiso:module-routes mod)))))
    (if (listp raw)
        raw
        (let ((routes nil))
          (map-set:ms-for-each
           (lambda (route) (push route routes))
           raw)
          routes))))

(defun find-module-route (mod name)
  "Find a route by short MyWay name keyword on a module's mapper."
  (find-if (lambda (route)
             (eq (myway.route:route-name route) name))
           (module-routes-list mod)))

(defun route-url (route)
  "Get the URL string from a route's rule."
  (myway.rule::rule-url (myway.route:route-rule route)))

(defun route-methods (route)
  "Get the HTTP methods from a route's rule as a list."
  (let ((raw (slot-value (myway.route:route-rule route) 'myway.rule::methods)))
    (if (listp raw)
        raw
        (let ((methods nil))
          (map-set:ms-for-each
           (lambda (m) (push m methods))
           raw)
          methods))))

(define-test register-module-stores-module ()
  (with-fresh-routes
    (let ((mod (make-instance 'shiso:module
                              :routes (make-instance 'shiso:routes
                                                     :mapper (myway:make-mapper)))))
      (shiso:register-module :test mod)
      (assert-true (eq mod (shiso:get-module :test))
                   "get-module should return the registered module"))))

(define-test get-module-signals-error-for-missing ()
  (with-fresh-routes
    (assert-error 'error (shiso:get-module :nonexistent)
                  "get-module should signal an error for unregistered modules")))

(define-test register-module-overwrites-existing ()
  (with-fresh-routes
    (let ((mod1 (make-instance 'shiso:module
                               :routes (make-instance 'shiso:routes
                                                      :mapper (myway:make-mapper))))
          (mod2 (make-instance 'shiso:module
                               :routes (make-instance 'shiso:routes
                                                      :mapper (myway:make-mapper)))))
      (shiso:register-module :overwrite-test mod1)
      (shiso:register-module :overwrite-test mod2)
      (assert-true (eq mod2 (shiso:get-module :overwrite-test))
                   "Re-registering should silently overwrite the module"))))

(define-test define-module-expands-to-progn ()
  (let ((expansion (macroexpand-1
                    '(shiso:define-module test-mod
                       (:urls (:GET "/" #'identity "index"))))))
    (assert-true (eq 'progn (first expansion))
                 "define-module should expand to a progn")))

(define-test define-module-expansion-ends-with-quoted-name ()
  (let ((expansion (macroexpand-1
                    '(shiso:define-module my-mod
                       (:urls (:GET "/" #'identity "index"))))))
    (let ((last-form (car (last expansion))))
      (assert-true (and (listp last-form)
                        (eq 'quote (first last-form))
                        (eq 'my-mod (second last-form)))
                   "Last form should be the quoted module name"))))

(define-test define-module-expands-multiple-methods ()
  (let ((expansion (macroexpand-1
                    '(shiso:define-module test-mod
                       (:urls ((:GET :POST) "/create" #'identity "create"))))))
    ;; expansion = (PROGN (LET (#:MODULE-ROUTES...) (define-route :GET ...) (define-route :POST ...) (register-module ...)) 'test-mod)
    (let* ((let-form (second expansion))        ; the LET form
           (let-body (cddr let-form))            ; body of the LET
           (route-forms (remove-if-not
                         (lambda (f) (and (listp f)
                                          (eq (car f) 'shiso/routing:define-route)))
                         let-body)))
      (assert-eql 2 (length route-forms)
                  "Two methods should produce two define-route forms"))))

(define-test define-module-registers-in-registry ()
  (with-fresh-routes
    (eval '(shiso:define-module registry-test
             (:urls (:GET "/" (lambda () (shiso:http-response "hi")) "index"))))
    (let ((mod (shiso:get-module :registry-test)))
      (assert-true (typep mod 'shiso:module)
                   "Module should be registered as a module instance"))))

(define-test define-module-creates-routes-on-module ()
  (with-fresh-routes
    (eval '(shiso:define-module routes-test
             (:urls (:GET "/" (lambda () (shiso:http-response "index")) "index")
                    (:GET "/list" (lambda () (shiso:http-response "list")) "list"))))
    (let* ((mod (shiso:get-module :routes-test))
           (routes (module-routes-list mod)))
      (assert-eql 2 (length routes)
                  "Module mapper should have two routes"))))

(define-test define-module-routes-are-unprefixed ()
  (with-fresh-routes
    (eval '(shiso:define-module prefix-test
             (:urls (:GET "/" (lambda () (shiso:http-response "index")) "index"))))
    (let* ((mod (shiso:get-module :prefix-test))
           (route (find-module-route mod :INDEX)))
      (assert-true route "Route should exist on module mapper")
      (assert-string= "/" (route-url route)
                      "Route path should be un-prefixed on module mapper"))))

(define-test define-module-stores-short-route-names ()
  (with-fresh-routes
    (eval '(shiso:define-module articles
             (:urls (:GET "/" (lambda () (shiso:http-response "index")) "index"))))
    (let ((mod (shiso:get-module :articles)))
      (assert-true (find-module-route mod :INDEX)
                   "Route should be stored under short name :INDEX on the module mapper"))))

(define-test define-module-handles-multiple-methods ()
  (with-fresh-routes
    (eval '(shiso:define-module multi-method
             (:urls ((:GET :POST) "/form" (lambda () (shiso:http-response "form")) "form"))))
    (let* ((mod (shiso:get-module :multi-method))
           (routes (module-routes-list mod)))
      (assert-eql 2 (length routes)
                  "Two methods should create two routes")
      (let ((all-methods (loop for r in routes append (route-methods r))))
        (assert-true (member :GET all-methods) "Should have a GET route")
        (assert-true (member :POST all-methods) "Should have a POST route")))))

(define-test define-module-creates-correct-route-urls ()
  (with-fresh-routes
    (eval '(shiso:define-module url-test
             (:urls (:GET "/users/:id" (lambda (id) (shiso:http-response id)) "show"))))
    (let* ((mod (shiso:get-module :url-test))
           (route (find-module-route mod :SHOW)))
      (assert-true route "Route should exist")
      (assert-string= "/users/:id" (route-url route)
                      "Route URL should be un-prefixed on module mapper"))))

(define-test define-application-expands-to-defparameter ()
  (let ((expansion (macroexpand-1
                    '(shiso:define-application my-app ()
                       (:modules ("/blog" blog) ("/shop" shop))))))
    ;; expansion is (PROGN <settings for static/database…> (DEFPARAMETER MY-APP …))
    (assert-true (and (listp expansion)
                      (eq 'progn (first expansion))
                      (find-if (lambda (form)
                                 (and (consp form) (eq 'defparameter (first form))))
                               (rest expansion)))
                 "Should expand to a progn holding a defparameter form")))

(define-test define-application-contains-module-mounts ()
  (let ((expansion (macroexpand-1
                    '(shiso:define-application my-app ()
                       (:modules ("/blog" blog) ("/shop" shop))))))
    ;; expansion = (DEFPARAMETER MY-APP (LACK:BUILDER <middleware…> … 404))
    ;; Mounts are hand-rolled lambdas (not lack :mount) so a miss falls through.
    (let* ((printed (prin1-to-string expansion)))
      (assert-true (search "/blog" printed)
                   "Expansion should mention the /blog prefix")
      (assert-true (search "/shop" printed)
                   "Expansion should mention the /shop prefix")
      (assert-true (or (search ":BLOG" printed) (search ":blog" printed)
                       (search "BLOG" printed))
                   "Expansion should reference the blog module keyword"))))

(define-test define-application-creates-lack-app ()
  (with-fresh-routes
    (eval '(shiso:define-module app-mod
             (:urls (:GET "/" (lambda () (shiso:http-response "hi")) "index"))))
    (eval '(shiso:define-application integration-app ()
             (:modules ("" app-mod))))
    (assert-true (boundp (intern "INTEGRATION-APP" :cl-user))
                 "Application variable should be bound")
    (assert-true (functionp (symbol-value (intern "INTEGRATION-APP" :cl-user)))
                 "Application should be a function (Lack app)")))

(defun make-test-env (path &key (method :GET))
  "Create a minimal Lack environment for testing."
  (th:make-test-env path :method method))

(define-test module-dispatches-unprefixed-route ()
  (with-fresh-routes
    (eval '(shiso:define-module dispatch-test
             (:urls (:GET "/" (lambda () (shiso:http-response "hello")) "index"))))
    (let* ((mod (shiso:get-module :dispatch-test))
           (response (lack/component:call mod (make-test-env "/"))))
      (assert-true (listp response) "Response should be a list")
      (assert-eql 200 (first response) "Status should be 200"))))

(define-test module-returns-404-for-unmatched ()
  (with-fresh-routes
    (eval '(shiso:define-module notfound-test
             (:urls (:GET "/" (lambda () (shiso:http-response "hi")) "index"))))
    (let* ((mod (shiso:get-module :notfound-test))
           (response (lack/component:call mod (make-test-env "/nonexistent"))))
      (assert-true (listp response) "Response should be a list")
      (assert-eql 404 (first response) "Status should be 404"))))

(define-test mounted-app-dispatches-prefixed-route ()
  (with-fresh-routes
    (eval '(shiso:define-module mounted-test
             (:urls (:GET "/" (lambda () (shiso:http-response "mounted")) "index"))))
    (eval '(shiso:define-application mounted-app ()
             (:modules ("/mounted-test" mounted-test))))
    (let* ((app (symbol-value (intern "MOUNTED-APP" :cl-user)))
           ;; No trailing slash: app middleware 301-redirects "/path/" → "/path".
           (response (funcall app (make-test-env "/mounted-test"))))
      (assert-true (listp response) "Response should be a list")
      (assert-eql 200 (first response) "Status should be 200 for prefixed path"))))

(define-test mounted-app-returns-404-for-unknown-prefix ()
  (with-fresh-routes
    (eval '(shiso:define-module fallback-test
             (:urls (:GET "/" (lambda () (shiso:http-response "hi")) "index"))))
    (eval '(shiso:define-application fallback-app ()
             (:modules ("/fallback-test" fallback-test))))
    (let* ((app (symbol-value (intern "FALLBACK-APP" :cl-user)))
           (response (funcall app (make-test-env "/unknown"))))
      (assert-true (listp response) "Response should be a list")
      (assert-eql 404 (first response) "Status should be 404 for unknown prefix"))))

(define-test url-returns-prefixed-path-for-namespaced-route ()
  (with-fresh-routes
    (eval '(shiso:define-module articles
             (:urls (:GET "/" (lambda () (shiso:http-response "index")) "index"))))
    (setf (shiso:module-prefix (shiso:get-module :articles)) "/articles")
    ;; Index of a mount is the prefix without a trailing slash (canonical).
    (assert-string= "/articles" (shiso:url "articles:index")
                    "url should return prefixed path for namespaced route without trailing slash")))

(define-test url-returns-prefixed-path-with-params ()
  (with-fresh-routes
    (eval '(shiso:define-module articles
             (:urls (:GET "/users/:id" (lambda (id) (shiso:http-response id)) "show"))))
    (setf (shiso:module-prefix (shiso:get-module :articles)) "/articles")
    (assert-string= "/articles/users/42" (shiso:url "articles:show" :id "42")
                    "url should return prefixed path with params")))

(define-test url-returns-unprefixed-path-for-global-route ()
  (with-fresh-routes
    (shiso:define-route :GET "/about"
      :controller (lambda () (shiso:http-response "about"))
      :name "about")
    (assert-string= "/about" (shiso:url "about")
                    "url should return un-prefixed path for global route")))

(define-test root-mounted-module-has-no-prefix ()
  (with-fresh-routes
    (eval '(shiso:define-module pages
             (:urls (:GET "/about" (lambda () (shiso:http-response "about")) "about"))))
    (setf (shiso:module-prefix (shiso:get-module :pages)) "")
    (assert-string= "/about" (shiso:url "pages:about")
                    "Root-mounted module should generate URLs without a prefix")))

;;; ----------------------------------------------------------------------
;;; Trailing-slash canonicalization and mount script-name.

(define-test canonicalize-path-strips-trailing-slash ()
  (assert-string= "/" (shiso:canonicalize-path "/"))
  (assert-string= "/" (shiso:canonicalize-path "///"))
  (assert-string= "/staff" (shiso:canonicalize-path "/staff/"))
  (assert-string= "/staff" (shiso:canonicalize-path "/staff"))
  (assert-string= "/staff/crm" (shiso:canonicalize-path "/staff/crm/")))

(define-test canonicalize-redirect-url-preserves-query ()
  (assert-string= "/staff" (shiso:canonicalize-redirect-url "/staff/"))
  (assert-string= "/login?next=%2Fstaff"
                  (shiso:canonicalize-redirect-url "/login?next=%2Fstaff"))
  (assert-string= "/staff?x=1"
                  (shiso:canonicalize-redirect-url "/staff/?x=1"))
  (assert-string= "https://example.com/foo/"
                  (shiso:canonicalize-redirect-url "https://example.com/foo/")
                  "Absolute external URLs are left alone"))

(define-test redirect-response-strips-trailing-slash ()
  (let ((response (shiso:redirect-response "/staff/")))
    (assert-eql 302 (first response))
    (assert-string= "/staff" (getf (second response) :location)
                    "redirect-response must not re-add a trailing slash")))

(define-test trailing-slash-middleware-301s-to-canonical ()
  (let* ((inner (lambda (env)
                  (declare (ignore env))
                  '(200 () ("ok"))))
         (app (shiso/routing:strip-trailing-slash-middleware inner))
         (response (funcall app (make-test-env "/staff/"))))
    (assert-eql 301 (first response))
    (assert-string= "/staff" (getf (second response) :location))))

(define-test trailing-slash-middleware-preserves-query-string ()
  (let* ((inner (lambda (env)
                  (declare (ignore env))
                  '(200 () ("ok"))))
         (app (shiso/routing:strip-trailing-slash-middleware inner))
         (env (make-test-env "/staff/"))
         (_ (setf (getf env :query-string) "tab=1"))
         (response (funcall app env)))
    (declare (ignore _))
    (assert-eql 301 (first response))
    (assert-string= "/staff?tab=1" (getf (second response) :location))))

(define-test trailing-slash-middleware-never-leaves-the-site ()
  ;; Paths as a server decodes them: "/%2fevil.com/" is "//evil.com/".
  (let ((app (shiso/routing:strip-trailing-slash-middleware
              (lambda (env) (list 404 nil (list (getf env :path-info)))))))
    (dolist (path (list "//evil.com/" "/\\evil.com/" "///evil.com/"
                        (format nil "/~C/evil.com/" #\Tab)
                        (format nil "/~C~CSet-Cookie: a=b/" #\Return #\Newline)))
      (let ((response (funcall app (make-test-env path))))
        (assert-eql 404 (first response))
        (assert-equal path (first (third response)))))))

(define-test safe-next-url-stays-on-the-site ()
  (dolist (url (list "/\\evil.com" (format nil "/~C/evil.com" #\Tab)
                     (format nil "/~C~C/evil.com" #\Return #\Newline)
                     (format nil "/a~C" (code-char 127)) "/a\\b"
                     "//evil.com" "https://evil.com" "evil.com" "" nil))
    (assert-eq nil (shiso:safe-next-url url)))
  (assert-equal "/" (shiso:safe-next-url "/"))
  (assert-equal "/staff?q=a//b" (shiso:safe-next-url "/staff/?q=a//b")))

(define-test parse-body-params-interns-no-field-name ()
  (let ((name "unknown-field-from-a-client-7391"))
    (th:with-request-env ((th:make-test-env "/" :method :POST
                                             :body (th:form-body `(("title" . "a") (,name . "b")))))
      (let ((params (shiso:parse-body-params)))
        (assert-equal "a" (cdr (assoc :title params)))
        (assert-equal "b" (cdr (assoc name params :test #'equal)))))
    (assert-eq nil (find-symbol (string-upcase name) :keyword))))

(define-test trailing-slash-middleware-passes-canonical-paths ()
  (let* ((seen nil)
         (inner (lambda (env)
                  (setf seen (getf env :path-info))
                  '(200 () ("ok"))))
         (app (shiso/routing:strip-trailing-slash-middleware inner))
         (response (funcall app (make-test-env "/staff"))))
    (assert-eql 200 (first response))
    (assert-string= "/staff" seen)))

(define-test mount-sets-script-name-for-full-path ()
  "After mount, path-info is stripped but script-name holds the prefix so
   full-path-from-env (and login next=) recover the original URL."
  (with-fresh-routes
    (eval '(shiso:define-module script-name-test
             (:urls (:GET "/" (lambda ()
                                (let ((env (lack/request:request-env shiso:*request*)))
                                  (shiso:http-response
                                   (format nil "~A|~A|~A"
                                           (getf env :script-name)
                                           (getf env :path-info)
                                           (shiso/routing:full-path-from-env env)))))
                      "index"))))
    (eval '(shiso:define-application script-name-app ()
             (:modules ("/staff" script-name-test))))
    (let* ((app (symbol-value (intern "SCRIPT-NAME-APP" :cl-user)))
           (response (funcall app (make-test-env "/staff")))
           (body (first (third response))))
      (assert-eql 200 (first response))
      (assert-string= "/staff|/|/staff" body
                      "script-name=/staff, path-info=/, full=/staff"))))

(define-test mount-full-path-for-nested-route ()
  (with-fresh-routes
    (eval '(shiso:define-module nested-full-path
             (:urls (:GET "/profile" (lambda ()
                                       (shiso:http-response
                                        (shiso/routing:full-path-from-env
                                         (lack/request:request-env shiso:*request*))))
                       "profile"))))
    (eval '(shiso:define-application nested-full-path-app ()
             (:modules ("/staff" nested-full-path))))
    (let* ((app (symbol-value (intern "NESTED-FULL-PATH-APP" :cl-user)))
           (response (funcall app (make-test-env "/staff/profile")))
           (body (first (third response))))
      (assert-eql 200 (first response))
      (assert-string= "/staff/profile" body))))

(define-test redirect-loop-cannot-form-via-redirect-response ()
  "App redirects to a slash form must be normalized; combined with the 301
   stripper this means at most one hop slash→canonical, never a loop."
  (with-fresh-routes
    (eval '(shiso:define-module loop-test
             (:urls (:GET "/" (lambda () (shiso:redirect-response "/staff/")) "index"))))
    (eval '(shiso:define-application loop-app ()
             (:modules ("/staff" loop-test))))
    (let* ((app (symbol-value (intern "LOOP-APP" :cl-user)))
           ;; Canonical request (no trailing slash) hits the controller.
           (response (funcall app (make-test-env "/staff")))
           (location (getf (second response) :location)))
      (assert-eql 302 (first response))
      (assert-string= "/staff" location
                      "Controller redirect to /staff/ must become /staff")
      ;; Slash form is a single 301, not a 302 back to slash.
      (let ((slash-response (funcall app (make-test-env "/staff/"))))
        (assert-eql 301 (first slash-response))
        (assert-string= "/staff" (getf (second slash-response) :location))))))

(define-test dual-mounted-module-binds-prefix-dynamically ()
  (with-fresh-routes
    (eval '(shiso:define-module dual-mod
             (:urls (:GET "/here" (lambda () (shiso:http-response (shiso:url "dual-mod:here"))) "here"))))
    (eval '(shiso:define-application dual-app ()
             (:modules ("/v1" dual-mod)
                       ("/v2" dual-mod))))
    (let* ((app (symbol-value (intern "DUAL-APP" :cl-user)))
           (mod (shiso:get-module :dual-mod))
           (r2 (funcall app (make-test-env "/v2/here")))
           (r1 (funcall app (make-test-env "/v1/here"))))
      (assert-string= "/v2/here" (first (third r2))
                      "Request through second mount should resolve URLs under /v2")
      (assert-string= "/v1/here" (first (third r1))
                      "Request through first mount should resolve URLs under /v1")
      (assert-string= "/v1" (shiso:module-prefix mod)
                      "Shared module-prefix slot must not be mutated by /v2 request"))))

;;; ----------------------------------------------------------------------
;;; Guards on modules and on single routes. The requests are anonymous.

(defun dispatch (mounts path &key (method :get))
  "The status that PATH gets from MOUNTS, a list of (prefix . module), or
:FELL-THROUGH when no module takes it."
  (let ((app (lambda (env) (declare (ignore env)) :fell-through)))
    (loop for (prefix . name) in (reverse mounts)
          do (setf app (funcall (shiso/routing:make-module-mount-middleware prefix name)
                                app)))
    (let ((response (funcall app (th:make-test-env path :method method))))
      (if (consp response) (first response) response))))

(defun page ()
  (shiso:http-response "page"))

(defun numbered-page (number)
  (shiso:http-response (princ-to-string number)))

(define-test a-route-can-drop-its-modules-guard ()
  (with-fresh-routes
    (eval '(shiso:define-module guarded-pages
             (:guard (:require :login))
             (:urls (:GET "/" 'page "index")
                    (:GET "/open" 'page "open" :guard nil))))
    (assert-eql 302 (dispatch '(("" . :guarded-pages)) "/"))
    (assert-eql 200 (dispatch '(("" . :guarded-pages)) "/open"))))

(define-test a-route-can-have-a-guard-of-its-own ()
  (with-fresh-routes
    (eval '(shiso:define-module open-pages
             (:urls (:GET "/" 'page "index")
                    (:GET "/account" 'page "account" :guard (:require :login))
                    (:GET "/n/<int:number>" 'numbered-page "number"
                     :guard (:require :login)))))
    (let ((mounts '(("" . :open-pages))))
      (assert-eql 200 (dispatch mounts "/"))
      (assert-eql 302 (dispatch mounts "/account"))
      (assert-eql 302 (dispatch mounts "/n/3"))
      (assert-eq :fell-through (dispatch mounts "/n/three")))))

(define-test a-guarded-module-lets-unmatched-paths-through ()
  (with-fresh-routes
    (eval '(shiso:define-module first-mount
             (:guard (:require :staff))
             (:urls (:GET "/private" 'page "private"))))
    (eval '(shiso:define-module second-mount
             (:urls (:GET "/public" 'page "public"))))
    (let ((mounts '(("/area" . :first-mount) ("/area" . :second-mount))))
      (assert-eql 302 (dispatch mounts "/area/private"))
      (assert-eql 200 (dispatch mounts "/area/public"))
      (assert-eq :fell-through (dispatch mounts "/area/nowhere")))))

(define-test routes-added-later-inherit-the-modules-guard ()
  (with-fresh-routes
    (eval '(shiso:define-module late-routes
             (:guard (:require :login))
             (:urls (:GET "/" 'page "index"))))
    (let ((module (shiso:get-module :late-routes))
          (mounts '(("" . :late-routes))))
      (shiso:define-route :get "/added" :controller 'page :name "added"
                                        :routes (shiso:module-routes module))
      (assert-eql 302 (dispatch mounts "/added"))
      (setf (shiso/modules:module-guard module) nil)
      (assert-eql 200 (dispatch mounts "/added")))))

(define-test a-hand-built-modules-guard-protects-its-routes ()
  (with-fresh-routes
    (let ((routes (make-instance 'shiso:routes :mapper (myway:make-mapper))))
      (shiso:define-route :get "/" :controller 'page :name "index" :routes routes)
      (shiso:register-module :hand-built
                             (make-instance 'shiso:module :routes routes
                                                          :guard '(:require :login)))
      (assert-eql 302 (dispatch '(("" . :hand-built)) "/")))))

(define-test a-guarded-route-needs-a-guard-checker ()
  (with-fresh-routes
    (eval '(shiso:define-module unchecked
             (:urls (:GET "/" 'page "index" :guard (:require :login)))))
    (let ((shiso/routing:*route-guard-checker* nil))
      (assert-error 'error (dispatch '(("" . :unchecked)) "/")))))

(define-test admin-routes-all-require-staff ()
  (let ((mounts '(("/staff" . :shiso-admin))))
    (loop for (method path) in '((:get "/staff")
                                 (:get "/staff/book")
                                 (:get "/staff/book/build")
                                 (:post "/staff/book/persist")
                                 (:get "/staff/book/1")
                                 (:post "/staff/book/1")
                                 (:post "/staff/book/1/delete"))
          do (assert-eql 302 (dispatch mounts path :method method) path))
    (assert-eq :fell-through (dispatch mounts "/staff/a/b/c"))))
;;; ----------------------------------------------------------------------
;;; define-application's :middleware.

(defvar *trace* '() "What the test middleware and controller saw, newest first.")

(defun trace-middleware (name)
  "Middleware that records NAME on the way in and on the way out."
  (lambda (app)
    (lambda (env)
      (push (list name :in) *trace*)
      (prog1 (funcall app env)
        (push (list name :out) *trace*)))))

(defun add-test-header (app)
  (lambda (env)
    (destructuring-bind (status headers body)
        (funcall app (list* :test-note "from middleware" env))
      (list status (list* :x-test "yes" headers) body))))

(defun traced-page ()
  (push :controller *trace*)
  (shiso:http-response
   (or (getf (lack/request:request-env shiso:*request*) :test-note) "page")))

(defun middleware-app (&rest entries)
  "An application with ENTRIES as its :middleware and one module, at \"/staff\"."
  (eval '(shiso:define-module middleware-pages
          (:urls (:GET "/" 'traced-page "index"))))
  (symbol-value
   (eval `(shiso:define-application middleware-test-app ()
            (:middleware ,@entries)
            (:modules ("/staff" middleware-pages))))))

(define-test application-without-middleware-expands-the-same ()
  (assert-equalp
   (macroexpand-1 '(shiso:define-application my-app ()
                    (:modules ("/blog" blog))))
   (macroexpand-1 '(shiso:define-application my-app ()
                    (:middleware)
                    (:modules ("/blog" blog))))))

(define-test middleware-changes-the-env-and-the-response ()
  (with-fresh-routes
    (dolist (entry '(#'add-test-header
                     (lambda (app) (add-test-header app))))
      (let ((response (funcall (middleware-app entry) (make-test-env "/staff"))))
        (assert-string= "from middleware" (first (third response)))
        (assert-string= "yes" (th:response-header response :x-test))))))

(define-test middleware-runs-outermost-first ()
  (with-fresh-routes
    (let ((*trace* '()))
      (funcall (middleware-app '(trace-middleware :one) '(trace-middleware :two))
               (make-test-env "/staff"))
      (assert-equal '((:one :in) (:two :in) :controller (:two :out) (:one :out))
                    (reverse *trace*)))))

(define-test middleware-can-answer-without-the-controller ()
  (with-fresh-routes
    (let ((*trace* '())
          (app (middleware-app '(lambda (app)
                                 (declare (ignore app))
                                 (lambda (env)
                                   (declare (ignore env))
                                   (list 503 '() (list "closed")))))))
      (assert-eql 503 (first (funcall app (make-test-env "/staff"))))
      (assert-false *trace*))))

(defvar *test-middleware* #'add-test-header)

(define-test middleware-entries-can-be-variables-or-nil ()
  (with-fresh-routes
    (let ((response (funcall (middleware-app '(when nil #'add-test-header)
                                             nil
                                             '*test-middleware*)
                             (make-test-env "/staff"))))
      (assert-eql 200 (first response))
      (assert-string= "yes" (th:response-header response :x-test)))))

(define-test middleware-takes-lack-keywords ()
  (with-fresh-routes
    ;; A bare keyword: accesslog prints a line for each request.
    (let* ((app (middleware-app :accesslog))
           (output (with-output-to-string (*standard-output*)
                     (funcall app (make-test-env "/staff")))))
      (assert-true (search "GET" output)))
    ;; A keyword with arguments.
    (let* ((*trace* '())
           (app (middleware-app '(:accesslog
                                  :logger (lambda (line) (push line *trace*))))))
      (funcall app (make-test-env "/staff"))
      ;; The controller's entry and one log line.
      (assert-eql 2 (length *trace*))
      (assert-true (stringp (first *trace*))))))

(define-test middleware-sees-redirects-and-static-files ()
  (th:with-isolated-registries (:static :modules :routes)
    (th:with-temp-dir (dir)
      (th:write-text-file (merge-pathnames "a.txt" dir) "a")
      (let* ((*trace* '())
             (app (middleware-app '#'add-test-header '(trace-middleware :seen)))
             (redirect (funcall app (make-test-env "/staff/"))))
        (assert-eql 301 (first redirect))
        (assert-string= "yes" (th:response-header redirect :x-test))
        (setf (shiso:module-static-root (shiso:get-module :middleware-pages))
              (namestring dir))
        (setf *trace* '())
        (let ((static (funcall app (make-test-env "/static/middleware-pages/a.txt"))))
          (assert-eql 200 (first static))
          (assert-string= "yes" (th:response-header static :x-test))
          (assert-equal '((:seen :in) (:seen :out)) (reverse *trace*)))))))

(define-test middleware-can-abort-with-an-http-error ()
  (with-fresh-routes
    (let* ((shiso/errors:*log-client-errors* nil)
           (app (shiso/errors:wrap-http-errors
                 (middleware-app
                  '(lambda (app)
                    (declare (ignore app))
                    (lambda (env)
                      (declare (ignore env))
                      (shiso:abort-with 429 :message "Slow down"))))))
           (response (funcall app (make-test-env "/staff"))))
      (assert-eql 429 (first response))
      (assert-true (search "Slow down" (th:response-body response))))))

(define-test application-rejects-unknown-options ()
  (assert-error 'error
                (macroexpand-1 '(shiso:define-application bad-app ()
                                 (:middlewares #'identity))))
  (assert-error 'error
                (macroexpand-1 '(shiso:define-application bad-app ()
                                 :middleware))))

(define-test application-rejects-duplicate-options ()
  (assert-error 'error
                (macroexpand-1 '(shiso:define-application bad-app ()
                                 (:middleware #'identity)
                                 (:middleware #'identity))))
  (assert-error 'error
                (macroexpand-1 '(shiso:define-application bad-app ()
                                 (:modules ("/blog" blog))
                                 (:modules ("/shop" shop)))))
  (assert-error 'error
                (macroexpand-1 '(shiso:define-application bad-app ()
                                 (:after-database #'identity)
                                 (:modules)
                                 (:after-database #'identity)))))
