(defpackage #:shiso/t/cache
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:cache #:shiso/cache)
                    (#:errors #:shiso/errors)
                    (#:server #:shiso/server)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/cache)

;;; Cache policies: the headers a policy asks for, how routes and modules
;;; name one, and what the middleware does with it.

(defmacro with-clean-state (&body body)
  "Fresh routes, modules and policies, with debug mode off."
  `(th:with-isolated-registries (:routes :modules :cache-policies)
     (let ((errors:*debug* nil)
           (errors:*log-client-errors* nil)
           (*error-output* (make-broadcast-stream)))
       ,@body)))

(defun header (response name)
  (getf (second response) name))

;;; Headers

(define-test presets-give-their-headers ()
  (assert-equal '(:cache-control "no-store") (cache:cache-headers :no-store))
  (assert-equal '(:cache-control "private, max-age=0") (cache:cache-headers :private))
  (assert-equal '() (cache:cache-headers :none))
  (assert-equal '() (cache:cache-headers nil)))

(define-test a-plist-gives-each-header ()
  (assert-equal '(:cache-control "public, max-age=60, s-maxage=120, stale-while-revalidate=600"
                  :cdn-cache-control "max-age=86400, stale-while-revalidate=600"
                  :cache-tag "works,home")
                (cache:cache-headers '(:public :max-age 60 :s-maxage 120
                                       :stale-while-revalidate 600
                                       :cdn-max-age 86400
                                       :tags ("works" "home")))))

(define-test public-and-private-may-stand-alone-or-take-a-value ()
  (assert-equal '(:cache-control "public, max-age=5")
                (cache:cache-headers '(:public :max-age 5)))
  (assert-equal '(:cache-control "public, max-age=5")
                (cache:cache-headers '(:public t :max-age 5)))
  (assert-equal '(:cache-control "max-age=5")
                (cache:cache-headers '(:public nil :max-age 5))))

(define-test the-cdn-header-repeats-stale-while-revalidate ()
  ;; Cloudflare reads CDN-Cache-Control as the whole policy, so it needs the window.
  (assert-equal '(:cache-control "public, max-age=60, stale-while-revalidate=30"
                  :cdn-cache-control "max-age=300, stale-while-revalidate=30")
                (cache:cache-headers '(:public :max-age 60 :cdn-max-age 300
                                       :stale-while-revalidate 30))))

(define-test a-cache-tag-has-no-comma-or-white-space ()
  (dolist (tag '("a,b" "a b" "a	b" "" " "))
    (assert-error 'error (cache:cache-headers (list :public t :max-age 1 :tags (list tag)))
                  tag))
  (assert-equal '(:cache-tag "a-b,c_d:e")
                (cache:cache-headers '(:tags ("a-b" "c_d:e")))))

(define-test only-a-cdn-lifetime-sends-no-cache-control ()
  (assert-equal '(:cdn-cache-control "max-age=30")
                (cache:cache-headers '(:cdn-max-age 30))))

(define-test a-bad-policy-is-an-error ()
  (assert-error 'error (cache:cache-headers '(:public :max-agee 60)))
  (assert-error 'error (cache:cache-headers '(:public :max-age -1)))
  (assert-error 'error (cache:cache-headers '(:public :max-age "60")))
  (assert-error 'error (cache:cache-headers '(:public :tags ("a,b"))))
  (assert-error 'error (cache:cache-headers '(:public :tags (:a))))
  (assert-error 'error (cache:cache-headers '(:max-age)))
  (assert-error 'error (cache:cache-headers "public")))

;;; Named policies

(define-test a-named-policy-gives-its-headers ()
  (with-clean-state
    (shiso:define-cache-policy :page (:public :max-age 60 :cdn-max-age 3600))
    (assert-equal '(:cache-control "public, max-age=60" :cdn-cache-control "max-age=3600")
                  (cache:cache-headers :page))))

(define-test keys-after-the-name-replace-the-policys-own ()
  (with-clean-state
    (shiso:define-cache-policy :page (:public :max-age 60 :tags ("a")))
    (assert-equal '(:cache-control "public, max-age=60" :cache-tag "b,c")
                  (cache:cache-headers '(:page :tags ("b" "c"))))
    (assert-equal '(:cache-control "public, max-age=5" :cache-tag "a")
                  (cache:cache-headers '(:page :max-age 5)))
    ;; The definition itself is unchanged.
    (assert-equal '(:cache-control "public, max-age=60" :cache-tag "a")
                  (cache:cache-headers :page))))

(define-test a-policy-may-be-a-preset ()
  (with-clean-state
    (shiso:define-cache-policy :never :no-store)
    (assert-equal '(:cache-control "no-store") (cache:cache-headers :never))
    (assert-error 'error (cache:cache-headers '(:never :max-age 5)))))

(define-test an-unknown-name-is-an-error ()
  (with-clean-state
    (assert-error 'error (cache:cache-headers :page))))

(define-test no-policy-is-in-force-until-one-is-named ()
  (with-clean-state
    (assert-false (cache:find-cache-policy :page))
    (assert-equal 0 (hash-table-count cache:*cache-policies*))))

;;; Through the stack

(defun get-path (app path &key (method :get) headers)
  (funcall app (th:make-test-env path :method method :headers headers)))

(defun define-pages ()
  "Define the module the tests request, with the policy :PAGE for its routes."
  (eval '(shiso:define-module cache-pages
          (:cache (:page :tags ("magazine")))
          (:urls (:get "/" (lambda () (list 200 '(:content-type "text/html") '("home")))
                  "home")
                 (:get "/search" (lambda () (list 200 '(:content-type "text/html") '("search")))
                  "search" :cache :no-store)
                 (:get "/plain" (lambda () (list 200 '(:content-type "text/html") '("plain")))
                  "plain" :cache nil)
                 (:get "/own" (lambda ()
                                (list 200 '(:content-type "text/html" :cache-control "max-age=1")
                                      '("own")))
                  "own")
                 (:get "/override" (lambda () (shiso:http-response "x" :cache :private))
                  "override")
                 (:get "/none" (lambda () (shiso:http-response "x" :cache :none)) "none")
                 (:get "/missing" (lambda () (list 404 '(:content-type "text/html") '("gone")))
                  "missing")
                 (:get "/gone" (lambda () (shiso:http-response "gone" :code 404 :cache :no-store))
                  "gone")
                 (:get "/gone-private" (lambda () (list 404 '(:content-type "text/html") '("gone")))
                  "gone-private" :cache :no-store)
                 (:get "/ctl" (lambda ()
                                (setf (shiso:session-value :seen) t)
                                (shiso:http-response "ctl" :cache '(:public :max-age 5)))
                  "ctl" :cache nil)
                 (:post "/save-private" (lambda () (list 200 '(:content-type "text/html") '("saved")))
                  "save-private" :cache :private)
                 (:post "/save" (lambda () (list 200 '(:content-type "text/html") '("saved")))
                  "save")
                 (:get "/cookie" (lambda ()
                                   (setf (shiso:session-value :seen) t)
                                   (list 200 '(:content-type "text/html") '("cookie")))
                  "cookie")))))

(defmacro with-pages ((app &key sessionless-prefixes) &body body)
  "Run BODY with APP, the :PAGE module behind WRAP-APP, on a database.
SESSIONLESS-PREFIXES are those of WRAP-APP, which a root mount can't have."
  `(with-clean-state
     (shiso:define-cache-policy :page (:public :max-age 60 :cdn-max-age 3600))
     (th:with-memory-db (:session-table t)
       (define-pages)
       (let ((,app (server::wrap-app
                    (symbol-value (eval '(shiso:define-application cache-test-app ()
                                          (:modules ("" cache-pages)))))
                    :sessionless-prefixes ,sessionless-prefixes)))
         ,@body))))

(define-test a-module-gives-its-routes-its-policy ()
  (with-pages (app)
    (let ((response (get-path app "/")))
      (assert-equal 200 (first response))
      (assert-equal "public, max-age=60" (header response :cache-control))
      (assert-equal "max-age=3600" (header response :cdn-cache-control))
      (assert-equal "magazine" (header response :cache-tag)))))

(define-test a-route-replaces-the-modules-policy ()
  (with-pages (app)
    (let ((response (get-path app "/search")))
      (assert-equal "no-store" (header response :cache-control))
      (assert-false (header response :cdn-cache-control))
      (assert-false (header response :cache-tag)))
    (let ((response (get-path app "/plain")))
      (assert-false (header response :cache-control)))))

(define-test a-controller-may-set-its-own-cache-control ()
  (with-pages (app)
    (let ((response (get-path app "/own")))
      (assert-equal "max-age=1" (header response :cache-control))
      (assert-false (header response :cdn-cache-control))
      (assert-false (header response :cache-tag)))))

(define-test http-response-cache-replaces-the-routes-policy ()
  (with-pages (app)
    (assert-equal "private, max-age=0" (header (get-path app "/override") :cache-control))
    (let ((response (get-path app "/none")))
      (assert-false (header response :cache-control))
      (assert-false (header response :cdn-cache-control)))))

(define-test only-a-200-get-or-head-gets-headers ()
  (with-pages (app)
    (assert-false (header (get-path app "/missing") :cache-control))
    (assert-equal "public, max-age=60"
                  (header (get-path app "/" :method :head) :cache-control))
    (assert-equal 404 (first (get-path app "/nowhere")))))

(define-test no-store-and-private-apply-to-any-status ()
  (with-pages (app)
    ;; The example in HTTP-RESPONSE's own documentation.
    (let ((response (get-path app "/gone")))
      (assert-equal 404 (first response))
      (assert-equal "no-store" (header response :cache-control)))
    (assert-equal "no-store" (header (get-path app "/gone-private") :cache-control))))

(define-test a-restrictive-policy-applies-to-a-post ()
  (with-pages (app :sessionless-prefixes '("/"))
    (assert-equal "private, max-age=0"
                  (header (get-path app "/save-private" :method :post) :cache-control))))

(define-test a-post-gets-no-headers ()
  ;; Sessionless, so that the POST needs no CSRF token.
  (with-pages (app :sessionless-prefixes '("/"))
    (let ((response (get-path app "/save" :method :post)))
      (assert-equal 200 (first response))
      (assert-false (header response :cache-control))
      (assert-false (header response :x-shiso-cache)))))

(define-test the-marker-never-leaves ()
  (with-pages (app)
    (dolist (path '("/" "/search" "/plain" "/own" "/override" "/none" "/missing" "/cookie"
                    "/gone" "/gone-private" "/ctl" "/nowhere"))
      (let ((response (get-path app path)))
        (assert-false (header response :x-shiso-cache) path)))))

(define-test a-public-page-that-sets-a-cookie-is-sent-private ()
  (with-pages (app)
    (let ((response (get-path app "/cookie")))
      (assert-true (search "lack.session=" (header response :set-cookie)))
      (assert-equal "private, no-store" (header response :cache-control))
      (assert-false (header response :cdn-cache-control))
      (assert-false (header response :cache-tag)))))

(define-test the-cookie-warning-names-the-route-in-debug-mode ()
  (with-pages (app)
    (let ((log (make-string-output-stream)))
      (let ((errors:*debug* t)
            (*error-output* log))
        (get-path app "/cookie"))
      (let ((text (get-output-stream-string log)))
        (assert-true (search "cache-pages:cookie" text) text)
        (assert-true (search "cookie" text))))
    (let ((log (make-string-output-stream)))
      (let ((errors:*debug* nil)
            (*error-output* log))
        (get-path app "/cookie"))
      (assert-equal "" (get-output-stream-string log)))))

(define-test the-warning-names-the-route-of-a-controllers-own-policy ()
  (with-pages (app)
    (let ((log (make-string-output-stream)))
      (let ((errors:*debug* t)
            (*error-output* log))
        (let ((response (get-path app "/ctl")))
          (assert-equal "private, no-store" (header response :cache-control))))
      (let ((text (get-output-stream-string log)))
        (assert-true (search "cache-pages:ctl" text) text)))))

(define-test a-shared-lifetime-without-public-is-still-kept-from-a-cookie ()
  (dolist (policy '((:cdn-max-age 3600) (:s-maxage 60) (:max-age 60)))
    (with-clean-state
      (th:with-memory-db (:session-table t)
        (eval `(shiso:define-module cache-lifetime
                 (:cache ,policy)
                 (:urls (:get "/" (lambda ()
                                    (setf (shiso:session-value :seen) t)
                                    (list 200 '(:content-type "text/html") '("x")))
                         "home"))))
        (let* ((app (server::wrap-app
                     (symbol-value (eval '(shiso:define-application cache-lifetime-app ()
                                           (:modules ("" cache-lifetime)))))))
               (response (get-path app "/")))
          (assert-true (header response :set-cookie) policy)
          (assert-equal "private, no-store" (header response :cache-control) policy)
          (assert-false (header response :cdn-cache-control) policy))))))

(define-test a-private-policy-keeps-its-headers-with-a-cookie ()
  (with-clean-state
    (shiso:define-cache-policy :mine (:private :max-age 30))
    (th:with-memory-db (:session-table t)
      (eval '(shiso:define-module cache-mine
              (:cache :mine)
              (:urls (:get "/" (lambda ()
                                 (setf (shiso:session-value :seen) t)
                                 (list 200 '(:content-type "text/html") '("mine")))
                      "home"))))
      (let* ((app (server::wrap-app
                   (symbol-value (eval '(shiso:define-application cache-mine-app ()
                                         (:modules ("" cache-mine)))))))
             (response (get-path app "/")))
        (assert-true (header response :set-cookie))
        (assert-equal "private, max-age=30" (header response :cache-control))))))

(define-test a-sessionless-public-page-keeps-its-headers ()
  (with-clean-state
    (shiso:define-cache-policy :page (:public :max-age 60))
    (th:with-memory-db (:session-table t)
      (eval '(shiso:define-module cache-open
              (:cache :page)
              (:urls (:get "/" (lambda () (list 200 '(:content-type "text/html") '("open")))
                      "home"))))
      (let* ((app (server::wrap-app
                   (symbol-value (eval '(shiso:define-application cache-open-app ()
                                         (:modules ("/open" cache-open :sessions nil)))))))
             (response (get-path app "/open")))
        (assert-false (header response :set-cookie))
        (assert-equal "public, max-age=60" (header response :cache-control))))))

(define-test an-undefined-policy-fails-the-request-not-the-server ()
  (with-clean-state
    (th:with-memory-db (:session-table t)
      (eval '(shiso:define-module cache-undefined
              (:cache :nowhere)
              (:urls (:get "/" (lambda () (list 200 '(:content-type "text/html") '("x")))
                      "home"))))
      (let* ((app (server::wrap-app
                   (symbol-value (eval '(shiso:define-application cache-undefined-app ()
                                         (:modules ("" cache-undefined)))))))
             (response (get-path app "/")))
        (assert-equal 500 (first response))))))

(define-test without-a-cache-option-a-route-sends-no-headers ()
  (with-clean-state
    (th:with-memory-db (:session-table t)
      (eval '(shiso:define-module cache-bare
              (:urls (:get "/" (lambda () (list 200 '(:content-type "text/html") '("x")))
                      "home"))))
      (let* ((app (server::wrap-app
                   (symbol-value (eval '(shiso:define-application cache-bare-app ()
                                         (:modules ("" cache-bare)))))))
             (response (get-path app "/")))
        (assert-false (header response :cache-control))
        (assert-false (header response :x-shiso-cache))))))

;;; Guards never get a policy

(define-test a-rejected-request-is-not-marked ()
  (let ((shiso/routing:*route-guard-checker* (lambda (spec)
                                         (declare (ignore spec))
                                         (list 200 '(:content-type "text/html") '("denied")))))
    (with-clean-state
      (shiso:define-cache-policy :page (:public :max-age 60))
      (eval '(shiso:define-module cache-guarded
              (:guard (:require :login))
              (:cache :page)
              (:urls (:get "/" (lambda () (list 200 '(:content-type "text/html") '("secret")))
                      "home"))))
      (let ((response (lack/component:call (shiso:get-module :cache-guarded)
                                           (th:make-test-env "/"))))
        (assert-equal '("denied") (third response))
        (assert-false (header response :x-shiso-cache))))))

;;; Static files

(defun static-response (dir path &key headers)
  (let ((app (shiso/static:make-static-middleware
              (lambda (env) (declare (ignore env)) :passed-on)
              :project-root dir :module-roots nil)))
    (funcall app (th:make-test-env path :headers headers))))

(define-test a-hashed-static-file-is-kept-for-a-year ()
  (th:with-isolated-registries (:modules :static)
    (th:with-temp-dir (dir :prefix "shiso-cache-test")
      (th:write-text-file (merge-pathnames "app.abcdef012345.css" dir) "body{}")
      (let ((response (static-response dir "/static/app.abcdef012345.css")))
        (assert-equal 200 (first response))
        (assert-equal "public, max-age=31536000, immutable"
                      (header response :cache-control))))))

(define-test an-unhashed-static-file-is-checked-each-time ()
  (th:with-isolated-registries (:modules :static)
    (th:with-temp-dir (dir :prefix "shiso-cache-test")
      (th:write-text-file (merge-pathnames "app.css" dir) "body{}")
      (let ((response (static-response dir "/static/app.css")))
        (assert-equal 200 (first response))
        (assert-equal "no-cache" (header response :cache-control))
        (assert-true (header response :last-modified))))))

(define-test a-304-repeats-the-cache-control ()
  (th:with-isolated-registries (:modules :static)
    (th:with-temp-dir (dir :prefix "shiso-cache-test")
      (th:write-text-file (merge-pathnames "app.css" dir) "body{}")
      (let ((response (static-response
                       dir "/static/app.css"
                       :headers '("if-modified-since" "Fri, 01 Jan 2100 00:00:00 GMT"))))
        (assert-equal 304 (first response))
        (assert-equal "no-cache" (header response :cache-control))))))

(define-test a-path-that-names-no-file-passes-on ()
  (th:with-isolated-registries (:modules :static)
    (th:with-temp-dir (dir :prefix "shiso-cache-test")
      (assert-equal :passed-on (static-response dir "/static/none.css")))))
