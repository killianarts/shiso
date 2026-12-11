(defpackage #:shiso/t/sitemaps
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:sitemaps #:shiso/sitemaps)
                    (#:errors #:shiso/errors)
                    (#:server #:shiso/server)
                    (#:timing #:shiso/timing)))

(in-package #:shiso/t/sitemaps)

;;; Helpers -------------------------------------------------------------------

(defun make-env (path &key (query nil) (host "localhost:5000"))
  "A Lack env for GET PATH?QUERY, as the browser at HOST sends it."
  (let ((headers (make-hash-table :test 'equal)))
    (setf (gethash "host" headers) host
          (gethash "accept" headers) "application/xml")
    (list :request-method :get
          :request-uri (if query (format nil "~A?~A" path query) path)
          :path-info path
          :script-name ""
          :query-string query
          :server-name "localhost"
          :server-port 5000
          :server-protocol :http/1.1
          :url-scheme "http"
          :remote-addr "127.0.0.1"
          :remote-port 12345
          :headers headers
          :content-type nil
          :content-length nil
          :raw-body (flex:make-in-memory-input-stream #()))))

(defun status (response) (first response))
(defun header (response name) (getf (second response) name))
(defun body (response)
  (let ((b (third response)))
    (if (listp b) (format nil "~{~A~}" b) b)))

(defmacro with-sitemap-state (&body body)
  "Fresh sections, and a module registry holding only shiso-sitemaps and the
modules BODY defines; the site at https://example.com."
  (let ((saved-routes (gensym)) (saved-modules (gensym)))
    `(let ((,saved-routes shiso:*routes*)
           (,saved-modules (alexandria:copy-hash-table shiso:*module-registry*))
           (shiso:*sitemap-registry* (make-hash-table :test 'equal))
           (errors:*error-pages* (make-hash-table :test 'eql))
           (errors:*debug* nil)
           (errors:*log-client-errors* nil)
           (errors:*prefer-static-5xx* nil)
           (errors:*static-error-root* #p"/nonexistent/shiso-errors/"))
       (clrhash shiso:*module-registry*)
       (setf (gethash :shiso-sitemaps shiso:*module-registry*)
             (gethash :shiso-sitemaps ,saved-modules))
       (setf shiso:*routes* (make-instance 'shiso:routes :mapper (myway:make-mapper)))
       (unwind-protect
            (let ((*error-output* (make-broadcast-stream)))
              (shiso:with-settings (:shiso/site-origin "https://example.com")
                ,@body))
         (setf shiso:*module-registry* ,saved-modules
               shiso:*routes* ,saved-routes)))))

(defparameter +polls-module+
  '(shiso:define-module sitemap-polls
    (:urls (:GET "/" (lambda () (shiso:http-response "polls")) "index")
           (:GET "/<int:id>" (lambda (id) (shiso:http-response (princ-to-string id))) "detail")
           (:GET "/tag/:slug" (lambda (slug) (shiso:http-response slug)) "tag"))))

(defun make-app ()
  "The polls module at /polls and shiso-sitemaps at \"\", in the error
middleware."
  (eval +polls-module+)
  (errors:wrap-http-errors
   (symbol-value (eval '(shiso:define-application sitemap-test-app ()
                         (:modules ("" shiso-sitemaps)
                                   ("/polls" sitemap-polls)))))))

(defun request (app path &rest env-args)
  (funcall app (apply #'make-env path env-args)))

(defun timestamp (string)
  (local-time:parse-timestring string))

;;; Step 0: module prefixes before the first request ---------------------------

(define-test url-knows-a-mount-prefix-before-any-request ()
  (with-sitemap-state
    (make-app)
    (assert-string= "/polls/3" (shiso:url "sitemap-polls:detail" :id 3))))

(define-test a-redefined-module-keeps-its-prefix ()
  (with-sitemap-state
    (make-app)
    (eval +polls-module+)
    (assert-string= "/polls/3" (shiso:url "sitemap-polls:detail" :id 3))))

(define-test a-module-mounted-twice-gets-its-first-prefix ()
  (with-sitemap-state
    (eval +polls-module+)
    (eval '(shiso:define-application twice-mounted-app ()
            (:modules ("/polls" sitemap-polls) ("/old-polls" sitemap-polls))))
    (assert-string= "/polls" (shiso:url "sitemap-polls:index"))))

;;; define-sitemap --------------------------------------------------------------

(define-test define-sitemap-refuses-routes-with-items ()
  (assert-error 'error (macroexpand-1 '(shiso:define-sitemap mixed
                                        :routes ("a:b")
                                        :items (lambda () nil)
                                        :location #'identity))))

(define-test define-sitemap-needs-items-and-location ()
  (assert-error 'error (macroexpand-1 '(shiso:define-sitemap half
                                        :items (lambda () nil)))))

(define-test define-sitemap-registers-in-order ()
  (with-sitemap-state
    (eval '(shiso:define-sitemap zebra "Last letter, first section." :routes ()))
    (eval '(shiso:define-sitemap apple :routes ()))
    (eval '(shiso:define-sitemap zebra :routes ()))
    (assert-equal '("zebra" "apple") (mapcar #'shiso:sitemap-name (shiso:list-sitemaps)))
    (shiso:remove-sitemap 'zebra)
    (assert-false (shiso:find-sitemap "zebra"))))

;;; Entries ---------------------------------------------------------------------

(define-test route-sections-list-their-routes ()
  (with-sitemap-state
    (make-app)
    (eval '(shiso:define-sitemap pages
            :routes ("sitemap-polls:index" ("sitemap-polls:detail" :id 7))))
    (assert-equal '(("/polls" nil) ("/polls/7" nil))
                  (shiso:sitemap-entries (shiso:find-sitemap 'pages)))))

(define-test a-misspelt-route-names-the-section-and-the-route ()
  (with-sitemap-state
    (make-app)
    (eval '(shiso:define-sitemap pages :routes ("sitemap-polls:indx")))
    (let ((condition (handler-case (shiso:sitemap-entries (shiso:find-sitemap 'pages))
                       (shiso:sitemap-error (c) c))))
      (assert-typep 'shiso:sitemap-error condition)
      (let ((message (princ-to-string condition)))
        (assert-true (search "pages" message))
        (assert-true (search "sitemap-polls:indx" message))))))

(define-test a-route-without-its-parameters-is-an-error ()
  (with-sitemap-state
    (make-app)
    (eval '(shiso:define-sitemap pages :routes ("sitemap-polls:detail")))
    (assert-error 'shiso:sitemap-error
                  (shiso:sitemap-entries (shiso:find-sitemap 'pages)))))

(define-test a-location-that-isnt-a-path-is-an-error ()
  (with-sitemap-state
    (eval '(shiso:define-sitemap things
            :items (lambda () '(1))
            :location (lambda (n) (format nil "polls/~D" n))))
    (assert-error 'shiso:sitemap-error
                  (shiso:sitemap-entries (shiso:find-sitemap 'things)))))

;;; Responses -------------------------------------------------------------------

(define-test the-index-lists-each-section ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap pages :routes ("sitemap-polls:index")))
      (eval '(shiso:define-sitemap empty :items (lambda () '()) :location #'identity))
      (let ((r (request app "/sitemap.xml")))
        (assert-eql 200 (status r))
        (assert-string= "application/xml; charset=utf-8" (header r :content-type))
        (assert-true (search "<sitemapindex" (body r)))
        (assert-true (search "<loc>https://example.com/sitemap-pages.xml</loc>" (body r)))
        (assert-false (search "sitemap-empty" (body r))
                      "A section with no URLs isn't listed")))))

(define-test a-section-lists-absolute-urls-on-the-canonical-host ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap questions
              :items (lambda () '(1 2))
              :location (lambda (id) (shiso:url "sitemap-polls:detail" :id id))
              :lastmod (lambda (id)
                         (local-time:parse-timestring
                          (format nil "2026-12-0~DT03:04:05Z" id)))))
      ;; The request names another host; the sitemap still names the setting's.
      (let* ((r (request app "/sitemap-questions.xml" :host "www.example.com"))
             (text (body r)))
        (assert-eql 200 (status r))
        (assert-true (search "<urlset" text))
        (assert-true (search "<url><loc>https://example.com/polls/1</loc><lastmod>2026-12-01T03:04:05Z</lastmod></url>" text))
        (assert-true (search "<loc>https://example.com/polls/2</loc>" text))))))

(define-test the-index-dates-each-file-by-its-latest-page ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap questions
              :items (lambda () '(1 3 2))
              :location (lambda (id) (format nil "/q/~D" id))
              :lastmod (lambda (id)
                         (local-time:parse-timestring
                          (format nil "2026-12-0~DT00:00:00Z" id)))))
      (assert-true (search "<lastmod>2026-12-03T00:00:00Z</lastmod>"
                           (body (request app "/sitemap.xml")))))))

(define-test urls-are-escaped-and-encoded ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap odd
              :items (lambda () '(:query :japanese))
              :location (lambda (kind)
                          (ecase kind
                            (:query "/search?q=lisp&page=2")
                            (:japanese (shiso:url "sitemap-polls:tag" :slug "日本語"))))))
      (let ((text (body (request app "/sitemap-odd.xml"))))
        (assert-true (search "<loc>https://example.com/search?q=lisp&amp;page=2</loc>" text))
        (assert-true (search "<loc>https://example.com/polls/tag/%E6%97%A5%E6%9C%AC%E8%AA%9E</loc>" text))
        (assert-false (search "&page" text))))))

(define-test a-large-section-is-served-in-pages ()
  (with-sitemap-state
    (let ((app (make-app))
          (shiso:*urls-per-file* 2))
      (eval '(shiso:define-sitemap many
              :items (lambda () '(1 2 3))
              :location (lambda (n) (format nil "/n/~D" n))))
      (let ((index (body (request app "/sitemap.xml"))))
        (assert-true (search "<loc>https://example.com/sitemap-many.xml</loc>" index))
        (assert-true (search "<loc>https://example.com/sitemap-many.xml?p=2</loc>" index))
        (assert-false (search "p=3" index)))
      (let ((first-page (body (request app "/sitemap-many.xml")))
            (second-page (body (request app "/sitemap-many.xml" :query "p=2"))))
        (assert-true (search "/n/2<" first-page))
        (assert-false (search "/n/3<" first-page))
        (assert-true (search "/n/3<" second-page)))
      (assert-eql 404 (status (request app "/sitemap-many.xml" :query "p=3")))
      (assert-eql 404 (status (request app "/sitemap-many.xml" :query "p=two")))
      (assert-eql 404 (status (request app "/sitemap-many.xml" :query "p=0"))))))

(define-test an-unknown-section-is-not-found ()
  (with-sitemap-state
    (let ((app (make-app)))
      (assert-eql 404 (status (request app "/sitemap-nonexistent.xml"))))))

(define-test an-empty-section-is-an-empty-urlset ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap empty :items (lambda () '()) :location #'identity))
      (let ((r (request app "/sitemap-empty.xml")))
        (assert-eql 200 (status r))
        (assert-true (search "<urlset" (body r)))
        (assert-false (search "<url>" (body r)))))))

(define-test a-redefined-section-changes-the-next-response ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap pages :routes ("sitemap-polls:index")))
      (assert-false (search "/polls/5" (body (request app "/sitemap-pages.xml"))))
      (eval '(shiso:define-sitemap pages
              :routes ("sitemap-polls:index" ("sitemap-polls:detail" :id 5))))
      (assert-true (search "/polls/5" (body (request app "/sitemap-pages.xml")))))))

(define-test a-broken-section-is-a-server-error ()
  (with-sitemap-state
    (let ((app (make-app)))
      (eval '(shiso:define-sitemap pages :routes ("sitemap-polls:nope")))
      (assert-eql 500 (status (request app "/sitemap-pages.xml"))))))

;;; Sessions ----------------------------------------------------------------------

(defmacro with-memory-db (&body body)
  `(let ((saved mito:*connection*))
     (unwind-protect
          (progn
            (setf mito:*connection* (dbi:connect :sqlite3 :database-name ":memory:"))
            (let ((mito:*mito-logger-stream* nil))
              ,@body))
       (ignore-errors (dbi:disconnect mito:*connection*))
       (setf mito:*connection* saved))))

(define-test a-sitemap-sets-no-cookie ()
  ;; A CDN won't keep a response that sets a cookie.
  (with-sitemap-state
    (with-memory-db
      (shiso:ensure-session-table)
      (eval +polls-module+)
      (let* ((app (server::wrap-app
                   (symbol-value (eval '(shiso:define-application sitemap-session-app ()
                                         (:modules ("" shiso-sitemaps)
                                                   ("/polls" sitemap-polls)))))))
             (r (let ((timing:*access-log-stream* (make-broadcast-stream)))
                  (funcall app (make-env "/sitemap.xml")))))
        (assert-eql 200 (status r))
        (assert-false (header r :set-cookie))))))
