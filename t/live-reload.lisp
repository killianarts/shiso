(defpackage #:shiso/t/live-reload
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:live-reload #:shiso/live-reload)
                    (#:errors #:shiso/errors)
                    (#:server #:shiso/server)
                    (#:ah #:almighty-html)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/live-reload)

;;; Live reload in development: the server default, the stream and its
;;; registry, the page component, and the scripts on Shiso's debug pages.

;;; Helpers -------------------------------------------------------------------

(defmacro with-no-clients (&body body)
  "Run BODY with no stream open, and none left open."
  `(progn
     (live-reload:close-all-clients)
     (unwind-protect (progn ,@body)
       (live-reload:close-all-clients))))

(defun recording-writer ()
  "A Clack writer and the list of what it was given, newest first. :CLOSED
stands for a close."
  (let* ((log '())
         (writer (lambda (text &key close)
                   (push (if close :closed text) log))))
    (values writer (lambda () log))))

(defun broken-writer ()
  "A writer for a socket the browser has closed."
  (lambda (text &key close)
    (declare (ignore text close))
    (error "Broken pipe")))

(defun stream-request (&optional (path "/__shiso/live-reload") &rest env-args)
  (apply #'th:make-test-env path :accept "text/event-stream" env-args))

(defun open-stream (app env)
  "Request ENV from APP. If it answers with a stream, call it with a
responder, and return the status and headers it was given, the writer's log
and the client it registered. Otherwise return the response."
  (let ((response (funcall app env)))
    (if (functionp response)
        (let ((status nil) (headers nil) (log '()))
          (funcall response (lambda (head)
                              (setf status (first head) headers (second head))
                              (lambda (text &key close)
                                (push (if close :closed text) log))))
          (values status headers (lambda () log)))
        response)))

(defun inner-app ()
  (lambda (env) (declare (ignore env)) (list 200 '(:content-type "text/plain") '("inner"))))

;;; The backend ---------------------------------------------------------------

(defun backend-in (environment)
  (let ((almighty-settei:*configuration* nil))
    (almighty-settei:load-settings
     :getenv (lambda (name)
               ;; What production requires.
               (cond ((string= name "SHISO_SITE_ORIGIN") "https://example.com")
                     ((string= name "SHISO_DATABASE_NAME") "db/example.db")))
     :dotenv nil :environment environment)
    (shiso:setting :server/backend)))

(define-test the-backend-is-hunchentoot-in-development-and-woo-elsewhere ()
  (assert-eq :hunchentoot (backend-in :development))
  (assert-eq :woo (backend-in :production))
  (assert-eq :woo (backend-in :test)))

;;; Who gets the stream ---------------------------------------------------------

(define-test only-this-machine-gets-the-stream ()
  (shiso:with-settings (:server/debugp t)
    (with-no-clients
      (let ((app (live-reload:wrap-live-reload (inner-app))))
        (flet ((stream-p (&rest env-args)
                 (functionp (funcall app (apply #'stream-request "/__shiso/live-reload"
                                                env-args)))))
          (assert-true (stream-p))
          (assert-true (stream-p :remote-addr "::1"))
          (assert-true (stream-p :remote-addr "::ffff:127.0.0.1"))
          (assert-false (stream-p :remote-addr "203.0.113.5"))
          (assert-false (stream-p :remote-addr nil))
          (dolist (name '("x-forwarded-for" "forwarded" "x-real-ip"))
            (assert-false (stream-p :headers (list name "203.0.113.5")) name))
          (shiso:with-settings (:server/client-ip-header "CF-Connecting-IP")
            (assert-false (stream-p :headers '("cf-connecting-ip" "203.0.113.5"))))
          (shiso:with-settings (:server/trusted-proxies '("127.0.0.0/8"))
            (assert-false (stream-p))))))))

;;; The page component --------------------------------------------------------

(define-test ac-live-reload-renders-nothing-without-debug ()
  (shiso:with-settings (:server/debugp nil)
    ;; The component's body returns NIL; a component call is a node that
    ;; renders it as nothing.
    (assert-equal "" (ah:render-to-string (shiso:ac-live-reload)))))

(define-test ac-live-reload-connects-with-datastar-in-debug ()
  (shiso:with-settings (:server/debugp t)
    (let ((html (ah:render-to-string (shiso:ac-live-reload))))
      (assert-true (search "data-init" html))
      (assert-true (search "/__shiso/live-reload?mode=datastar" html))
      (assert-true (search "openWhenHidden: true" html))
      (assert-true (search "hidden" html)))))

;;; The debug pages -----------------------------------------------------------

(define-test the-debug-500-page-reloads-with-event-source ()
  (let* ((env (th:make-test-env "/boom"))
         (response (errors::debug-page-response (make-condition 'simple-error :format-control "boom") "frames" env))
         (page (th:response-body response)))
    (assert-eql 500 (th:response-status response))
    (assert-true (search "new EventSource('/__shiso/live-reload')" page))
    (assert-true (search "addEventListener('reload'" page))
    (assert-true (search "location.reload()" page))
    (assert-false (search "datastar" (string-downcase page)) "no Datastar on a debug page")))

(define-test the-debug-404-page-reloads-with-event-source ()
  (let* ((env (th:make-test-env "/nope"))
         (response (errors::debug-404-response (make-condition 'errors:not-found) env))
         (page (th:response-body response)))
    (assert-eql 404 (th:response-status response))
    (assert-true (search "new EventSource('/__shiso/live-reload')" page))
    (assert-true (search "location.reload()" page))))

(define-test the-production-error-pages-have-no-script ()
  (let ((page (errors:default-error-page (make-condition 'errors:not-found))))
    (assert-false (search "EventSource" page))))

;;; The stream ----------------------------------------------------------------

(define-test the-stream-is-off-without-debug ()
  (with-no-clients
    (shiso:with-settings (:server/debugp nil)
      (let ((response (open-stream (live-reload:wrap-live-reload (inner-app)) (stream-request))))
        (assert-equal "inner" (th:response-body response)))
      (assert-eql 0 (live-reload:client-count)))))

(define-test the-stream-opens-in-debug ()
  (with-no-clients
    (shiso:with-settings (:server/debugp t)
      (multiple-value-bind (status headers log)
          (open-stream (live-reload:wrap-live-reload (inner-app)) (stream-request))
        (assert-eql 200 status)
        (assert-equal "text/event-stream; charset=utf-8" (getf headers :content-type))
        (assert-equal "no-cache" (getf headers :cache-control))
        (assert-equal "no" (getf headers :x-accel-buffering))
        (assert-equal '(": connected

") (funcall log) "a comment first, so that the browser sees it open")
        (assert-eql 1 (live-reload:client-count))))))

(define-test the-stream-answers-only-get-at-its-own-path ()
  (with-no-clients
    (shiso:with-settings (:server/debugp t)
      (let ((app (live-reload:wrap-live-reload (inner-app))))
        (assert-equal "inner" (th:response-body
                               (open-stream app (stream-request "/__shiso/other"))))
        (assert-equal "inner" (th:response-body
                               (open-stream app (stream-request "/__shiso/live-reload"
                                                                :method :post))))
        (assert-eql 0 (live-reload:client-count))))))

(define-test the-mode-picks-the-payload ()
  (with-no-clients
    (shiso:with-settings (:server/debugp t)
      (let ((app (live-reload:wrap-live-reload (inner-app))))
        (flet ((payload-for (&rest env-args)
                 (live-reload:close-all-clients)
                 (multiple-value-bind (status headers log)
                     (open-stream app (apply #'stream-request env-args))
                   (declare (ignore status headers))
                   (live-reload:notify-reload)
                   (first (funcall log)))))
          (assert-equal (live-reload:plain-payload)
                        (payload-for "/__shiso/live-reload"))
          (assert-equal (live-reload:plain-payload)
                        (payload-for "/__shiso/live-reload?mode=plain"))
          (assert-equal (live-reload:datastar-payload)
                        (payload-for "/__shiso/live-reload?mode=datastar"))
          (assert-equal (live-reload:datastar-payload)
                        (payload-for "/__shiso/live-reload?datastar=%7B%7D&mode=datastar"))
          (assert-equal (live-reload:datastar-payload)
                        (payload-for "/__shiso/live-reload" :headers '("datastar-request" "true")))
          (assert-equal (live-reload:plain-payload)
                        (payload-for "/__shiso/live-reload?mode=plain"
                                     :headers '("datastar-request" "true"))
                        "?mode=plain wins"))))))

(define-test the-stream-skips-the-session-and-csrf ()
  (with-no-clients
    (assert-true (server::sessionless-path-p "/__shiso/live-reload" nil))
    (shiso:with-settings (:server/debugp t)
      (let ((reached nil))
        ;; The whole stack: the stream answers before any middleware that
        ;; reads or writes a session, or opens a transaction.
        (let ((app (server:wrap-app (lambda (env) (declare (ignore env)) (setf reached t) (list 200 '() '()))
                                    :sessionless-prefixes nil)))
          (multiple-value-bind (status headers)
              (open-stream app (stream-request))
            (assert-eql 200 status)
            (assert-false (getf headers :set-cookie))
            (assert-false reached "the application wasn't called")))))
    ;; Off, a request for the path goes on to the application, with no session.
    (shiso:with-settings (:server/debugp nil)
      (let ((cookie nil))
        (let* ((app (server:wrap-app (inner-app) :sessionless-prefixes nil))
               (response (open-stream app (stream-request))))
          (setf cookie (getf (second response) :set-cookie))
          (assert-eql 200 (first response))
          (assert-false cookie))))))

;;; The registry ---------------------------------------------------------------

(define-test notify-reload-sends-each-client-its-payload ()
  (with-no-clients
    (multiple-value-bind (plain plain-log) (recording-writer)
      (multiple-value-bind (datastar datastar-log) (recording-writer)
        (live-reload:register-client plain :plain)
        (live-reload:register-client datastar :datastar)
        (assert-eql 2 (live-reload:notify-reload))
        (assert-equal (list (live-reload:plain-payload)) (funcall plain-log))
        (assert-equal (list (live-reload:datastar-payload)) (funcall datastar-log))
        (assert-eql 2 (live-reload:client-count))))))

(define-test the-payloads-are-valid-server-sent-events ()
  (assert-equal (format nil "event: reload~%data: 1~%~%") (live-reload:plain-payload))
  (let ((payload (live-reload:datastar-payload)))
    (assert-true (eql 0 (search (format nil "event: datastar-patch-elements~%") payload)))
    (assert-true (search (format nil "data: mode append~%") payload))
    (assert-true (search (format nil "data: selector body~%") payload))
    (assert-true (search "data: elements <script" payload))
    (assert-true (search "window.location.reload()</script>" payload))
    (assert-equal (format nil "~%~%") (subseq payload (- (length payload) 2))
                  "a blank line ends the event")))

(define-test notify-reload-removes-broken-clients ()
  (with-no-clients
    (multiple-value-bind (good log) (recording-writer)
      (live-reload:register-client (broken-writer) :plain)
      (live-reload:register-client good :plain)
      (live-reload:register-client (broken-writer) :datastar)
      (assert-eql 1 (live-reload:notify-reload) "only one tab was told")
      (assert-eql 1 (live-reload:client-count))
      (assert-equal (list (live-reload:plain-payload)) (funcall log))
      (assert-eql 1 (live-reload:notify-reload) "the good one stays"))))

(define-test notify-reload-with-no-clients-does-nothing ()
  (with-no-clients
    (assert-eql 0 (live-reload:notify-reload))))

(define-test close-all-clients-closes-and-forgets ()
  (with-no-clients
    (multiple-value-bind (one one-log) (recording-writer)
      (multiple-value-bind (two two-log) (recording-writer)
        (live-reload:register-client one :plain)
        (live-reload:register-client two :datastar)
        (assert-eql 2 (live-reload:close-all-clients))
        (assert-equal '(:closed) (funcall one-log))
        (assert-equal '(:closed) (funcall two-log))
        (assert-eql 0 (live-reload:client-count))
        (assert-eql 0 (live-reload:notify-reload))
        (assert-equal '(:closed) (funcall one-log) "nothing is written after the close")))))

(define-test close-all-clients-survives-a-broken-client ()
  (with-no-clients
    (live-reload:register-client (broken-writer) :plain)
    (assert-eql 1 (live-reload:close-all-clients))
    (assert-eql 0 (live-reload:client-count))))

(define-test a-server-thread-waits-until-its-stream-is-closed ()
  (with-no-clients
    (let* ((done nil)
           (client (live-reload:register-client (lambda (text &key close)
                                                  (declare (ignore text close)))
                                                :plain))
           (thread (bt2:make-thread
                    (lambda ()
                      (live-reload::wait-until-done client)
                      (setf done t)))))
      (sleep 0.2)
      (assert-false done "it waits while the stream is open")
      (live-reload:close-all-clients)
      (bt2:join-thread thread)
      (assert-true done "closing the stream lets it go"))))

;;; The editor ----------------------------------------------------------------

(define-test only-a-successful-compilation-asks-for-a-reload ()
  (flet ((result (successp) (list :compilation-result '() successp 0.1 nil nil)))
    (assert-true (live-reload:successful-compilation-p (list (result t))))
    (assert-false (live-reload:successful-compilation-p (list (result nil))))
    (assert-true (live-reload:successful-compilation-p (list (list (result nil) (result t))))
                 "several results, one succeeded")
    (assert-false (live-reload:successful-compilation-p :exited-non-locally))
    (assert-false (live-reload:successful-compilation-p (list "not a result")))
    (assert-false (live-reload:successful-compilation-p nil))))

(define-test the-editor-hooks-do-nothing-without-an-editor ()
  (let ((hooked (live-reload:install-editor-hooks)))
    (assert-true (listp hooked))
    (unless (or (find-package "SLYNK") (find-package "SWANK"))
      (assert-equal '() hooked))))
