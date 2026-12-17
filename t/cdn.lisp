(defpackage #:shiso/t/cdn
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:cdn #:shiso/cdn)
                    (#:cs #:shiso/changesets)
                    (#:server #:shiso/server)
                    (#:settei #:almighty-settei)
                    (#:management #:shiso/management)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/cdn)

;;; CDN purging: requests, the Cloudflare provider, the worker that gathers
;;; them, and what a request's transaction does with them. A fake transport
;;; stands in for curl, so no test reaches the network.

(defvar *calls* nil
  "The calls the fake transport got, newest first: (url headers body).")

(defvar *answers* nil
  "The answers the fake transport gives, in order: (status . body). The last
one repeats.")

(defvar *sleeps* nil)

(defvar *log* nil)

(defparameter +ok+ '(200 . "{\"success\":true,\"errors\":[],\"result\":{\"id\":\"x\"}}"))

(defun fake-post (url headers body)
  (push (list url headers body) *calls*)
  (let ((answer (if (rest *answers*) (pop *answers*) (first *answers*))))
    (values (car answer) (cdr answer))))

;;; The worker is a thread, and a thread sees the specials' global values, not
;;; the ones that a test binds. So the tests set the globals, and put them back.

(defun call-with-globals (alist thunk)
  "Call THUNK with the global values of the specials in ALIST, ((symbol . value)
...), set, then restore them."
  (let ((saved (mapcar (lambda (entry) (sb-ext:symbol-global-value (car entry))) alist)))
    (unwind-protect
         (progn
           (loop for (symbol . value) in alist
                 do (setf (sb-ext:symbol-global-value symbol) value))
           (funcall thunk))
      (loop for (symbol) in alist
            for old in saved
            do (setf (sb-ext:symbol-global-value symbol) old)))))

(defmacro with-global-settings (&body body)
  "Run BODY with this thread's settings as the program's, as the worker's
thread reads them."
  (let ((saved (gensym)))
    `(let ((,saved (sb-ext:symbol-global-value 'settei::*configuration*)))
       (unwind-protect
            (progn
              (setf (sb-ext:symbol-global-value 'settei::*configuration*) settei::*configuration*)
              ,@body)
         (setf (sb-ext:symbol-global-value 'settei::*configuration*) ,saved)))))

(defmacro with-cdn ((&rest settings) &body body)
  "Run BODY with the Cloudflare provider and the fake transport, answering 200
unless *ANSWERS* says otherwise. SETTINGS go on top. What is logged goes to
*LOG*. The worker is stopped on the way out. The zone and token come before
the provider, which checks that they are set."
  `(let ((log (make-string-output-stream)))
     (call-with-globals
      (list (cons '*calls* '())
            (cons '*answers* (list +ok+))
            (cons '*sleeps* '())
            (cons '*log* log)
            (cons 'cdn:*http-post-fn* 'fake-post)
            (cons 'cdn:*sleep-fn* (lambda (seconds) (push seconds *sleeps*)))
            (cons 'cdn:*coalesce-seconds* 0.05)
            (cons '*error-output* log))
      (lambda ()
        (shiso:with-settings (:cdn/zone-id "zone123"
                              :cdn/api-token "secret-token"
                              :shiso/site-origin "https://example.com"
                              :cdn/provider :cloudflare
                              ,@settings)
          (with-global-settings
            (let ((*error-output* log))
              (unwind-protect (progn ,@body)
                (cdn:stop-purge-worker)))))))))

(defun bodies ()
  "The bodies of the calls so far, oldest first."
  (reverse (mapcar #'third *calls*)))

(defun log-text ()
  (get-output-stream-string *log*))

;;; The providers

(define-test the-none-provider-logs-and-sends-nothing ()
  (with-cdn (:cdn/provider :none)
    (assert-true (shiso:purge-cdn :tags '("works") :urls '("/a") :wait t))
    (assert-true (shiso:purge-cdn :tags '("works")))
    (assert-false *calls*)
    (assert-false (cdn:purge-worker-running-p))
    (let ((text (log-text)))
      (assert-true (search "Would purge" text))
      (assert-true (search "works" text)))))

(define-test the-default-provider-is-none ()
  (shiso:with-settings ()
    (assert-eq :none (shiso:setting :cdn/provider))))

(define-test cloudflare-purges-tags-as-json ()
  (with-cdn ()
    (assert-true (shiso:purge-cdn :tags '("magazine" "home") :wait t))
    (assert-equal 1 (length *calls*))
    (destructuring-bind (url headers body) (first *calls*)
      (assert-equal "https://api.cloudflare.com/client/v4/zones/zone123/purge_cache" url)
      (assert-equal "Bearer secret-token" (cdr (assoc "Authorization" headers :test #'string=)))
      (assert-equal "application/json" (cdr (assoc "Content-Type" headers :test #'string=)))
      (assert-equal "{\"tags\":[\"magazine\",\"home\"]}" body))))

(define-test everything-is-one-call-that-covers-the-rest ()
  (with-cdn ()
    (shiso:purge-cdn :everything t :tags '("a") :urls '("/x") :wait t)
    (assert-equal '("{\"purge_everything\":true}") (bodies))))

(define-test paths-become-urls-with-the-site-origin ()
  (with-cdn ()
    (shiso:purge-cdn :urls '("/works" "https://other.example/x" "/a b\"c") :wait t)
    (assert-equal '("{\"files\":[\"https://example.com/works\",\"https://other.example/x\",\"https://example.com/a b\\\"c\"]}")
                  (bodies))))

(define-test a-site-origin-with-a-slash-is-not-doubled ()
  (with-cdn (:shiso/site-origin "https://example.com")
    (shiso:purge-cdn :urls '("/works") :wait t)
    (assert-false (search "com//works" (first (bodies))))))

(define-test prefixes-have-no-scheme ()
  (with-cdn ()
    (shiso:purge-cdn :prefixes '("/works" "https://other.example/gallery") :wait t)
    (assert-equal '("{\"prefixes\":[\"example.com/works\",\"other.example/gallery\"]}")
                  (bodies))))

(define-test tags-urls-and-prefixes-go-in-separate-calls ()
  (with-cdn ()
    (shiso:purge-cdn :tags '("a") :urls '("/b") :prefixes '("/c") :wait t)
    (assert-equal 3 (length *calls*))))

(define-test a-path-needs-a-site-origin ()
  (with-cdn (:shiso/site-origin nil)
    (assert-error 'shiso:cdn-error (shiso:purge-cdn :urls '("/works") :wait t))
    (assert-false *calls*)))

(define-test an-empty-purge-does-nothing ()
  (with-cdn ()
    (assert-false (shiso:purge-cdn :wait t))
    (assert-false (shiso:purge-cdn :tags '()))
    (assert-false *calls*)))

(define-test a-long-list-goes-in-chunks ()
  (with-cdn ()
    (shiso:purge-cdn :tags (loop for i below 250 collect (format nil "t~d" i)) :wait t)
    (assert-equal 3 (length *calls*))
    (flet ((count-in (body) (count #\, body)))
      (assert-equal '(99 99 49) (mapcar #'count-in (bodies))))
    (setf *calls* '())
    (shiso:purge-cdn :urls (loop for i below 65 collect (format nil "/p~d" i)) :wait t)
    (assert-equal '(29 29 4) (mapcar (lambda (body) (count #\, body)) (bodies)))))

(define-test duplicates-are-sent-once ()
  (with-cdn ()
    (shiso:purge-cdn :tags '("a" "b" "a") :wait t)
    (assert-equal '("{\"tags\":[\"a\",\"b\"]}") (bodies))))

;;; Failure

(define-test a-refused-purge-signals-with-the-reason-when-waiting ()
  (with-cdn ()
    (setf *answers* (list '(403 . "{\"success\":false,\"errors\":[{\"code\":10000,\"message\":\"Authentication error\"}]}")))
    (let ((condition (handler-case (shiso:purge-cdn :tags '("a") :wait t)
                       (shiso:cdn-error (condition) condition))))
      (assert-true condition)
      (assert-equal 403 (cdn:cdn-error-status condition))
      (assert-true (search "Authentication error" (princ-to-string condition))))))

(define-test an-answer-without-success-is-a-failure ()
  (with-cdn ()
    (setf *answers* (list '(200 . "{\"success\":false}")))
    (assert-error 'shiso:cdn-error (shiso:purge-cdn :tags '("a") :wait t))))

(define-test the-token-is-never-in-a-message ()
  (with-cdn ()
    (setf *answers* (list '(403 . "{\"success\":false}")))
    (let ((condition (handler-case (shiso:purge-cdn :tags '("a") :wait t)
                       (shiso:cdn-error (condition) condition))))
      (assert-false (search "secret-token" (princ-to-string condition))))))

(define-test too-many-requests-waits-and-tries-again ()
  (with-cdn ()
    (setf *answers* (list '(429 . "{}") '(429 . "{}") +ok+))
    (assert-true (shiso:purge-cdn :tags '("a") :wait t))
    (assert-equal 3 (length *calls*))
    (assert-equal '(5 15) (reverse *sleeps*))))

(define-test too-many-requests-gives-up-after-the-last-delay ()
  (with-cdn ()
    (setf *answers* (list '(429 . "{}")))
    (let ((condition (handler-case (shiso:purge-cdn :tags '("a") :wait t)
                       (shiso:cdn-error (condition) condition))))
      (assert-equal 429 (cdn:cdn-error-status condition))
      (assert-equal (1+ (length cdn:*retry-delays*)) (length *calls*))
      (assert-equal cdn:*retry-delays* (reverse *sleeps*)))))

(define-test the-token-is-not-in-the-curl-arguments ()
  ;; The real transport hands curl its headers on standard input.
  (let ((arguments nil))
    (th:with-stubbed-functions
        ((uiop:run-program (lambda (command &key input &allow-other-keys)
                             (setf arguments (list command (read-line input nil)))
                             (values (format nil "{\"success\":true}~%200") "" 0))))
      (multiple-value-bind (status body)
          (cdn::curl-post "https://x.example/p" '(("Authorization" . "Bearer secret-token"))
                          "{\"tags\":[\"a\"]}")
        (assert-equal 200 status)
        (assert-equal "{\"success\":true}" body)))
    (assert-false (search "secret-token" (format nil "~{~a~^ ~}" (first arguments))))
    (assert-equal '("curl" "-K" "-") (first arguments))))

(define-test curl-quotes-its-config-values ()
  (assert-equal "\"a\\\"b\\\\c\\nd\"" (cdn::config-string (format nil "a\"b\\c~%d"))))

;;; The worker

(define-test the-worker-gathers-requests-into-one-call ()
  (with-cdn ()
    (progn
      (setf cdn:*coalesce-seconds* 0.3)
      (shiso:purge-cdn :tags '("a"))
      (shiso:purge-cdn :tags '("b" "a"))
      (shiso:purge-cdn :tags '("c") :urls '("/x"))
      (assert-true (cdn:purge-worker-running-p))
      (assert-false *calls*)
      (cdn:stop-purge-worker)
      (assert-equal '("{\"tags\":[\"a\",\"b\",\"c\"]}"
                      "{\"files\":[\"https://example.com/x\"]}")
                    (bodies))
      (assert-false (cdn:purge-worker-running-p)))))

(define-test the-worker-sends-after-the-window ()
  (with-cdn ()
    (shiso:purge-cdn :tags '("a"))
    (loop repeat 100 until *calls* do (sleep 0.05))
    (assert-equal '("{\"tags\":[\"a\"]}") (bodies))
    ;; Later requests start a new window.
    (shiso:purge-cdn :tags '("b"))
    (loop repeat 100 until (rest *calls*) do (sleep 0.05))
    (assert-equal 2 (length *calls*))))

(define-test the-worker-sends-with-the-settings-of-the-request ()
  ;; The worker's thread sees the program's settings, not these.
  (with-cdn ()
    (shiso:with-settings (:cdn/zone-id "zone-of-the-request"
                          :shiso/site-origin "https://request.example")
      (shiso:purge-cdn :urls '("/a")))
    (cdn:stop-purge-worker)
    (assert-equal 1 (length *calls*))
    (assert-true (search "zone-of-the-request" (first (first *calls*))))
    (assert-equal '("{\"files\":[\"https://request.example/a\"]}") (bodies))))

(define-test a-purge-held-for-the-commit-keeps-the-settings-of-the-request ()
  (with-cdn ()
    (shiso:with-settings (:cdn/zone-id "zone-of-the-request")
      (cdn:call-with-purge-after-commit
       (lambda () (shiso:purge-cdn :tags '("a")))))
    (cdn:stop-purge-worker)
    (assert-true (search "zone-of-the-request" (first (first *calls*))))))

(define-test stopping-sends-what-the-worker-holds-at-once ()
  (with-cdn ()
    (progn
      (setf cdn:*coalesce-seconds* 3600)
      (shiso:purge-cdn :tags '("a"))
      (assert-false *calls*)
      (cdn:stop-purge-worker)
      (assert-equal 1 (length *calls*)))))

(define-test the-worker-logs-a-failure-and-goes-on ()
  (with-cdn ()
    (setf *answers* (list '(500 . "{\"success\":false,\"errors\":[{\"message\":\"boom\"}]}")
                          +ok+))
    (assert-true (shiso:purge-cdn :tags '("a")))
    (cdn:stop-purge-worker)
    (assert-true (search "failed" (log-text)))
    (shiso:purge-cdn :tags '("b"))
    (cdn:stop-purge-worker)
    (assert-equal 2 (length *calls*))))

(define-test the-worker-can-start-again-after-it-stops ()
  (with-cdn ()
    (shiso:purge-cdn :tags '("a"))
    (cdn:stop-purge-worker)
    (shiso:purge-cdn :tags '("b"))
    (assert-true (cdn:purge-worker-running-p))
    (cdn:stop-purge-worker)
    (assert-equal 2 (length *calls*))))

(define-test stopping-without-a-worker-does-nothing ()
  (with-cdn ()
    (assert-false (cdn:stop-purge-worker))))

;;; Transactions

(define-test a-purge-waits-for-the-commit ()
  (with-cdn ()
    (let ((during nil))
      (cdn:call-with-purge-after-commit
       (lambda ()
         (shiso:purge-cdn :tags '("a") :wait t)
         (setf during (length *calls*))))
      (assert-equal 0 during)
      (assert-equal 1 (length *calls*)))))

(define-test a-rolled-back-request-purges-nothing ()
  (with-cdn ()
    (catch 'rollback
      (cdn:call-with-purge-after-commit
       (lambda ()
         (shiso:purge-cdn :tags '("a") :wait t)
         (throw 'rollback nil))))
    (assert-error 'error
                  (cdn:call-with-purge-after-commit
                   (lambda ()
                     (shiso:purge-cdn :tags '("a") :wait t)
                     (error "failed"))))
    (assert-false *calls*)
    (assert-false (cdn:purge-worker-running-p))))

(define-test a-failure-after-the-commit-is-logged-not-signalled ()
  (with-cdn ()
    (setf *answers* (list '(500 . "{}")))
    (assert-equal :done
                  (cdn:call-with-purge-after-commit
                   (lambda ()
                     (shiso:purge-cdn :tags '("a") :wait t)
                     :done)))
    (assert-true (search "failed" (log-text)))))

(define-test nested-transactions-purge-once-at-the-outer-commit ()
  (with-cdn ()
    (cdn:call-with-purge-after-commit
     (lambda ()
       (cdn:call-with-purge-after-commit
        (lambda () (shiso:purge-cdn :tags '("a") :wait t)))
       (assert-false *calls*)))
    (assert-equal 1 (length *calls*))))

(define-test a-purge-outside-a-transaction-goes-at-once ()
  (with-cdn ()
    (shiso:purge-cdn :tags '("a") :wait t)
    (assert-equal 1 (length *calls*))))

;;; Models

(defmacro with-purging-model ((&rest options) &body body)
  `(th:with-isolated-registries (:models)
     (eval '(shiso:define-model purged-record
             ((title :field-type :char :max-length 40))
             ,@options))
     (th:with-memory-db (:tables (purged-record) :session-table t)
       ,@body)))

(cs:define-changeset purged-changeset ()
  (:model purged-record))

(defun save-record (&optional (title "Dune"))
  (let ((changeset (cs:cast 'purged-changeset :data (list (cons "title" title)))))
    (cs:validate-changeset changeset)
    (cs:save-changeset changeset)))

(define-test a-model-lists-its-tags ()
  (with-purging-model ((:purges "works" "home"))
    (assert-equal '("works" "home") (shiso/models:model-purges 'purged-record)))
  (with-purging-model ()
    (assert-false (shiso/models:model-purges 'purged-record))))

(define-test saving-a-model-with-tags-purges-them ()
  (with-cdn ()
    (with-purging-model ((:purges "works" "home"))
      (save-record)
      (cdn:stop-purge-worker)
      (assert-equal '("{\"tags\":[\"works\",\"home\"]}") (bodies)))))

(define-test saving-a-model-without-tags-purges-nothing ()
  (with-cdn ()
    (with-purging-model ()
      (save-record)
      (cdn:stop-purge-worker)
      (assert-false *calls*)
      (assert-false (cdn:purge-worker-running-p)))))

(defun post-through-atomic-requests (thunk)
  "Run THUNK as a POST, behind the request transaction. Return its value, or
the condition it signalled."
  (let ((app (server::wrap-atomic-requests
              (lambda (env) (declare (ignore env)) (funcall thunk)))))
    (handler-case (funcall app (th:make-test-env "/save" :method :post))
      (error (condition) condition))))

(define-test a-committed-request-purges-its-models-tags ()
  (with-cdn ()
    (with-purging-model ((:purges "works"))
      (post-through-atomic-requests
       (lambda ()
         (save-record)
         (assert-false *calls*)
         (list 200 '() '("saved"))))
      (cdn:stop-purge-worker)
      (assert-equal '("{\"tags\":[\"works\"]}") (bodies))
      (assert-equal 1 (mito:count-dao 'purged-record)))))

(define-test a-rolled-back-request-purges-nothing-and-saves-nothing ()
  (with-cdn ()
    (with-purging-model ((:purges "works"))
      (let ((result (post-through-atomic-requests
                     (lambda ()
                       (save-record)
                       (error "The request failed after the save.")))))
        (assert-true (typep result 'error)))
      (cdn:stop-purge-worker)
      (assert-false *calls*)
      (assert-equal 0 (mito:count-dao 'purged-record)))))

(define-test the-admin-delete-purges-the-models-tags ()
  (with-cdn ()
    (shiso/t/admin::with-note-admin ((:list-display title))
      (let ((metadata (gethash (find-symbol "ADMIN-NOTE" :shiso/t/admin)
                               shiso/models:*model-registry*)))
        (setf (shiso/models/metadata:model-metadata-purges metadata) '("notes")))
      (shiso/t/admin::make-note "x")
      (let ((id (mito:object-id (shiso/t/admin::first-note))))
        (shiso/t/admin::admin-post "/admin-note/build"
                                   (format nil "/admin-note/~D/delete" id) nil))
      (cdn:stop-purge-worker)
      (assert-equal '("{\"tags\":[\"notes\"]}") (bodies))
      (assert-equal 0 (shiso/t/admin::note-count)))))

(define-test the-admin-delete-of-a-model-without-tags-purges-nothing ()
  (with-cdn ()
    (shiso/t/admin::with-note-admin ((:list-display title))
      (shiso/t/admin::make-note "x")
      (let ((id (mito:object-id (shiso/t/admin::first-note))))
        (shiso/t/admin::admin-post "/admin-note/build"
                                   (format nil "/admin-note/~D/delete" id) nil))
      (cdn:stop-purge-worker)
      (assert-false *calls*))))

;;; Settings

(define-test cloudflare-needs-a-zone-and-a-token ()
  (assert-error 'shiso:setting-invalid
                (shiso:with-settings (:cdn/zone-id nil :cdn/api-token "t"
                                      :cdn/provider :cloudflare)
                  nil))
  (assert-error 'shiso:setting-invalid
                (shiso:with-settings (:cdn/zone-id "z" :cdn/api-token nil
                                      :cdn/provider :cloudflare)
                  nil))
  (shiso:with-settings (:cdn/zone-id "z" :cdn/api-token "t" :cdn/provider :cloudflare)
    (assert-eq :cloudflare (shiso:setting :cdn/provider))))

(define-test an-empty-zone-or-token-counts-as-not-set ()
  (dolist (blank '("" "  " "
"))
    (assert-error 'shiso:setting-invalid
                  (shiso:with-settings (:cdn/zone-id blank :cdn/api-token "t"
                                        :cdn/provider :cloudflare)
                    nil))
    (assert-error 'shiso:setting-invalid
                  (shiso:with-settings (:cdn/zone-id "z" :cdn/api-token blank
                                        :cdn/provider :cloudflare)
                    nil))))

;;; The command

(defun run-purge-cache (&rest args)
  "Run the purge-cache command with ARGS. Return the exit statuses asked for,
and what went to *ERROR-OUTPUT* and *STANDARD-OUTPUT*."
  (let ((statuses '())
        (errors (make-string-output-stream))
        (out (make-string-output-stream)))
    (th:with-stubbed-functions
        ((uiop:quit (lambda (&optional (code 0) finish-output)
                      (declare (ignore finish-output))
                      (push code statuses)
                      nil))
         (shiso:settings-loaded-p (lambda (&rest args)
                                    (declare (ignore args))
                                    t)))
      (let ((*error-output* errors)
            (*standard-output* out))
        (management:run-cli (cons "purge-cache" args)
                            :setup-db nil :serve (lambda ()))))
    (values (nreverse statuses)
            (get-output-stream-string errors)
            (get-output-stream-string out))))

(define-test purge-cache-everything-purges-and-exits-clean ()
  (with-cdn ()
    (multiple-value-bind (statuses errors out) (run-purge-cache "--everything")
      (declare (ignore errors))
      (assert-equal '("{\"purge_everything\":true}") (bodies))
      (assert-false (remove 0 statuses))
      (assert-true (search "everything" out)))))

(define-test purge-cache-takes-repeated-tags-and-urls ()
  (with-cdn ()
    (run-purge-cache "--tag" "a" "--tag" "b" "--url" "/x" "--url" "/y")
    (assert-equal '("{\"tags\":[\"a\",\"b\"]}"
                    "{\"files\":[\"https://example.com/x\",\"https://example.com/y\"]}")
                  (bodies))))

(define-test purge-cache-exits-1-when-the-cdn-refuses ()
  (with-cdn ()
    (setf *answers* (list '(403 . "{\"success\":false,\"errors\":[{\"message\":\"Nope\"}]}")))
    (multiple-value-bind (statuses errors) (run-purge-cache "--everything")
      (assert-true (member 1 statuses))
      (assert-true (search "Nope" errors))
      (assert-false (search "secret-token" errors)))))

(define-test purge-cache-exits-1-when-told-nothing-to-purge ()
  (with-cdn ()
    (multiple-value-bind (statuses errors) (run-purge-cache)
      (assert-true (member 1 statuses))
      (assert-true (search "--everything" errors))
      (assert-false *calls*))))

(define-test purge-cache-with-no-provider-logs-and-exits-clean ()
  (with-cdn (:cdn/provider :none)
    (let ((statuses (run-purge-cache "--everything")))
      (assert-false (remove 0 statuses))
      (assert-false *calls*))))
