(defpackage #:shiso/t/rate-limit
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:rl #:shiso/rate-limit)
                    (#:address #:shiso/client-address)
                    (#:errors #:shiso/errors)
                    (#:cache #:shiso/cache)
                    (#:user #:shiso/auth/user)
                    (#:store #:shiso/auth/session-store)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/rate-limit)

;;; Rate limits: the 429 condition, the memory store, the client's address,
;;; :rate-limit on routes and modules, and failed sign-in attempts.

(defvar *time* 0 "The time the test clock shows, in seconds.")

(defmacro with-clean-state (&body body)
  "Fresh routes, modules, error pages, rate limits and store, with a clock
the test moves by hand, and debug mode off."
  `(th:with-isolated-registries (:routes (:modules :keep (:shiso-auth)) :error-pages
                                 :rate-limits)
     (let* ((*time* 1000)
            (rl:*clock* (lambda () *time*))
            (errors:*debug* nil)
            (errors:*log-client-errors* nil)
            (errors:*static-error-root* #p"/nonexistent/shiso-errors/")
            (*error-output* (make-broadcast-stream)))
       ,@body)))

(defun advance (seconds)
  (incf *time* seconds))

(defun status (response) (th:response-status response))
(defun header (response name) (th:response-header response name))
(defun body (response) (th:response-body response))

;;; The condition

(define-test abort-with-429-carries-retry-after ()
  (let ((c (handler-case (shiso:abort-with 429 :retry-after 30 :message "Slow down")
             (shiso:too-many-requests (c) c))))
    (assert-eql 429 (shiso:http-error-status c))
    (assert-eql 30 (shiso:retry-after c))
    (assert-equal "Slow down" (shiso:http-error-message c))))

(define-test abort-with-other-statuses-ignore-retry-after ()
  (let ((warned nil))
    (handler-bind ((warning (lambda (w) (setf warned t) (muffle-warning w))))
      (assert-true (typep (handler-case (shiso:abort-with 400 :retry-after 5)
                            (shiso:http-error (c) c))
                          'shiso:bad-request)))
    (assert-true warned)))

(define-test a-429-response-says-when-to-retry ()
  (with-clean-state
    (let ((c (make-condition 'shiso:too-many-requests :retry-after 42 :message "Wait")))
      (let ((html (errors:render-error-response c (th:make-test-env "/x"))))
        (assert-eql 429 (status html))
        (assert-equal "42" (header html :retry-after))
        (assert-true (search "429 Too Many Requests" (body html)))
        (assert-true (search "Wait" (body html))))
      (let ((json (errors:render-error-response
                   c (th:make-test-env "/x" :accept "application/json"))))
        (assert-equal "application/problem+json; charset=utf-8" (header json :content-type))
        (assert-equal "42" (header json :retry-after))
        (assert-true (search "\"status\":429" (body json))))
      (let ((fragment (errors:render-error-response c (th:make-test-env "/x" :hx t))))
        (assert-equal "42" (header fragment :retry-after))
        (assert-false (search "<html" (body fragment))))
      (shiso:define-error-page 429 (c)
        (format nil "<p>Back in ~D seconds</p>" (shiso:retry-after c)))
      (let ((custom (errors:render-error-response c (th:make-test-env "/x"))))
        (assert-equal "<p>Back in 42 seconds</p>" (body custom))
        (assert-equal "42" (header custom :retry-after))))))

(define-test a-429-without-retry-after-has-no-header ()
  (let ((r (errors:render-error-response (make-condition 'shiso:too-many-requests)
                                         (th:make-test-env "/x"))))
    (assert-false (header r :retry-after))))

;;; The memory store

(define-test the-store-counts-hits-in-a-sliding-window ()
  (with-clean-state
    (let ((store (make-instance 'shiso:memory-rate-limit-store)))
      (assert-equal '(t 2 10) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      (advance 4)
      (assert-equal '(t 1 6) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      (assert-equal '(t 0 6) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      ;; Full: the first hit leaves the window in 6 seconds.
      (assert-equal '(nil 0 6) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      (assert-equal '(nil 0 6) (multiple-value-list (shiso:store-peek store "k" 3 10)))
      (advance 5.5)
      (assert-equal '(nil 0 1) (multiple-value-list (shiso:store-peek store "k" 3 10)))
      ;; The first hit has left; the other two are still in the window.
      (advance 1)
      (assert-equal '(t 0 4) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      (assert-equal '(nil 0 4) (multiple-value-list (shiso:store-hit store "k" 3 10)))
      ;; Another key has its own count.
      (assert-true (shiso:store-hit store "other" 3 10))
      (shiso:store-reset store "k")
      (assert-equal '(t 3 10) (multiple-value-list (shiso:store-peek store "k" 3 10))))))

(define-test the-store-records-events-past-the-limit ()
  (with-clean-state
    (let ((store (make-instance 'shiso:memory-rate-limit-store)))
      (assert-equal '(t 1 60) (multiple-value-list (shiso:store-record store "f" 2 60)))
      (advance 10)
      (assert-equal '(nil 0 50) (multiple-value-list (shiso:store-record store "f" 2 60)))
      (advance 10)
      ;; The newest two count: the oldest is forgotten.
      (assert-equal '(nil 0 50) (multiple-value-list (shiso:store-record store "f" 2 60)))
      (shiso:store-clear store)
      (assert-true (shiso:store-peek store "f" 2 60)))))

(define-test a-blocked-check-of-several-limits-records-nothing ()
  (with-clean-state
    (let ((store (make-instance 'shiso:memory-rate-limit-store))
          (entries '(("a" 1 10) ("b" 5 100))))
      (assert-true (shiso:store-hit-all store entries))
      (multiple-value-bind (allowed remaining retry index) (shiso:store-hit-all store entries)
        (assert-false allowed)
        (assert-eql 0 remaining)
        (assert-eql 10 retry)
        (assert-eql 0 index))
      ;; "b" saw one hit, not two.
      (assert-eql 4 (nth-value 1 (shiso:store-peek store "b" 5 100))))))

(defclass refusing-store (shiso:rate-limit-store) ()
  (:documentation "A store that refuses everything, and says to retry now."))

(defmethod shiso:store-peek ((store refusing-store) key limit window)
  (declare (ignore key limit window))
  (values nil 0 0))

(define-test a-refusal-without-seconds-still-refuses ()
  (assert-false (shiso:store-hit-all (make-instance 'refusing-store) '(("k" 1 10)))))

(define-test the-store-forgets-keys-past-its-cap ()
  (with-clean-state
    (let ((store (make-instance 'shiso:memory-rate-limit-store :max-entries 100)))
      (dotimes (i 250)
        (advance 1/100)
        (shiso:store-hit store (format nil "key-~D" i) 5 3600))
      (assert-true (<= (hash-table-count (rl::store-table store)) 100))
      ;; The newest keys are kept.
      (assert-eql 4 (nth-value 1 (shiso:store-peek store "key-249" 5 3600))))))

(define-test the-store-sweeps-expired-keys ()
  (with-clean-state
    (let ((store (make-instance 'shiso:memory-rate-limit-store)))
      (dotimes (i 10)
        (shiso:store-hit store (format nil "old-~D" i) 5 10))
      (advance 11)
      (dotimes (i rl::+sweep-interval+)
        (shiso:store-peek store "new" 5 10))
      (assert-eql 0 (hash-table-count (rl::store-table store))))))

(define-test the-store-counts-exactly-across-threads ()
  (let* ((store (make-instance 'shiso:memory-rate-limit-store))
         (allowed 0)
         (lock (bt:make-lock))
         (threads (loop repeat 8
                        collect (bt:make-thread
                                 (lambda ()
                                   (dotimes (i 50)
                                     (when (shiso:store-hit store "shared" 100 3600)
                                       (bt:with-lock-held (lock) (incf allowed)))))))))
    (mapc #'bt:join-thread threads)
    (assert-eql 100 allowed)))

(define-test check-rate-limit-and-enforce-rate-limit ()
  (with-clean-state
    (assert-equal '(t 1 60) (multiple-value-list (shiso:check-rate-limit "x" :limit 2 :per :minute)))
    (assert-true (shiso:check-rate-limit "x" :limit 2 :per :minute :consume nil))
    (assert-eql 0 (shiso:enforce-rate-limit "x" :limit 2 :per :minute))
    (let ((c (handler-case (shiso:enforce-rate-limit "x" :limit 2 :per :minute :message "No more")
               (shiso:too-many-requests (c) c))))
      (assert-eql 60 (shiso:retry-after c))
      (assert-equal "No more" (shiso:http-error-message c)))
    (shiso:reset-rate-limit "x")
    (assert-true (shiso:check-rate-limit "x" :limit 2 :per :minute))
    (shiso:clear-rate-limits)
    (assert-eql 2 (nth-value 1 (shiso:check-rate-limit "x" :limit 2 :per 60 :consume nil)))
    (shiso:with-settings (:rate-limit/enabled nil)
      (dotimes (i 5)
        (assert-true (shiso:check-rate-limit "y" :limit 1 :per :minute))))))

;;; Policies

(define-test policies-resolve-to-rules ()
  (with-clean-state
    (shiso:define-rate-limit :form (:limit 5 :per :hour :methods :post))
    (assert-equal '((:limit 5 :per 3600 :by :ip :methods :post :scope nil :message nil))
                  (rl:resolve-rate-limit :form))
    (assert-equal '((:limit 2 :per 3600 :by :user :methods :post :scope nil :message nil))
                  (rl:resolve-rate-limit '(:form :limit 2 :by :user)))
    (assert-equal 2 (length (rl:resolve-rate-limit '((:limit 3 :per :minute) :form))))
    (assert-equal '() (rl:resolve-rate-limit nil))
    (assert-equal '() (rl:resolve-rate-limit :none))
    (assert-error 'error (rl:resolve-rate-limit :undefined))
    (assert-error 'error (rl:resolve-rate-limit '(:limit 0 :per 60)))
    (assert-error 'error (rl:resolve-rate-limit '(:limit 5)))
    (assert-error 'error (rl:resolve-rate-limit '(:limit 5 :per :fortnight)))
    (assert-error 'error (rl:resolve-rate-limit '(:limit 5 :per 60 :colour :red)))
    (assert-error 'error (eval '(shiso:define-rate-limit :bad (:limit -1 :per 60))))
    (shiso:remove-rate-limit :form)
    (assert-false (shiso:find-rate-limit :form))))

(define-test lists-of-rules-and-names ()
  (with-clean-state
    (shiso:define-rate-limit :burst (:limit 10 :per :minute))
    (shiso:define-rate-limit :daily (:limit 300 :per :day))
    (assert-equal '(60 86400) (mapcar (lambda (r) (getf r :per))
                                      (rl:resolve-rate-limit '(:burst :daily))))
    (assert-equal '(60 120) (mapcar (lambda (r) (getf r :per))
                                    (rl:resolve-rate-limit '(:burst (:limit 2 :per 120)))))
    (assert-equal '(5) (mapcar (lambda (r) (getf r :limit))
                               (rl:resolve-rate-limit '((:burst :limit 5)))))
    ;; A policy is made of rules: it can't name another policy.
    (assert-error 'error (eval '(shiso:define-rate-limit :both ((:limit 3 :per :minute) :daily))))
    (assert-error 'error (rl:resolve-rate-limit '(:burst :limt 2)))
    (assert-error 'error (rl:resolve-rate-limit '(:burst :limit)))))

(define-test overrides-are-checked-when-defined ()
  (with-clean-state
    (dolist (spec '((:form :limit) (:form :limit 0) (:form :per :fortnight)
                    (:form :limt 2) ((:form :methods "post"))))
      (assert-error 'error (rl:validate-rate-limit-spec spec) spec))
    (dolist (spec '((:form :limit 2) (:burst :daily) (:form (:limit 2 :per 60)) :undefined-yet))
      (assert-equal spec (rl:validate-rate-limit-spec spec)))))

;;; The client's address

(defun address-of (remote &rest headers)
  (shiso:client-address (th:make-test-env "/" :remote-addr remote :headers headers)))

(define-test addresses-are-normalized ()
  (assert-equal "127.0.0.1" (rl:normalize-address "::ffff:127.0.0.1"))
  (assert-equal "127.0.0.1" (rl:normalize-address "::FFFF:7f00:1"))
  (assert-equal "2001:db8::1" (rl:normalize-address "[2001:DB8:0::1]:443"))
  (assert-equal "192.0.2.1" (rl:normalize-address "192.0.2.1:8080"))
  (assert-equal "1:0:0:1::1" (rl:normalize-address "1:0:0:1:0:0:0:1"))
  (assert-equal "2001:db8:0:1:1:1:1:1" (rl:normalize-address "2001:db8:0:1:1:1:1:1"))
  (assert-equal "::" (rl:normalize-address "::"))
  (assert-equal "::1" (rl:normalize-address "0:0:0:0:0:0:0:1"))
  (assert-equal "fe80::1" (rl:normalize-address "fe80::1%en0"))
  (assert-equal "::102:304" (rl:normalize-address "::1.2.3.4"))
  (dolist (bad '("999.1.1.1" "1.2.3" "1::2::3" "1:2:3:4:5:6:7:8:9" "hello" "" "1.2.3.4.5"
                 "[::1]junk" "[::1]:" "[::1]:x" "192.0.2.1:abc" "192.0.2.1:" "1.2.3.4::"
                 "1.2.3.4::5"))
    (assert-false (rl:normalize-address bad) bad)))

(define-test ipv6-clients-count-by-their-64 ()
  (assert-equal "2001:db8:1:2::/64" (rl:address-bucket "2001:db8:1:2:aaaa::7"))
  (assert-equal "2001:db8:1:2::/64" (rl:address-bucket "[2001:DB8:1:2::9]:443"))
  (assert-equal "::1" (rl:address-bucket "::1"))
  (assert-equal "127.0.0.1" (rl:address-bucket "::ffff:127.0.0.1"))
  (assert-equal "198.51.100.1" (rl:address-bucket "198.51.100.1"))
  (assert-equal "unknown" (rl:address-bucket "unknown")))

(define-test networks-are-parsed-strictly ()
  (dolist (bad (list "10.0.0.0/+8" "10.0.0.0/ 8" "10.0.0.0/" "10.0.0.0/33" "nginx" 5 nil))
    (assert-false (address::parse-network bad) bad))
  (assert-equal '(:ipv4 167772160 8) (address::parse-network "10.0.0.0/8")))

(define-test the-connecting-address-is-the-client-by-default ()
  (with-clean-state
    (assert-equal "203.0.113.5" (address-of "203.0.113.5" "x-forwarded-for" "1.2.3.4"))
    (assert-equal "127.0.0.1" (address-of "::ffff:127.0.0.1"))
    (assert-false (shiso:client-address nil))))

(define-test a-trusted-proxy-forwards-the-address ()
  (with-clean-state
    (shiso:with-settings (:server/trusted-proxies '("127.0.0.1" "10.0.0.0/8" "2001:db8::/32"))
      ;; An untrusted client's header is ignored.
      (assert-equal "203.0.113.5" (address-of "203.0.113.5" "x-forwarded-for" "1.2.3.4"))
      ;; Read from the right, past the trusted proxies: the left part is the
      ;; client's own claim.
      (assert-equal "198.51.100.7"
                    (address-of "10.0.0.2" "x-forwarded-for" "6.6.6.6, 198.51.100.7, 10.0.0.9"))
      (assert-equal "198.51.100.7"
                    (address-of "::ffff:127.0.0.1" "x-forwarded-for" "198.51.100.7"))
      (assert-equal "2a00:1450::1"
                    (address-of "2001:db8::5" "x-forwarded-for" "2a00:1450:0::1, 2001:db8::9"))
      ;; No header, or nothing but proxies in it: the proxy's own address.
      (assert-equal "10.0.0.2" (address-of "10.0.0.2"))
      (assert-equal "10.0.0.2" (address-of "10.0.0.2" "x-forwarded-for" "10.1.1.1"))
      ;; Something that isn't an address stops the walk.
      (assert-equal "10.0.0.2" (address-of "10.0.0.2" "x-forwarded-for" "1.2.3.4, junk")))
    (shiso:with-settings (:server/trusted-proxies '("127.0.0.1")
                          :server/client-ip-header "CF-Connecting-IP")
      (assert-equal "198.51.100.9"
                    (address-of "127.0.0.1" "cf-connecting-ip" "198.51.100.9"
                                "x-forwarded-for" "6.6.6.6")))))

(define-test an-untrusted-local-proxy-is-logged-once ()
  (with-clean-state
    (flet ((logged (remote &rest headers)
             (let ((*error-output* (make-string-output-stream)))
               (apply #'address-of remote headers)
               (get-output-stream-string *error-output*))))
      (let ((address::*untrusted-proxy-noted* nil))
        ;; No header, or not from loopback: nothing to say.
        (assert-equal "" (logged "127.0.0.1"))
        (assert-equal "" (logged "203.0.113.5" "x-forwarded-for" "1.2.3.4"))
        (let ((text (logged "127.0.0.1" "x-forwarded-for" "198.51.100.7")))
          (assert-true (search "RATE-LIMIT" text))
          (assert-true (search ":server/trusted-proxies" text)))
        ;; Once only.
        (assert-equal "" (logged "::1" "x-forwarded-for" "198.51.100.7")))
      (let ((address::*untrusted-proxy-noted* nil))
        ;; A trusted proxy is configured as it should be.
        (shiso:with-settings (:server/trusted-proxies '("127.0.0.1"))
          (assert-equal "" (logged "127.0.0.1" "x-forwarded-for" "198.51.100.7")))
        (assert-true (search "RATE-LIMIT" (logged "::1" "x-forwarded-for" "198.51.100.7")))))))

(define-test trusted-proxies-must-be-addresses-or-networks ()
  (assert-error 'error
                (shiso:with-settings (:server/trusted-proxies '("10.0.0.0/8" "nginx"))
                  t))
  (assert-error 'shiso:setting-invalid
                (shiso:with-settings (:server/trusted-proxies '("10.0.0.0/+8"))
                  t)))

;;; Routes and modules

(defun hit (module path &key (method :get) (remote "127.0.0.1") session accept)
  "Request PATH from MODULE directly, without the error middleware."
  (lack/component:call (shiso:get-module module)
                       (th:make-test-env path :method method :remote-addr remote
                                              :accept (or accept "text/html")
                                              :session session)))

(defun statuses (module path n &rest args)
  (loop repeat n collect (status (apply #'hit module path args))))

(defun ok () (shiso:http-response "ok"))

(define-test an-inline-limit-on-a-route ()
  (with-clean-state
    (eval '(shiso:define-module rl-inline
            (:urls (:get "/" ok "index" :rate-limit (:limit 2 :per :minute))
                   (:get "/free" ok "free"))))
    (assert-equal '(200 200 429) (statuses :rl-inline "/" 3))
    (let ((r (hit :rl-inline "/")))
      (assert-equal "60" (header r :retry-after)))
    ;; Another client, and another route, are counted apart.
    (assert-eql 200 (status (hit :rl-inline "/" :remote "198.51.100.1")))
    (assert-equal '(200 200 200) (statuses :rl-inline "/free" 3))
    (advance 61)
    (assert-eql 200 (status (hit :rl-inline "/")))))

(define-test one-ipv6-network-shares-a-count ()
  (with-clean-state
    (eval '(shiso:define-module rl-six
            (:urls (:get "/" ok "index" :rate-limit (:limit 1 :per :minute)))))
    (assert-eql 200 (status (hit :rl-six "/" :remote "2001:db8:1:2::1")))
    (assert-eql 429 (status (hit :rl-six "/" :remote "2001:db8:1:2::ffff")))
    (assert-eql 200 (status (hit :rl-six "/" :remote "2001:db8:1:3::1")))
    ;; The client's own address is still the whole address.
    (assert-equal "2001:db8:1:2::ffff"
                  (shiso:client-address (th:make-test-env "/" :remote-addr "2001:db8:1:2::ffff")))))

(define-test a-named-limit-with-overrides ()
  (with-clean-state
    (shiso:define-rate-limit :tight (:limit 1 :per :hour :message "Once an hour"))
    (eval '(shiso:define-module rl-named
            (:urls (:get "/a" ok "a" :rate-limit :tight)
                   (:get "/b" ok "b" :rate-limit (:tight :limit 2)))))
    (assert-equal '(200 429) (statuses :rl-named "/a" 2))
    (assert-true (search "Once an hour" (body (hit :rl-named "/a"))))
    (assert-equal '(200 200 429) (statuses :rl-named "/b" 3))
    ;; Redefining the policy takes effect at once.
    (shiso:define-rate-limit :tight (:limit 5 :per :hour))
    (assert-eql 200 (status (hit :rl-named "/a")))))

(define-test several-rules-count-together ()
  (with-clean-state
    (eval '(shiso:define-module rl-several
            (:urls (:get "/" ok "index"
                    :rate-limit ((:limit 2 :per :minute) (:limit 3 :per :hour))))))
    (assert-equal '(200 200 429) (statuses :rl-several "/" 3))
    (advance 61)
    ;; The refused request wasn't counted against the hourly rule.
    (assert-eql 200 (status (hit :rl-several "/")))
    (let ((r (hit :rl-several "/")))
      (assert-eql 429 (status r))
      (assert-equal "3539" (header r :retry-after)))))

(define-test a-module-limit-is-inherited-or-removed ()
  (with-clean-state
    (eval '(shiso:define-module rl-module
            (:rate-limit (:limit 1 :per :minute))
            (:urls (:get "/a" ok "a")
                   (:get "/b" ok "b")
                   (:get "/open" ok "open" :rate-limit nil)
                   (:get "/none" ok "none" :rate-limit :none))))
    (assert-equal '(200 429) (statuses :rl-module "/a" 2))
    ;; Each route has its own count.
    (assert-equal '(200 429) (statuses :rl-module "/b" 2))
    (assert-equal '(200 200 200) (statuses :rl-module "/open" 3))
    (assert-equal '(200 200 200) (statuses :rl-module "/none" 3))
    (assert-equal '(:limit 1 :per :minute)
                  (shiso/modules:module-rate-limit (shiso:get-module :rl-module)))))

(define-test a-limit-on-some-methods ()
  (with-clean-state
    (eval '(shiso:define-module rl-methods
            (:urls ((:get :post) "/form" ok "form"
                    :rate-limit (:limit 1 :per :minute :methods (:post)))
                   ((:get :put) "/thing" ok "thing"
                    :rate-limit (:limit 1 :per :minute :methods :unsafe)))))
    (assert-equal '(200 200 200) (statuses :rl-methods "/form" 3))
    (assert-equal '(200 429) (statuses :rl-methods "/form" 2 :method :post))
    (assert-equal '(200 200) (statuses :rl-methods "/thing" 2))
    (assert-equal '(200 429) (statuses :rl-methods "/thing" 2 :method :put))))

(defun session-with (&key user-id)
  (let ((session (make-hash-table :test 'equal)))
    (when user-id (setf (gethash :user-id session) user-id))
    session))

(defun ip-unless-header (env)
  (unless (shiso/internal:env-header env "x-exempt")
    (shiso:client-address env)))

(define-test limits-count-by-user-session-or-function ()
  (with-clean-state
    (eval '(shiso:define-module rl-by
            (:urls (:get "/user" ok "user" :rate-limit (:limit 1 :per :minute :by :user))
                   (:get "/session" ok "session" :rate-limit (:limit 1 :per :minute :by :session))
                   (:get "/fn" ok "fn" :rate-limit (:limit 1 :per :minute :by ip-unless-header)))))
    ;; Two users at one address have a count each.
    (assert-equal '(200 429) (statuses :rl-by "/user" 2 :session (session-with :user-id 1)))
    (assert-eql 200 (status (hit :rl-by "/user" :session (session-with :user-id 2))))
    ;; Without a user, the address counts.
    (assert-equal '(200 429) (statuses :rl-by "/user" 2 :session (session-with)))
    ;; Sessions: the test env's session id is "test-sid".
    (assert-equal '(200 429) (statuses :rl-by "/session" 2 :session (session-with)))
    (assert-eql 200 (status (hit :rl-by "/session" :remote "198.51.100.3")))
    ;; The function's NIL exempts the request.
    (assert-equal '(200 429) (statuses :rl-by "/fn" 2))
    (assert-eql 200 (status (lack/component:call
                             (shiso:get-module :rl-by)
                             (th:make-test-env "/fn" :headers '("x-exempt" "1")))))))

(define-test routes-can-share-a-count ()
  (with-clean-state
    (eval '(shiso:define-module rl-scope
            (:rate-limit (:limit 2 :per :minute :scope "forms"))
            (:urls (:get "/a" ok "a")
                   (:get "/b" ok "b"))))
    (assert-eql 200 (status (hit :rl-scope "/a")))
    (assert-eql 200 (status (hit :rl-scope "/b")))
    (assert-eql 429 (status (hit :rl-scope "/a")))))

(define-test a-rejected-path-uses-no-quota ()
  (with-clean-state
    (eval '(shiso:define-module rl-typed
            (:urls (:get "/n/<int:id>" (lambda (id) (shiso:http-response (princ-to-string id)))
                    "n" :rate-limit (:limit 1 :per :minute)))))
    (hit :rl-typed "/n/abc")
    (assert-eql 200 (status (hit :rl-typed "/n/1")))
    (assert-eql 429 (status (hit :rl-typed "/n/2")))))

(define-test a-429-is-never-cached ()
  (with-clean-state
    (eval '(shiso:define-module rl-cached
            (:cache (:public :max-age 60))
            (:urls (:get "/" ok "index" :rate-limit (:limit 1 :per :minute)))))
    (let ((app (cache:wrap-cache-headers
                (lambda (env) (lack/component:call (shiso:get-module :rl-cached) env)))))
      (assert-equal "public, max-age=60"
                    (header (funcall app (th:make-test-env "/")) :cache-control))
      (let ((r (funcall app (th:make-test-env "/"))))
        (assert-eql 429 (status r))
        (assert-false (header r :cache-control))))))

(define-test limits-can-be-turned-off ()
  (with-clean-state
    (eval '(shiso:define-module rl-off
            (:urls (:get "/" ok "index" :rate-limit (:limit 1 :per :minute)))))
    (shiso:with-settings (:rate-limit/enabled nil)
      (assert-equal '(200 200 200) (statuses :rl-off "/" 3)))
    (assert-equal '(200 429) (statuses :rl-off "/" 2))))

(define-test a-429-through-the-error-middleware ()
  (with-clean-state
    (eval '(shiso:define-module rl-stack
            (:urls (:get "/" ok "index" :rate-limit (:limit 1 :per :minute)))))
    (let ((app (errors:wrap-http-errors
                (symbol-value (eval '(shiso:define-application rl-test-app ()
                                      (:modules ("" rl-stack))))))))
      (assert-eql 200 (status (funcall app (th:make-test-env "/"))))
      (let ((r (funcall app (th:make-test-env "/" :accept "application/json"))))
        (assert-eql 429 (status r))
        (assert-equal "60" (header r :retry-after))
        (assert-true (search "Too Many Requests" (body r)))))))

(define-test bad-limits-are-refused-when-defined ()
  (with-clean-state
    (assert-error 'error (eval '(shiso:define-module rl-bad
                                 (:rate-limit (:limit 0 :per 60))
                                 (:urls))))
    (assert-error 'error (eval '(shiso:define-module rl-bad2
                                 (:urls (:get "/" ok "index" :rate-limit (:limit 5 :every 60))))))))

;;; Failed sign-in attempts

(defmacro with-users (&body body)
  `(with-clean-state
     (th:with-memory-db (:tables (shiso/auth/user:user))
       (user:make-user "bob@example.com" "secretpass1")
       ,@body)))

(defun try (email password &optional (ip "198.51.100.1"))
  "AUTHENTICATE's user, or :LIMITED when it signals TOO-MANY-REQUESTS."
  (handler-case (shiso:authenticate email password :client-address ip)
    (shiso:too-many-requests () :limited)))

(define-test an-account-is-locked-after-five-failures ()
  (with-users
    ;; Case and spaces don't make another account.
    (dolist (email '("bob@example.com" "BOB@example.com" " bob@example.com"
                     "Bob@Example.com" "bob@example.com "))
      (assert-false (try email "wrong")))
    ;; Even the right password is refused, without checking it.
    (th:with-stubbed-functions
        ((user:check-password (lambda (u p) (declare (ignore u p))
                                (error "The password must not be checked"))))
      (assert-eq :limited (try "bob@example.com" "secretpass1")))
    (let ((c (handler-case (shiso:authenticate "bob@example.com" "x"
                                               :client-address "198.51.100.1")
               (shiso:too-many-requests (c) c))))
      (assert-eql 900 (shiso:retry-after c))
      (assert-equal "Too many failed sign-in attempts. Try again later."
                    (shiso:http-error-message c)))
    ;; Someone else's failures don't lock Bob out at another address.
    (assert-true (try "bob@example.com" "secretpass1" "203.0.113.9"))
    (advance 901)
    (assert-true (try "bob@example.com" "secretpass1"))))

(define-test an-account-is-locked-after-thirty-failures-from-anywhere ()
  (with-users
    (dolist (email '("bob@example.com" "nobody@example.com"))
      (dotimes (i 30)
        (assert-false (try email "x" (format nil "203.0.113.~D" i))))
      (assert-eq :limited (try email "secretpass1" "203.0.113.99")))
    ;; Without a client address, attempts share one count of five.
    (dotimes (i 5) (assert-false (try "carol@example.com" "x" nil)))
    (assert-eq :limited (try "carol@example.com" "x" nil))
    (assert-false (try "dave@example.com" "x" nil))))

(define-test only-failures-count ()
  (with-users
    (dotimes (i 40)
      (assert-true (try "bob@example.com" "secretpass1")))
    ;; Nor does an attempt that an error ends.
    (th:with-stubbed-functions
        ((user:check-password (lambda (u p) (declare (ignore u p)) (error "No database"))))
      (dotimes (i 10)
        (assert-error 'simple-error (try "bob@example.com" "secretpass1"))))
    (assert-true (try "bob@example.com" "secretpass1"))
    (assert-eql 0 (hash-table-count (rl::store-table shiso:*login-rate-limit-store*)))))

(define-test busy-routes-dont-unlock-an-account ()
  (with-users
    (shiso:with-settings (:rate-limit/max-entries 100)
      (dotimes (i 6) (try "bob@example.com" "wrong"))
      (dotimes (i 1000)
        (shiso:check-rate-limit (format nil "visitor:~D" i) :limit 5 :per :hour))
      (assert-eq :limited (try "bob@example.com" "secretpass1")))
    (shiso:clear-rate-limits)
    (assert-true (try "bob@example.com" "secretpass1"))))

(define-test signing-in-clears-the-account-count ()
  (with-users
    (dotimes (i 4) (try "bob@example.com" "wrong"))
    (assert-true (try "bob@example.com" "secretpass1"))
    (dotimes (i 5) (assert-false (try "bob@example.com" "wrong" "203.0.113.1")))
    (assert-eq :limited (try "bob@example.com" "wrong" "203.0.113.1"))))

(define-test a-client-address-is-locked-across-accounts ()
  (with-users
    (shiso:with-settings (:auth/login-ip-limit 3)
      (assert-false (try "a@example.com" "x"))
      (assert-false (try "b@example.com" "x"))
      ;; Signing in to an account doesn't clear the address's count.
      (assert-true (try "bob@example.com" "secretpass1"))
      (assert-false (try "c@example.com" "x"))
      (assert-eq :limited (try "d@example.com" "x"))
      (assert-eq :limited (try "bob@example.com" "secretpass1"))
      ;; Another address may still sign in.
      (assert-true (try "bob@example.com" "secretpass1" "203.0.113.50"))
      (shiso:reset-login-attempts :ip "198.51.100.1")
      (assert-true (try "bob@example.com" "secretpass1")))))

(define-test login-limits-can-be-reset-or-turned-off ()
  (with-users
    (dotimes (i 5) (try "bob@example.com" "wrong"))
    (assert-eq :limited (try "bob@example.com" "secretpass1"))
    ;; Another account's count stays.
    (dotimes (i 5) (try "bob@example.com.au" "wrong" "203.0.113.7"))
    (shiso:reset-login-attempts :email " BOB@example.com")
    (assert-true (try "bob@example.com" "secretpass1"))
    (assert-eq :limited (try "bob@example.com.au" "wrong" "203.0.113.7"))
    (shiso:with-settings (:auth/login-account-limit 0 :auth/login-account-total-limit 0
                          :auth/login-ip-limit 0)
      (dotimes (i 40) (try "bob@example.com" "wrong"))
      (assert-true (try "bob@example.com" "secretpass1")))
    (dotimes (i 10) (try "bob@example.com" "wrong" "203.0.113.8"))
    (assert-true (shiso:authenticate "bob@example.com" "secretpass1" :rate-limit nil))))

(define-test a-locked-address-waits-only-for-its-own-limit ()
  (with-users
    (shiso:with-settings (:auth/login-ip-limit 3)
      (dolist (email '("a@example.com" "b@example.com" "c@example.com"))
        (try email "x"))
      (advance 600)
      (let ((c (handler-case (shiso:authenticate "fresh@example.com" "x"
                                                 :client-address "198.51.100.1")
                 (shiso:too-many-requests (c) c))))
        (assert-eql 300 (shiso:retry-after c))))))

(define-test login-addresses-are-normalized ()
  (with-users
    (shiso:with-settings (:auth/login-ip-limit 2)
      (assert-false (try "a@example.com" "x" "::ffff:198.51.100.1"))
      (assert-false (try "b@example.com" "x" "198.51.100.1"))
      (assert-eq :limited (try "c@example.com" "x" "[::ffff:198.51.100.1]:443"))
      (shiso:reset-login-attempts :ip "::ffff:198.51.100.1")
      (assert-false (try "d@example.com" "x" "198.51.100.1"))
      ;; An IPv6 client counts as its /64.
      (assert-false (try "e@example.com" "x" "2001:db8:1:2::1"))
      (assert-false (try "f@example.com" "x" "2001:db8:1:2::2"))
      (assert-eq :limited (try "g@example.com" "x" "2001:db8:1:2::3"))
      (shiso:reset-login-attempts :ip "2001:db8:1:2::99")
      (assert-false (try "h@example.com" "x" "2001:db8:1:2::4")))))

(defun passwords-checked-at-once (count email-function)
  "How many of COUNT attempts at the same time, from one client address, get
as far as checking a password."
  (let ((stores (list shiso:*rate-limit-store* shiso:*login-rate-limit-store*))
        (fake (make-instance 'shiso/auth/user:user :email "bob@example.com"
                                                   :password-hash (shiso:hash-password "x")
                                                   :is-active t))
        (checks 0)
        (lock (bt:make-lock)))
    (th:with-stubbed-functions
        ((user:find-user-by-email (lambda (email) (declare (ignore email)) fake))
         (user:check-password (lambda (u p)
                                (declare (ignore u p))
                                (bt:with-lock-held (lock) (incf checks))
                                (sleep 0.05)
                                nil)))
      (mapc #'bt:join-thread
            (loop for i below count
                  collect (let ((email (funcall email-function i)))
                            (bt:make-thread
                             (lambda ()
                               (let ((shiso:*rate-limit-store* (first stores))
                                     (shiso:*login-rate-limit-store* (second stores)))
                                 (try email "wrong"))))))))
    checks))

(define-test parallel-attempts-are-capped ()
  (with-clean-state
    (assert-eql 5 (passwords-checked-at-once 12 (constantly "bob@example.com"))))
  ;; Different accounts share the client address's limit.
  (with-clean-state
    (assert-eql 20 (passwords-checked-at-once
                    40 (lambda (i) (format nil "user~D@example.com" i))))))

(define-test session-limits-count-clients-without-a-cookie-by-address ()
  (with-clean-state
    (th:with-memory-db (:session-table t)
      (eval '(shiso:define-module rl-by-session
              (:urls (:get "/" (lambda ()
                                 (setf (shiso:session-value :seen) t)
                                 (shiso:http-response "ok"))
                      "index" :rate-limit (:limit 2 :per :minute :by :session)))))
      (let ((app (store:wrap-session
                  (errors:wrap-http-errors
                   (lambda (env)
                     (lack/component:call (shiso:get-module :rl-by-session) env))))))
        (flet ((visit (&optional cookie)
                 (let ((env (th:make-test-env "/")))
                   (when cookie
                     (setf (gethash "cookie" (getf env :headers)) cookie))
                   (funcall app env))))
          (let ((first (visit)))
            (assert-eql 200 (status first))
            (assert-eql 200 (status (visit)))
            ;; A third new session, and the same client.
            (assert-eql 429 (status (visit)))
            ;; A visitor who keeps the session has a count of their own.
            (let* ((cookie (header first :set-cookie))
                   (cookie (subseq cookie 0 (position #\; cookie))))
              (assert-eql 200 (status (visit cookie)))
              (assert-eql 200 (status (visit cookie)))
              (assert-eql 429 (status (visit cookie))))))))))
