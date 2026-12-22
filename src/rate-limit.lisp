(defpackage #:shiso/rate-limit
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:errors #:shiso/errors)
                    (#:internal #:shiso/internal))
  (:export
   ;; The client's address
   #:*env-function*
   #:client-address
   #:from-trusted-proxy-p
   #:normalize-address
   #:address-bucket
   ;; The clock
   #:*clock*
   ;; Stores
   #:rate-limit-store
   #:memory-rate-limit-store
   #:*rate-limit-store*
   #:*login-rate-limit-store*
   #:store-hit
   #:store-hit-all
   #:store-release
   #:store-reset-prefix
   #:store-peek
   #:store-record
   #:store-reset
   #:store-clear
   ;; Named policies
   #:define-rate-limit
   #:find-rate-limit
   #:remove-rate-limit
   #:*rate-limits*
   #:resolve-rate-limit
   #:validate-rate-limit-spec
   ;; Checking
   #:rate-limit-enabled-p
   #:check-rate-limit
   #:enforce-rate-limit
   #:reset-rate-limit
   #:clear-rate-limits
   #:check-route-rate-limit))

(in-package #:shiso/rate-limit)

;;;; Rate limits: how many requests a client may make in a window of time.
;;;;
;;;; A route or module names a limit with :rate-limit, as it names a cache
;;;; policy with :cache. Each request that the limit covers records a hit in
;;;; a store. Over the limit, the request gets a 429 with Retry-After.
;;;;
;;;; The store keeps a sliding window log: the time of each hit in the
;;;; window, at most LIMIT of them for a key. So Retry-After is exact, and a
;;;; client can't send twice the limit across the edge of a fixed window.

;;; Settings

(settei:define-setting :rate-limit/enabled settei:boolean-setting
  "Whether Shiso enforces rate limits: those on routes and modules, and the
limit on failed sign-in attempts."
  :default t)

(settei:define-setting :rate-limit/max-entries settei:integer-setting
  "The most clients and keys the memory store keeps at once. Past it, the
store forgets the keys used least recently."
  :minimum 100
  :default 100000)

(settei:define-setting :server/client-ip-header settei:string-setting
  "The request header that carries the client's address, when the request
comes from a trusted proxy (see :server/trusted-proxies). X-Forwarded-For by
default. Cloudflare sends CF-Connecting-IP, and nginx is often set up to send
X-Real-IP."
  :default "x-forwarded-for")

;;; The client's address

(defvar *env-function* nil
  "A function of no arguments that returns the current request's Clack env,
or NIL. Set by shiso/requests, which knows SHISO:*REQUEST*.")

(defun current-env ()
  (and *env-function* (funcall *env-function*)))

(defun parse-ipv4 (string)
  "The address that STRING spells, written a.b.c.d, as an integer, or NIL."
  (let ((parts (uiop:split-string string :separator ".")))
    (when (= (length parts) 4)
      (let ((value 0))
        (dolist (part parts value)
          (unless (and (<= 1 (length part) 3) (every #'digit-char-p part))
            (return nil))
          (let ((octet (parse-integer part)))
            (when (> octet 255)
              (return nil))
            (setf value (+ (* value 256) octet))))))))

(defun parse-ipv6-groups (string &key (ipv4-last t))
  "The 16-bit groups that STRING, part of an IPv6 address, spells, or :ERROR.
With IPV4-LAST, the last part may be an IPv4 address, which counts as two
groups."
  (if (string= string "")
      '()
      (let* ((parts (uiop:split-string string :separator ":"))
             (groups '()))
        (loop for (part . more) on parts
              do (cond ((and ipv4-last (null more) (find #\. part))
                        (let ((v4 (parse-ipv4 part)))
                          (unless v4 (return-from parse-ipv6-groups :error))
                          (push (ldb (byte 16 16) v4) groups)
                          (push (ldb (byte 16 0) v4) groups)))
                       ((and (<= 1 (length part) 4)
                             (every (lambda (c) (digit-char-p c 16)) part))
                        (push (parse-integer part :radix 16) groups))
                       (t (return-from parse-ipv6-groups :error))))
        (nreverse groups))))

(defun parse-ipv6 (string)
  "The address that STRING spells in IPv6 notation, as an integer, or NIL."
  (let ((gap (search "::" string)))
    (if gap
        ;; An IPv4 part may only end the address, so not before the gap.
        (let ((head (parse-ipv6-groups (subseq string 0 gap) :ipv4-last nil))
              (tail (parse-ipv6-groups (subseq string (+ gap 2)))))
          (when (and (listp head) (listp tail)
                     (not (search "::" string :start2 (+ gap 1)))
                     (< (+ (length head) (length tail)) 8))
            (reduce (lambda (value group) (+ (ash value 16) group))
                    (append head
                            (make-list (- 8 (length head) (length tail)) :initial-element 0)
                            tail)
                    :initial-value 0)))
        (let ((groups (parse-ipv6-groups string)))
          (when (and (listp groups) (= (length groups) 8))
            (reduce (lambda (value group) (+ (ash value 16) group)) groups
                    :initial-value 0))))))

(defun port-p (string start)
  "True when STRING from START is \":\" and a port number."
  (and (< (1+ start) (length string))
       (char= (char string start) #\:)
       (every #'digit-char-p (subseq string (1+ start)))))

(defun strip-address-decoration (string)
  "STRING without the brackets, port or zone that may surround an address:
\"[2001:db8::1]:443\" is \"2001:db8::1\", and \"192.0.2.1:8080\" is
\"192.0.2.1\". NIL when something else surrounds it, as in \"[::1]x\"."
  (let* ((text (string-trim '(#\Space #\Tab) string))
         (text (cond ((and (plusp (length text)) (char= (char text 0) #\[))
                      (let ((close (position #\] text)))
                        (and close
                             (or (= (1+ close) (length text))
                                 (port-p text (1+ close)))
                             (subseq text 1 close))))
                     ;; One colon: an IPv4 address with a port.
                     ((= (count #\: text) 1)
                      (let ((colon (position #\: text)))
                        (and (port-p text colon) (subseq text 0 colon))))
                     (t text)))
         (zone (and text (position #\% text))))
    (if zone (subseq text 0 zone) text)))

(defun parse-address (string)
  "STRING as an address: its integer and its family, :IPV4 or :IPV6. An IPv6
address that maps an IPv4 one, as ::ffff:127.0.0.1, is that IPv4 address.
NIL when STRING isn't an address."
  (when (stringp string)
    (let ((text (strip-address-decoration string)))
      (cond ((null text) nil)
            ((find #\: text)
             (let ((value (parse-ipv6 text)))
               (cond ((null value) nil)
                     ((= (ldb (byte 96 32) value) #xffff)
                      (values (ldb (byte 32 0) value) :ipv4))
                     (t (values value :ipv6)))))
            (t
             (let ((value (parse-ipv4 text)))
               (and value (values value :ipv4))))))))

(defun format-ipv6 (value)
  "VALUE, an IPv6 address, written as RFC 5952 asks: lowercase, without
leading zeros, and the longest run of zero groups as ::."
  (let* ((groups (loop for shift from 112 downto 0 by 16
                       collect (ldb (byte 16 shift) value)))
         (best-start nil) (best-length 1))
    (loop with start = nil
          for i from 0 to 8
          for group = (and (< i 8) (nth i groups))
          do (cond ((eql group 0) (unless start (setf start i)))
                   (start
                    (when (> (- i start) best-length)
                      (setf best-start start best-length (- i start)))
                    (setf start nil))))
    (flet ((hex (list) (format nil "~(~{~x~^:~}~)" list)))
      (if best-start
          (format nil "~A::~A"
                  (hex (subseq groups 0 best-start))
                  (hex (subseq groups (+ best-start best-length))))
          (hex groups)))))

(defun format-address (value family)
  (ecase family
    (:ipv4 (format nil "~D.~D.~D.~D"
                   (ldb (byte 8 24) value) (ldb (byte 8 16) value)
                   (ldb (byte 8 8) value) (ldb (byte 8 0) value)))
    (:ipv6 (format-ipv6 value))))

(defun address-bucket (address)
  "The key that counts ADDRESS for a rate limit. An IPv4 address is
itself. An IPv6 address counts as its /64 network, since one client is
usually given a whole /64: \"2001:db8:1:2::7\" is \"2001:db8:1:2::/64\".
The loopback address ::1 is itself. Something that isn't an address is
returned as it is."
  (multiple-value-bind (value family) (parse-address address)
    (cond ((null value) address)
          ((and (eq family :ipv6) (/= value 1))
           (format nil "~A/64" (format-ipv6 (ash (ash value -64) 64))))
          (t (format-address value family)))))

(defun normalize-address (string)
  "STRING, an address, written one way, or NIL when it isn't one:
\"::ffff:127.0.0.1\" is \"127.0.0.1\", and \"[2001:DB8:0::1]:443\" is
\"2001:db8::1\"."
  (multiple-value-bind (value family) (parse-address string)
    (and value (format-address value family))))

(defun parse-network (string)
  "STRING, an address or a CIDR network such as 10.0.0.0/8, as a list
(FAMILY ADDRESS PREFIX-LENGTH), or NIL."
  (let* ((slash (and (stringp string) (position #\/ string)))
         (address (if slash (subseq string 0 slash) string))
         (digits (and slash (subseq string (1+ slash)))))
    (when (and slash (not (and (plusp (length digits)) (every #'digit-char-p digits))))
      (return-from parse-network nil))
    (multiple-value-bind (value family) (parse-address address)
      (when value
        (let* ((bits (if (eq family :ipv4) 32 128))
               ;; A mapped IPv6 network's prefix counts the 96 bits before
               ;; its IPv4 part.
               (offset (if (and (eq family :ipv4) (find #\: address)) 96 0))
               (prefix (if slash (parse-integer digits) (+ bits offset))))
          (when (and prefix (<= offset prefix (+ bits offset)))
            (list family value (- prefix offset))))))))

(defun address-in-network-p (value family network)
  (destructuring-bind (net-family net-value prefix) network
    (let ((bits (if (eq family :ipv4) 32 128)))
      (and (eq family net-family)
           (= (ash value (- prefix bits))
              (ash net-value (- prefix bits)))))))

(settei:define-setting :server/trusted-proxies settei:list-setting
  "The proxies whose forwarding header Shiso believes, such as nginx on the
same machine or a load balancer: addresses, or networks written as
10.0.0.0/8. A request from anywhere else is from the address that connected,
whatever its headers say. Empty by default, so that no client can claim
another's address."
  :validator (lambda (proxies configuration)
               (declare (ignore configuration))
               (let ((bad (find-if-not #'parse-network proxies)))
                 (when bad
                   (format nil "has ~S, which isn't an address or a network such as 10.0.0.0/8"
                           bad))))
  :default '())

(defvar *parsed-proxies* (cons nil nil)
  "(list . networks): the last trusted-proxies list read, parsed.")

(defun trusted-networks ()
  (let ((proxies (internal:setting-value :server/trusted-proxies '()))
        (cache *parsed-proxies*))
    (if (eq (car cache) proxies)
        (cdr cache)
        (let ((networks (remove nil (mapcar #'parse-network proxies))))
          (setf *parsed-proxies* (cons proxies networks))
          networks))))

(defun trusted-address-p (value family networks)
  (some (lambda (network) (address-in-network-p value family network)) networks))

(defun from-trusted-proxy-p (env)
  "True when the request ENV came from one of :server/trusted-proxies, whose
forwarding headers can be believed."
  (multiple-value-bind (value family) (parse-address (getf env :remote-addr))
    (and value
         (trusted-address-p value family (trusted-networks))
         t)))

(defun client-address (&optional (env (current-env)))
  "The address of the client that made the request ENV, normalized, or NIL.
It is the address that connected, unless that is a trusted proxy (see
:server/trusted-proxies). Then it is read from the header
:server/client-ip-header names, from right to left: the first address there
that isn't a trusted proxy. A client can write anything at the left of
X-Forwarded-For, but not past the proxies that add to its right."
  (multiple-value-bind (remote family) (parse-address (getf env :remote-addr))
    (when remote
      (let ((networks (trusted-networks)))
        (if (and networks (trusted-address-p remote family networks))
            (or (forwarded-address env networks)
                (format-address remote family))
            (progn
              (note-untrusted-proxy env remote family)
              (format-address remote family)))))))

(defvar *untrusted-proxy-noted* nil
  "True once Shiso has logged that a local proxy seems to be untrusted.")

(defun loopback-p (value family)
  (if (eq family :ipv4)
      (= (ldb (byte 8 24) value) 127)
      (= value 1)))

(defun client-ip-header-name ()
  (string-downcase (internal:setting-value :server/client-ip-header "x-forwarded-for")))

(defun note-untrusted-proxy (env remote family)
  "Log once when a request from this machine carries a forwarding header but
this machine isn't a trusted proxy. That is a proxy, such as nginx, that
:server/trusted-proxies leaves out: every visitor then counts as one client.
A client on the internet can't cause this, since it can't connect from
loopback, and a browser on this machine sends no forwarding header."
  (when (and (not *untrusted-proxy-noted*)
             (loopback-p remote family)
             (internal:env-header env (client-ip-header-name)))
    (setf *untrusted-proxy-noted* t)
    (let ((address (format-address remote family)))
      (internal:write-log
       (format nil "~&[~A] RATE-LIMIT A request came from ~A with a ~A header, but ~A isn't in :server/trusted-proxies.~%  Shiso counts every request through this proxy as ~A, so all visitors share one rate limit and one count of failed sign-ins. Set :server/trusted-proxies to the proxy's address, such as (\"~A\").~%"
               (internal:format-utc-timestamp) address (client-ip-header-name)
               address address address)))))

(defun forwarded-address (env networks)
  "The client's address from ENV's forwarding header, or NIL."
  (let ((header (internal:env-header env (client-ip-header-name))))
    (when (and (stringp header) (plusp (length header)))
      (let ((hops (reverse (uiop:split-string header :separator ","))))
        (dolist (hop hops nil)
          (multiple-value-bind (value family) (parse-address hop)
            (cond ((null value) (return nil))
                  ((not (trusted-address-p value family networks))
                   (return (format-address value family))))))))))

;;; The clock

(defun monotonic-seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defvar *clock* 'monotonic-seconds
  "A function of no arguments that returns the time in seconds, as a real.
It never goes backwards. Tests bind it to a clock they move by hand.")

(defun now ()
  (funcall *clock*))

;;; Stores

(defclass rate-limit-store () ()
  (:documentation "Where hits are recorded. Define a subclass, and methods on
STORE-HIT, STORE-PEEK, STORE-RECORD, STORE-RELEASE, STORE-RESET,
STORE-RESET-PREFIX and STORE-CLEAR, to keep
them elsewhere, such as in a database that several servers share."))

(defgeneric store-hit (store key limit window)
  (:documentation "Record a hit on KEY if fewer than LIMIT were recorded in
the last WINDOW seconds. Returns (values T remaining reset-seconds) when it
recorded one, where reset-seconds is the time until the oldest hit leaves the
window. Otherwise records nothing, and returns (values NIL 0 retry-after)."))

(defgeneric store-peek (store key limit window)
  (:documentation "Like STORE-HIT, but records nothing: (values allowed-p
remaining seconds), where seconds is the retry-after when not allowed."))

(defgeneric store-record (store key limit window)
  (:documentation "Record an event on KEY, such as a failed sign-in, even
over LIMIT. Returns what STORE-PEEK would return after it."))

(defgeneric store-release (store key)
  (:documentation "Take back the newest hit on KEY, for an action that was
counted before it was known whether it should be, such as a sign-in that
succeeds. Does nothing when KEY has no hits."))

(defgeneric store-reset-prefix (store prefix)
  (:documentation "Forget the hits of every key that starts with PREFIX."))

(defgeneric store-reset (store key)
  (:documentation "Forget KEY's hits."))

(defgeneric store-clear (store)
  (:documentation "Forget every key's hits."))

(defgeneric store-hit-all (store entries)
  (:documentation "Check every entry, a list (KEY LIMIT WINDOW). When each
allows a hit, record one on each, and return (values T remaining NIL), where
remaining is the least of them. Otherwise record nothing, and return
(values NIL 0 retry-after index): the longest retry-after, and the position
of its entry."))

(defmethod store-hit-all ((store rate-limit-store) entries)
  (let ((blocked nil) (longest 0) (remaining nil))
    (loop for (key limit window) in entries
          for index from 0
          do (multiple-value-bind (ok left seconds) (store-peek store key limit window)
               (if ok
                   (setf remaining (if remaining (min remaining left) left))
                   (when (or (null blocked) (> seconds longest))
                     (setf blocked index longest seconds)))))
    (if blocked
        (values nil 0 longest blocked)
        (let ((least nil))
          (loop for (key limit window) in entries
                do (let ((left (nth-value 1 (store-hit store key limit window))))
                     (setf least (if least (min least left) left))))
          (values t (or least remaining 0) nil)))))

;;; The memory store

(defstruct (entry (:constructor make-entry (window)))
  ;; Times of the hits in the window, newest first, at most the limit.
  (times '())
  window)

(defclass memory-rate-limit-store (rate-limit-store)
  ((table :initform (make-hash-table :test 'equal) :reader store-table)
   (lock :initform (bt:make-recursive-lock "Shiso rate limits") :reader store-lock)
   (operations :initform 0 :accessor store-operations)
   (max-entries :initarg :max-entries :initform nil :accessor store-max-entries
                :documentation "The most keys kept, or NIL for
:rate-limit/max-entries."))
  (:documentation "A store in this Lisp image's memory, shared by its threads.
Its hits are lost when the program stops, and each server has its own."))

(defparameter +sweep-interval+ 1024
  "Operations between two sweeps for keys whose hits have all expired.")

(defun max-entries (store)
  (or (store-max-entries store)
      (internal:setting-value :rate-limit/max-entries 100000)))

(defun live-times (entry window now limit)
  "ENTRY's times still in WINDOW at NOW, newest first, at most LIMIT."
  (let ((cutoff (- now window)))
    (setf (entry-window entry) window
          (entry-times entry)
          (loop for time in (entry-times entry)
                for count from 0
                while (and (< count limit) (> time cutoff))
                collect time))))

(defun seconds-until (time window now)
  "Whole seconds, at least 1, until TIME leaves a WINDOW that ends at NOW."
  (max 1 (ceiling (- (+ time window) now))))

(defun sweep (store now)
  "Forget keys without a live hit. At the store's cap, forget the keys used
least recently, down to nine tenths of it."
  (let ((table (store-table store)))
    (maphash (lambda (key entry)
               (let ((times (entry-times entry)))
                 (when (or (null times)
                           (<= (first times) (- now (entry-window entry))))
                   (remhash key table))))
             table)
    (let ((cap (max-entries store)))
      (when (>= (hash-table-count table) cap)
        (let ((entries '()))
          (maphash (lambda (key entry)
                     (push (cons (or (first (entry-times entry)) 0) key) entries))
                   table)
          (setf entries (sort entries #'< :key #'car))
          (loop repeat (- (hash-table-count table) (floor (* cap 9) 10))
                for (nil . key) in entries
                do (remhash key table)))))))

(defun find-entry (store key window now &key create)
  "KEY's entry in STORE, made when CREATE is true. Counts an operation, and
sweeps every +SWEEP-INTERVAL+ of them, or when a new key would pass the cap."
  (let ((table (store-table store)))
    (when (or (zerop (mod (incf (store-operations store)) +sweep-interval+))
              (and create
                   (not (nth-value 1 (gethash key table)))
                   (>= (hash-table-count table) (max-entries store))))
      (sweep store now))
    (or (gethash key table)
        (and create (setf (gethash key table) (make-entry window))))))

(defmacro with-store-lock ((store) &body body)
  `(bt:with-recursive-lock-held ((store-lock ,store))
     ,@body))

(defun state (times limit window now)
  "(values allowed-p remaining seconds) for TIMES, the live hits."
  (let ((count (length times)))
    (if (< count limit)
        (values t (- limit count)
                (if times (seconds-until (car (last times)) window now) window))
        ;; LIVE-TIMES keeps at most LIMIT: the last is the next to leave.
        (values nil 0 (seconds-until (car (last times)) window now)))))

(defmethod store-peek ((store memory-rate-limit-store) key limit window)
  (with-store-lock (store)
    (let* ((now (now))
           (entry (find-entry store key window now)))
      (state (and entry (live-times entry window now limit)) limit window now))))

(defmethod store-hit ((store memory-rate-limit-store) key limit window)
  (with-store-lock (store)
    (let* ((now (now))
           (entry (find-entry store key window now :create t))
           (times (live-times entry window now limit)))
      (if (< (length times) limit)
          (let ((times (push now (entry-times entry))))
            (values t (- limit (length times))
                    (seconds-until (car (last times)) window now)))
          (state times limit window now)))))

(defmethod store-record ((store memory-rate-limit-store) key limit window)
  (with-store-lock (store)
    (let* ((now (now))
           (entry (find-entry store key window now :create t)))
      (push now (entry-times entry))
      (state (live-times entry window now limit) limit window now))))

(defmethod store-hit-all :around ((store memory-rate-limit-store) entries)
  (declare (ignore entries))
  ;; Checking and recording happen as one step.
  (with-store-lock (store)
    (call-next-method)))

(defmethod store-release ((store memory-rate-limit-store) key)
  (with-store-lock (store)
    (let ((entry (gethash key (store-table store))))
      (when entry
        (pop (entry-times entry))
        (unless (entry-times entry)
          (remhash key (store-table store)))))))

(defmethod store-reset-prefix ((store memory-rate-limit-store) prefix)
  (with-store-lock (store)
    (let ((table (store-table store)))
      (maphash (lambda (key entry)
                 (declare (ignore entry))
                 (when (eql (mismatch prefix key) (length prefix))
                   (remhash key table)))
               table))))

(defmethod store-reset ((store memory-rate-limit-store) key)
  (with-store-lock (store)
    (remhash key (store-table store))))

(defmethod store-clear ((store memory-rate-limit-store))
  (with-store-lock (store)
    (clrhash (store-table store))
    (setf (store-operations store) 0)))

(defvar *rate-limit-store* (make-instance 'memory-rate-limit-store)
  "The store that rate limits record hits in. Set it to an instance of your
own RATE-LIMIT-STORE subclass to keep them elsewhere.")

(defvar *login-rate-limit-store* (make-instance 'memory-rate-limit-store)
  "The store that failed sign-in attempts are counted in. It is apart from
*RATE-LIMIT-STORE*, which forgets its oldest keys when it is full: a flood of
requests to other routes can't make it forget that an account is locked.")

;;; Rules and named policies

(defparameter *rule-keys* '(:limit :per :by :methods :scope :message)
  "The keys of a rate-limit rule.")

(defparameter *periods* '((:second . 1) (:minute . 60) (:hour . 3600) (:day . 86400)))

(defparameter *unsafe-methods* '(:post :put :patch :delete))

(defun period-seconds (per)
  "PER, a number of seconds or one of :SECOND, :MINUTE, :HOUR and :DAY, in
seconds."
  (cond ((typep per '(integer 1)) per)
        ((cdr (assoc per *periods*)))
        (t (error "The rate limit's :PER is ~S, not a number of seconds or ~
one of :SECOND, :MINUTE, :HOUR and :DAY." per))))

(defun check-methods (methods)
  (unless (or (member methods '(nil :all :unsafe))
              (keywordp methods)
              (and (listp methods) (every #'keywordp methods)))
    (error "The rate limit's :METHODS is ~S, not :ALL, :UNSAFE, a method such ~
as :POST, or a list of them." methods))
  methods)

(defun check-by (by)
  (unless (or (member by '(:ip :user :session))
              (functionp by)
              (and (symbolp by) (not (keywordp by)) by))
    (error "The rate limit's :BY is ~S, not :IP, :USER, :SESSION or a function ~
of the request's env." by))
  by)

(defun check-rule-keys (plist)
  "Signal an error unless PLIST is a plist of rule keys whose values are
right. Keys PLIST leaves out aren't checked: it may be overrides."
  (unless (and (listp plist) (evenp (length plist)))
    (error "~S is not a rate-limit rule: a plist such as (:limit 5 :per :minute)." plist))
  (loop for (key value) on plist by #'cddr
        do (case key
             (:limit (unless (typep value '(integer 1))
                       (error "The rate limit's :LIMIT is ~S, not a positive integer." value)))
             (:per (period-seconds value))
             (:by (check-by value))
             (:methods (check-methods value))
             ((:scope :message)
              (unless (or (null value) (stringp value))
                (error "The rate limit's ~S is ~S, not a string." key value)))
             (t (error "~S is not a rate-limit key. The keys are ~{~S~^, ~}." key *rule-keys*))))
  plist)

(defun normalize-rule (plist)
  "PLIST, a rate-limit rule, checked, with :PER in seconds and :BY filled in."
  (check-rule-keys plist)
  (let ((limit (getf plist :limit))
        (per (getf plist :per))
        (scope (getf plist :scope))
        (message (getf plist :message)))
    (unless limit
      (error "The rate limit ~S needs :LIMIT, a positive integer." plist))
    (unless per
      (error "The rate limit ~S needs :PER, a window of time." plist))
    (list :limit limit
          :per (period-seconds per)
          :by (getf plist :by :ip)
          :methods (getf plist :methods)
          :scope scope
          :message message)))

(internal:define-registry
  :var *rate-limits*
  :test eq
  :documentation "Named rate-limit policies, as DEFINE-RATE-LIMIT made them,
keyed by keyword. Each is a list of normalized rules."
  :find-fn (find-rate-limit "The rules of the policy named NAME, or NIL.")
  :remove-fn (remove-rate-limit "Forget the policy named NAME."))

(defun rule-plist-p (spec)
  (and (consp spec) (member (first spec) *rule-keys*)))

(defun override-spec-p (spec)
  "True when SPEC is (:NAME . PLIST): a policy name, then rule keys and
their values, as (:form :limit 2)."
  (and (consp spec)
       (keywordp (first spec))
       (not (member (first spec) *rule-keys*))
       (evenp (length (rest spec)))
       (loop for (key) on (rest spec) by #'cddr
             always (member key *rule-keys*))))

(defun rule-list-p (spec)
  "True when SPEC is a list of rules and policy names, as ((...) :name) or
(:burst :daily)."
  (and (consp spec)
       (every (lambda (each) (or (consp each) (keywordp each))) spec)))

(defun define-rate-limit-function (name spec)
  (check-type name keyword)
  (when (member name *rule-keys*)
    (error "~S is a rate-limit key, so it can't name a policy." name))
  (let ((rules (cond ((rule-plist-p spec) (list (normalize-rule spec)))
                     ((and (consp spec) (every #'rule-plist-p spec))
                      (mapcar #'normalize-rule spec))
                     (t (error "~S is not a rate-limit rule, or a list of rules. A policy ~
is made of rules only: to combine policies, name them together on the route, ~
as (:rate-limit (:burst :daily))." spec)))))
    (setf (gethash name *rate-limits*) rules)
    name))

(defmacro define-rate-limit (name spec)
  "Name a rate limit, for routes and modules to use as (:rate-limit NAME).
SPEC, not evaluated, is a rule or a list of rules:

  (shiso:define-rate-limit :contact-form
    (:limit 5 :per :hour :methods :post))

A rule's keys are :LIMIT, the most requests, and :PER, the window: seconds,
or :SECOND, :MINUTE, :HOUR or :DAY. :BY counts per :IP (the default), per
:USER, per :SESSION, or per the value of a function of the env; a function
that returns NIL exempts the request. :METHODS limits only some methods:
:POST, a list such as (:post :put), or :UNSAFE. :SCOPE, a string, lets routes
share one count. :MESSAGE is the text of the 429 page."
  `(define-rate-limit-function ,name ',spec))

(defun merge-overrides (rule overrides)
  (let ((merged (copy-list rule)))
    (loop for (key value) on overrides by #'cddr
          do (setf (getf merged key) value))
    (normalize-rule merged)))

(defun walk-rate-limit (spec resolve)
  "Check SPEC, a rate limit in any of its forms. With RESOLVE, return its
normalized rules, looking up its names. Without, return NIL, and accept
:INHERIT and names not yet defined."
  (cond
    ((member spec '(nil :none)) '())
    ((and (eq spec :inherit) (not resolve)) '())
    ((keywordp spec)
     (when (member spec *rule-keys*)
       (error "~S is a rate-limit key, not the name of a policy." spec))
     (and resolve
          (or (find-rate-limit spec)
              (error "There is no rate limit named ~S. Define it with DEFINE-RATE-LIMIT." spec))))
    ((rule-plist-p spec) (list (normalize-rule spec)))
    ((override-spec-p spec)
     (check-rule-keys (rest spec))
     (mapcar (lambda (rule) (merge-overrides rule (rest spec)))
             (walk-rate-limit (first spec) resolve)))
    ((rule-list-p spec)
     (mapcan (lambda (each) (copy-list (walk-rate-limit each resolve))) spec))
    ((and (consp spec) (keywordp (first spec)))
     ;; A name with keys that aren't all rule keys, as (:form :limt 2).
     (check-rule-keys (rest spec))
     (error "~S is not a rate limit." spec))
    (t (error "~S is not a rate limit." spec))))

(defun resolve-rate-limit (spec)
  "SPEC as a list of normalized rules, or NIL for none. SPEC is one of:
  NIL, :NONE            no limit
  :NAME                 a policy DEFINE-RATE-LIMIT defined
  (:NAME . PLIST)       that policy, with the plist's keys replacing its own
  (:limit 5 :per 60)    a rule
  ((...) :NAME ...)     several rules and names, each of the forms above"
  (walk-rate-limit spec t))

(defun validate-rate-limit-spec (spec)
  "Signal an error now if SPEC can never be a rate limit. A name isn't looked
up, since its policy may be defined later. Returns SPEC."
  (walk-rate-limit spec nil)
  spec)

;;; Checking

(defun rate-limit-enabled-p ()
  "True unless :rate-limit/enabled is NIL."
  (internal:setting-value :rate-limit/enabled t))

(defun method-covered-p (rule method)
  (let ((methods (getf rule :methods))
        (method (if (eq method :head) :get method)))
    (cond ((member methods '(nil :all)) t)
          ((eq methods :unsafe) (member method *unsafe-methods*))
          ((keywordp methods) (eq methods method))
          (t (member method methods)))))

(defun session-id (env)
  "The ID of the session that ENV's browser came with, or NIL. A session made
for this request doesn't count: a client that sends no cookie gets a new one
each time, and would never reach a limit."
  (let ((options (getf env :lack.session.options)))
    (and (listp options)
         (not (getf options :new-session))
         (getf options :id))))

(defun user-id (env)
  (let ((session (getf env :lack.session)))
    (and (hash-table-p session) (gethash :user-id session))))

(defun rule-identity (rule env)
  "Who RULE counts the request ENV against, as a string, or NIL to exempt it."
  (flet ((ip () (let ((address (client-address env)))
                  (format nil "ip:~A" (if address (address-bucket address) "unknown")))))
    (let ((by (getf rule :by)))
      (case by
        (:ip (ip))
        (:user (let ((id (user-id env)))
                 (if id (format nil "user:~A" id) (ip))))
        (:session (let ((id (session-id env)))
                    (if id (format nil "session:~A" id) (ip))))
        (t (let ((value (funcall by env)))
             (and value (format nil "key:~A" value))))))))

(defun rule-key (rule scope identity)
  (format nil "route:~A:~D/~D:~A"
          (or (getf rule :scope) scope)
          (getf rule :limit) (getf rule :per) identity))

(defun check-route-rate-limit (spec scope &optional (env (current-env)))
  "Count the request ENV against the rate limit SPEC, which a route or module
gave. SCOPE, the route's \"module:name\", names its count unless a rule has
a :SCOPE. Returns NIL when the request may go on. Over the limit, signals
SHISO:TOO-MANY-REQUESTS for WRAP-HTTP-ERRORS, or returns the 429 response
when that middleware isn't there. Nothing is counted for a request that is
refused."
  (when (and spec (not (eq spec :none)) (rate-limit-enabled-p))
    (let* ((method (getf env :request-method))
           (rules (remove-if-not (lambda (rule) (method-covered-p rule method))
                                 (resolve-rate-limit spec)))
           (checked (loop for rule in rules
                          for identity = (rule-identity rule env)
                          when identity
                            collect (cons rule (list (rule-key rule scope identity)
                                                     (getf rule :limit)
                                                     (getf rule :per))))))
      (when checked
        (multiple-value-bind (allowed remaining retry-after index)
            (store-hit-all *rate-limit-store* (mapcar #'cdr checked))
          (declare (ignore remaining))
          (unless allowed
            (errors:signal-or-render
             (make-condition 'errors:too-many-requests
                             :retry-after retry-after
                             :message (getf (car (nth index checked)) :message))
             env)))))))

(defun check-rate-limit (key &key limit per (consume t) (store *rate-limit-store*))
  "Count a hit on KEY, a string, against LIMIT hits PER window: seconds, or
:SECOND, :MINUTE, :HOUR or :DAY. Returns (values allowed-p remaining
seconds), where seconds is the retry-after when not allowed. With CONSUME
NIL, only looks. Always allowed while :rate-limit/enabled is NIL.

  (shiso:check-rate-limit (format nil \"export:~A\" user-id) :limit 3 :per :hour)"
  (check-type key string)
  (check-type limit (integer 1))
  (let ((window (period-seconds per)))
    (cond ((not (rate-limit-enabled-p)) (values t limit 0))
          (consume (store-hit store key limit window))
          (t (store-peek store key limit window)))))

(defun enforce-rate-limit (key &key limit per message (store *rate-limit-store*))
  "Like CHECK-RATE-LIMIT, but over the limit, signal SHISO:TOO-MANY-REQUESTS
with Retry-After and MESSAGE. Returns the hits remaining.

  (shiso:enforce-rate-limit (format nil \"invite:~A\" user-id) :limit 20 :per :day)"
  (multiple-value-bind (allowed remaining retry-after)
      (check-rate-limit key :limit limit :per per :store store)
    (unless allowed
      (error 'errors:too-many-requests :retry-after retry-after :message message))
    remaining))

(defun reset-rate-limit (key &key (store *rate-limit-store*))
  "Forget the hits on KEY."
  (store-reset store key)
  (values))

(defun clear-rate-limits (&optional store)
  "Forget every hit in STORE. By default, forget those of the routes and of
failed sign-in attempts."
  (if store
      (store-clear store)
      (progn
        (store-clear *rate-limit-store*)
        (store-clear *login-rate-limit-store*)))
  (values))
