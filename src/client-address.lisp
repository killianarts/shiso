(defpackage #:shiso/client-address
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  (:export
   #:*env-function*
   #:current-env
   #:client-address
   #:from-trusted-proxy-p
   #:local-request-p
   #:normalize-address
   #:address-bucket))

(in-package #:shiso/client-address)

;;;; Where a request came from: the client's address, which a proxy may have
;;;; to tell, and whether the client is this machine. Loaded early, since live
;;;; reload and the error pages ask.

(settei:define-setting :server/client-ip-header settei:string-setting
  "The request header that carries the client's address, when the request
comes from a trusted proxy (see :server/trusted-proxies). X-Forwarded-For by
default. Cloudflare sends CF-Connecting-IP, and nginx is often set up to send
X-Real-IP."
  :default "x-forwarded-for")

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

(defun local-request-p (env)
  "True only for a request made directly from this machine. Debug pages, full
timings and live reload are for those alone. A request that came through a
proxy on this machine has a loopback address too, so one that carries a
forwarding header, or comes from a trusted proxy, isn't local. A client can only
make a request less local by adding headers, so debug output can't be forced."
  (multiple-value-bind (remote family) (parse-address (getf env :remote-addr))
    (and remote
         (loopback-p remote family)
         (notany (lambda (name) (internal:env-header env name))
                 (list "x-forwarded-for" "forwarded" "x-real-ip" (client-ip-header-name)))
         (not (from-trusted-proxy-p env)))))
