(defpackage #:shiso/cache
  (:use #:cl)
  (:local-nicknames (#:internal #:shiso/internal)
                    (#:errors #:shiso/errors))
  (:export
   #:define-cache-policy
   #:find-cache-policy
   #:remove-cache-policy
   #:*cache-policies*
   #:resolve-cache-policy
   #:cache-headers
   #:mark-response
   #:marker-for
   #:wrap-cache-headers))

(in-package #:shiso/cache)

;;;; Cache policies: a route or module says how long a response may be
;;;; cached, and WRAP-CACHE-HEADERS turns that into Cache-Control,
;;;; CDN-Cache-Control and Cache-Tag headers.
;;;;
;;;; A route's endpoint can't set the headers itself: the session middleware
;;;; runs after it and may add a cookie, which makes a public page unsafe to
;;;; cache. So the endpoint only marks its response with an internal header,
;;;; X-SHISO-CACHE. WRAP-CACHE-HEADERS, outside the session middleware, reads
;;;; the marker, removes it, and writes the real headers once it can see the
;;;; whole response.

;;; Policies

(defparameter *policy-keys*
  '(:public :private :max-age :s-maxage :cdn-max-age :stale-while-revalidate :tags)
  "The keys of a policy written as a plist.")

(defparameter *presets* '(:no-store :private :none)
  "Policies that need no definition. A bare keyword is a preset or a named
policy; in a list, the first element decides (see RESOLVE-CACHE-POLICY).")

(defvar *cache-policies* (make-hash-table :test 'eq)
  "Named policies, as DEFINE-CACHE-POLICY made them, keyed by keyword. Each is
a preset keyword or a normalized plist.")

(defun normalize-plist (spec)
  "SPEC, a policy plist, with each key checked. :PUBLIC and :PRIVATE may stand
alone, as (:public :max-age 60), and mean true."
  (let ((out '()))
    (loop while spec
          do (let ((key (pop spec)))
               (unless (member key *policy-keys*)
                 (error "~S is not a cache policy key. The keys are ~{~S~^, ~}." key *policy-keys*))
               (cond ((member key '(:public :private))
                      (push key out)
                      (push (if (and spec (typep (first spec) 'boolean)) (pop spec) t) out))
                     ((null spec)
                      (error "The cache policy key ~S has no value." key))
                     (t
                      (push key out)
                      (push (pop spec) out)))))
    (nreverse out)))

(defun find-cache-policy (name)
  "The policy defined as NAME, a keyword, or NIL."
  (values (gethash name *cache-policies*)))

(defun remove-cache-policy (name)
  "Forget the policy NAME."
  (remhash name *cache-policies*))

(defun define-cache-policy-function (name spec)
  (check-type name keyword)
  (setf (gethash name *cache-policies*)
        (if (and (keywordp spec) (member spec *presets*))
            spec
            (normalize-plist spec)))
  name)

(defmacro define-cache-policy (name spec)
  "Name a cache policy, for routes and modules to use as (:cache NAME).
SPEC is a preset (:no-store, :private or :none) or a plist, not evaluated:

  (shiso:define-cache-policy :page
    (:public :max-age 60 :cdn-max-age 2592000))

The keys are :PUBLIC and :PRIVATE, :MAX-AGE and :S-MAXAGE (seconds),
:CDN-MAX-AGE (seconds, sent as CDN-Cache-Control, which Cloudflare reads),
:STALE-WHILE-REVALIDATE (seconds) and :TAGS (a list of strings, sent as
Cache-Tag). No policy is in force until a module or route names one."
  `(define-cache-policy-function ,name ',spec))

(defun resolve-cache-policy (spec)
  "SPEC as a preset keyword or a normalized plist. SPEC is one of:
  NIL, :NONE        no headers
  :NO-STORE, :PRIVATE
  :NAME             a policy DEFINE-CACHE-POLICY defined
  (:NAME . PLIST)   that policy, with the plist's keys replacing its own
  (:public ...)     a plist of policy keys, used as it is"
  (cond
    ((null spec) :none)
    ((member spec *presets*) spec)
    ((keywordp spec)
     (or (find-cache-policy spec)
         (error "There is no cache policy named ~S. Define it with DEFINE-CACHE-POLICY." spec)))
    ((and (consp spec) (member (first spec) *policy-keys*))
     (normalize-plist spec))
    ((and (consp spec) (keywordp (first spec)))
     (let ((base (resolve-cache-policy (first spec)))
           (overrides (normalize-plist (rest spec))))
       (unless (listp base)
         (error "The cache policy ~S is the preset ~S, which takes no keys." (first spec) base))
       (let ((merged (copy-list base)))
         (loop for (key value) on overrides by #'cddr
               do (setf (getf merged key) value))
         merged)))
    (t (error "~S is not a cache policy." spec))))

;;; Headers

(defun seconds (key value)
  (unless (typep value '(integer 0))
    (error "The cache policy's ~S is ~S, not a number of seconds." key value))
  value)

(defun tag-char-ok-p (char)
  (and (graphic-char-p char) (char/= char #\,) (char/= char #\Space)))

(defun tag-list (tags)
  (dolist (tag tags)
    (unless (and (stringp tag) (plusp (length tag)) (every #'tag-char-ok-p tag))
      (error "The cache tag ~S is not a non-empty string without a comma or white space." tag)))
  tags)

(defun cache-headers (policy)
  "The response headers, a plist, that POLICY asks for: any spec that
RESOLVE-CACHE-POLICY takes. NIL for no headers.
  (cache-headers '(:public :max-age 60 :tags (\"a\" \"b\")))
  → (:CACHE-CONTROL \"public, max-age=60\" :CACHE-TAG \"a,b\")"
  (let ((policy (resolve-cache-policy policy)))
    (case policy
      (:none '())
      (:no-store (list :cache-control "no-store"))
      (:private (list :cache-control "private, max-age=0"))
      (t
       (let ((directives '())
             (headers '()))
         (when (getf policy :public) (push "public" directives))
         (when (and (getf policy :private) (not (getf policy :public)))
           (push "private" directives))
         (dolist (entry '((:max-age . "max-age")
                          (:s-maxage . "s-maxage")
                          (:stale-while-revalidate . "stale-while-revalidate")))
           (let ((value (getf policy (car entry))))
             (when value
               (push (format nil "~a=~d" (cdr entry) (seconds (car entry) value))
                     directives))))
         (when directives
           (setf headers (list :cache-control (format nil "~{~a~^, ~}" (nreverse directives)))))
         ;; Cloudflare treats CDN-Cache-Control as the whole policy for its own
         ;; cache, so the stale-while-revalidate window has to be repeated here.
         (let ((cdn (getf policy :cdn-max-age))
               (swr (getf policy :stale-while-revalidate)))
           (when cdn
             (setf headers
                   (append headers
                           (list :cdn-cache-control
                                 (format nil "max-age=~d~@[, stale-while-revalidate=~d~]"
                                         (seconds :cdn-max-age cdn)
                                         (and swr (seconds :stale-while-revalidate swr))))))))
         (let ((tags (getf policy :tags)))
           (when tags
             (setf headers (append headers
                                   (list :cache-tag (format nil "~{~a~^,~}" (tag-list tags)))))))
         headers)))))

(defun restrictive-p (policy)
  "True when POLICY, resolved, only keeps responses out of shared caches:
no-store, private, or a plist that is private and sets no shared lifetime."
  (or (member policy '(:no-store :private))
      (and (listp policy)
           (getf policy :private)
           (not (getf policy :public))
           (not (getf policy :s-maxage))
           (not (getf policy :cdn-max-age)))))

(defun shared-cacheable-p (policy)
  "True when POLICY, resolved, lets a shared cache keep a response: a plist with
a lifetime or :PUBLIC, and not private. Tags alone don't count."
  (and (listp policy)
       (not (restrictive-p policy))
       (or (getf policy :public) (getf policy :max-age) (getf policy :s-maxage)
           (getf policy :cdn-max-age) (getf policy :stale-while-revalidate))
       t))

;;; Headers in a response

(defconstant +marker+ :x-shiso-cache)

(defun header-key-p (key name)
  (and (or (symbolp key) (stringp key))
       (string-equal (string key) name)))

(defun plist-headers-p (headers)
  (and (listp headers)
       (ignore-errors (evenp (list-length headers)))))

(defun find-header (headers name)
  (loop for (key value) on headers by #'cddr
        when (header-key-p key name)
          do (return (values value t))))

(defun remove-header (headers name)
  (loop for (key value) on headers by #'cddr
        unless (header-key-p key name)
          append (list key value)))

(defun response-p (response)
  "True when RESPONSE is a (status headers body) list whose headers are a plist."
  (and (consp response)
       (integerp (first response))
       (consp (cdr response))
       (plist-headers-p (second response))))

(defun mark-response (response label policy)
  "RESPONSE, marked to get POLICY's headers, unless it is marked already: a
controller's own :cache wins, but it learns LABEL, \"module:route\", which names
the route in warnings. POLICY is resolved. Responses that aren't
(status headers body) lists are returned as they are."
  (if (not (response-p response))
      response
      (multiple-value-bind (marker markedp) (find-header (second response) +marker+)
        (cond
          ((not markedp)
           (if (eq policy :none)
               response
               (list* (first response)
                      (list* +marker+ (cons label policy) (second response))
                      (cddr response))))
          ((and label (null (car marker)))
           (list* (first response)
                  (list* +marker+ (cons label (cdr marker))
                         (remove-header (second response) +marker+))
                  (cddr response)))
          (t response)))))

(defun marker-for (cache)
  "The marker header's plist for an :CACHE argument of HTTP-RESPONSE."
  (list +marker+ (cons nil (resolve-cache-policy cache))))

(defun warn-cookie (label)
  (when (errors:debug-mode)
    (internal:write-log
     (format nil "~&[~a] CACHE ~a lets a shared cache keep its response, but the response sets a cookie, so it is sent private, no-store.~%  A shared cache would keep one visitor's cookie for everyone. Mount the module with :sessions nil, or stop the page using the session.~%"
             (internal:format-utc-timestamp) (or label "A route")))))

(defun apply-marker (env response)
  "RESPONSE with the marker's headers written in place of the marker."
  (multiple-value-bind (marker markedp) (find-header (second response) +marker+)
    (if (not markedp)
        response
        (destructuring-bind (label . policy) marker
          (let* ((headers (remove-header (second response) +marker+))
                 (plain (list* (first response) headers (cddr response))))
            (cond
              ((nth-value 1 (find-header headers "cache-control")) plain)
              ;; A policy that only keeps a response out of caches is always
              ;; safe to send. Only a policy that lets a cache keep one is
              ;; limited to a successful GET or HEAD.
              ((and (not (restrictive-p policy))
                    (not (and (member (getf env :request-method) '(:get :head))
                              (eql (first response) 200))))
               plain)
              (t
               (let ((new (cache-headers policy)))
                 (cond
                   ((null new) plain)
                   ((and (nth-value 1 (find-header headers "set-cookie"))
                         (shared-cacheable-p policy))
                    (warn-cookie label)
                    (list* (first response)
                           (append headers (list :cache-control "private, no-store"))
                           (cddr response)))
                   (t
                    (list* (first response) (append headers new) (cddr response))))))))))))

(defun wrap-cache-headers (app)
  "Middleware: write the cache headers that a route or response asked for. It
sits outside the session middleware, so it sees the cookie that a session
adds, and it always removes its marker header.

A policy that lets a cache keep the response, such as :PUBLIC, applies only to
a 200 response to GET or HEAD. A policy that keeps it out, :NO-STORE or
:PRIVATE, applies to any response. A response with a Cache-Control of its own
keeps it. A cacheable response that sets a cookie is sent private, no-store
instead, because a shared cache would give the cookie to every visitor."
  (lambda (env)
    (let ((response (funcall app env)))
      (if (response-p response)
          (apply-marker env response)
          response))))
