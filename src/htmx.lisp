(defpackage #:shiso/htmx
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:sse #:shiso/sse)
                    (#:routing #:shiso/routing)
                    (#:internal #:shiso/internal)
                    (#:req #:lack/request))
  (:export
   ;; The request
   #:htmx-request-p
   #:htmx-boosted-p
   #:htmx-history-restore-p
   #:htmx-current-url
   #:htmx-target
   #:htmx-trigger
   #:htmx-trigger-name
   #:htmx-prompt
   ;; Responses
   #:htmx-response
   #:htmx-redirect
   #:htmx-refresh
   #:htmx-stop-polling
   #:+stop-polling+
   ;; htmx-ext-sse
   #:format-sse-event
   #:send-event
   #:close-sse
   #:publish-event))

(in-package #:shiso/htmx)

;;;; HTMX: read the HX-* headers of a request, answer with HX-* headers, and
;;;; stream events to the htmx-ext-sse extension.

;;; The request

(defun header (name request)
  (and request (gethash name (req:request-headers request))))

(defun true-header-p (name request)
  (equal (header name request) "true"))

(defun htmx-request-p (&optional (request shiso/requests:*request*))
  "True when HTMX sent REQUEST: it has HX-Request: true."
  (true-header-p "hx-request" request))

(defun htmx-boosted-p (&optional (request shiso/requests:*request*))
  "True when REQUEST came from a link or form that hx-boost upgraded."
  (true-header-p "hx-boosted" request))

(defun htmx-history-restore-p (&optional (request shiso/requests:*request*))
  "True when HTMX asks for the whole page, to restore history it didn't
keep."
  (true-header-p "hx-history-restore-request" request))

(defun htmx-current-url (&optional (request shiso/requests:*request*))
  "The URL of the page that sent REQUEST, or NIL."
  (header "hx-current-url" request))

(defun htmx-target (&optional (request shiso/requests:*request*))
  "The ID of the element the response will update, or NIL."
  (header "hx-target" request))

(defun htmx-trigger (&optional (request shiso/requests:*request*))
  "The ID of the element that triggered REQUEST, or NIL."
  (header "hx-trigger" request))

(defun htmx-trigger-name (&optional (request shiso/requests:*request*))
  "The name of the element that triggered REQUEST, or NIL."
  (header "hx-trigger-name" request))

(defun htmx-prompt (&optional (request shiso/requests:*request*))
  "What the user typed into an hx-prompt dialog, or NIL."
  (header "hx-prompt" request))

;;; Responses

(defconstant +stop-polling+ 286
  "The status that tells HTMX to stop polling.")

(defun render (body)
  "BODY as HTML: NIL is no body, a string is already HTML, a list is its
items' HTML in turn, and anything else, such as an almighty-html node, is
rendered."
  (cond ((null body) "")
        ((stringp body) body)
        ((consp body) (format nil "~{~A~}" (mapcar #'render body)))
        (t (ah:render-to-string body))))

(defun trigger-value (value)
  "An HX-Trigger header's value:
- a string, as it is;
- a symbol, as its name, in lowercase;
- a list of names, joined with commas: (:saved :closed) or (\"saved\" :closed);
- a plist of events to details, as JSON: (:item-added (:id 7)) or
  (:show-message \"Saved!\");
- a hash table or alist, as JSON.
A list of keywords alone is always names. To send a keyword as a detail,
write the detail as a string."
  (flet ((name-p (x) (or (stringp x) (symbolp x))))
    (cond ((stringp value) value)
          ((symbolp value) (string-downcase (symbol-name value)))
          ((and (consp value)
                (null (cdr (last value)))
                (or (every #'keywordp value)
                    (and (every #'name-p value)
                         (not (internal::json-plist-p value)))))
           (format nil "~{~A~^, ~}" (mapcar #'trigger-value value)))
          (t (internal:to-json value :key-case :lower)))))

(defun location-value (value)
  "An HX-Location header's value: a URL, or structured data as JSON, such as
(:path \"/items\" :target \"#main\")."
  (if (stringp value)
      (routing:canonicalize-redirect-url value)
      (let ((value (if (internal::json-plist-p value)
                       (let ((copy (copy-list value)))
                         (when (stringp (getf copy :path))
                           (setf (getf copy :path)
                                 (routing:canonicalize-redirect-url (getf copy :path))))
                         copy)
                       value)))
        (internal:to-json value :key-case :lower))))

(defun url-or-false (value)
  "HX-Push-Url and HX-Replace-Url take a URL, or false to leave the URL be.
A local URL is canonicalized, so that the address bar never shows a path
that redirects."
  (if (or (eq value :false) (eq value nil))
      "false"
      (routing:canonicalize-redirect-url value)))

(defun add-vary (headers value)
  (let ((vary (getf headers :vary)))
    (cond ((null vary) (append headers (list :vary value)))
          ((search (string-downcase value) (string-downcase vary)) headers)
          (t (setf (getf headers :vary) (format nil "~A, ~A" vary value))
             headers))))

(defun htmx-response (body &key (code 200) headers redirect refresh location
                                (push-url nil push-url-p) (replace-url nil replace-url-p)
                                retarget reswap reselect
                                trigger trigger-after-settle trigger-after-swap
                                (vary t))
  "An HTML response for HTMX, with HX-* response headers.

BODY is a string of HTML, an almighty-html node, or NIL for headers alone.
REDIRECT sends the browser to a URL, and REFRESH reloads the page. LOCATION
loads a URL as HTMX would, from a string or a plist such as
(:path \"/items\" :target \"#main\"). PUSH-URL and REPLACE-URL change the
address bar: a URL, or :FALSE. RETARGET, RESWAP and RESELECT override the
element's hx-target, hx-swap and hx-select.

TRIGGER, TRIGGER-AFTER-SETTLE and TRIGGER-AFTER-SWAP fire events in the
page: an event name, a list of names, or a plist of names to details, sent
as JSON. A list of keywords alone, such as (:saved :closed), is names. Local
URLs in REDIRECT, LOCATION, PUSH-URL and REPLACE-URL are canonicalized as
SHISO:REDIRECT-RESPONSE does.

With VARY, the default, the response varies on HX-Request, so that a cache
keeps the fragment and the whole page apart."
  (let ((headers (copy-list headers)))
    (flet ((add (name value)
             (setf headers (append headers (list name value)))))
      (when (and body (not (getf headers :content-type)))
        (add :content-type "text/html; charset=utf-8"))
      (when redirect (add :hx-redirect (routing:canonicalize-redirect-url redirect)))
      (when refresh (add :hx-refresh "true"))
      (when location (add :hx-location (location-value location)))
      (when push-url-p (add :hx-push-url (url-or-false push-url)))
      (when replace-url-p (add :hx-replace-url (url-or-false replace-url)))
      (when retarget (add :hx-retarget retarget))
      (when reswap (add :hx-reswap reswap))
      (when reselect (add :hx-reselect reselect))
      (when trigger (add :hx-trigger (trigger-value trigger)))
      (when trigger-after-settle
        (add :hx-trigger-after-settle (trigger-value trigger-after-settle)))
      (when trigger-after-swap
        (add :hx-trigger-after-swap (trigger-value trigger-after-swap)))
      (when vary (setf headers (add-vary headers "HX-Request"))))
    (list code headers (list (render body)))))

(defun htmx-redirect (url)
  "A response that sends the browser to URL, with a full page load."
  (htmx-response nil :redirect url))

(defun htmx-refresh ()
  "A response that reloads the page."
  (htmx-response nil :refresh t))

(defun htmx-stop-polling (&optional (body ""))
  "A response with status 286, which stops an element's hx-trigger=\"every
...\" polling. BODY still replaces the element."
  (htmx-response body :code +stop-polling+))

;;; htmx-ext-sse

(defun format-sse-event (event-name html &key id retry)
  "An event for htmx-ext-sse: EVENT-NAME, which an element names in
sse-swap, and HTML, a string or almighty-html node, as its data."
  (sse:format-event :event event-name :data (render html) :id id :retry retry))

(defun send-event (stream event-name html &key id retry)
  "Send FORMAT-SSE-EVENT's event on STREAM, a shiso/sse stream."
  (sse:send-raw stream (format-sse-event event-name html :id id :retry retry)))

(defun close-sse (stream close-event-name &optional html)
  "Send the event that an element's sse-close names, so that HTMX closes its
EventSource rather than reconnecting, then close STREAM."
  (send-event stream close-event-name (or html ""))
  (sse:close-stream stream))

(defun publish-event (topic event-name html &key id retry broker)
  "Send FORMAT-SSE-EVENT's event to every stream subscribed to TOPIC. Return
how many streams took it."
  (sse:publish topic (format-sse-event event-name html :id id :retry retry)
               :broker broker))
