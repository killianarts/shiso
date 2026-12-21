(defpackage #:shiso/datastar
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:sse #:shiso/sse)
                    (#:errors #:shiso/errors)
                    (#:internal #:shiso/internal)
                    (#:req #:lack/request))
  (:export
   ;; Reading signals
   #:datastar-request-p
   #:read-signals
   #:read-signal
   #:with-signals
   ;; Events
   #:format-patch-elements
   #:format-patch-signals
   #:format-execute-script
   #:+patch-modes+
   ;; Responses
   #:datastar-response
   ;; On a stream
   #:patch-elements
   #:patch-signals
   #:execute-script
   ;; To a topic
   #:publish-elements
   #:publish-signals
   #:publish-script
   ;; JSON
   #:to-json))

(in-package #:shiso/datastar)

;;;; Datastar 1.x: read the signals a request sends, and answer with events
;;;; that patch elements and signals in the page. The events follow the
;;;; Datastar SDK specification: a field is written only when it isn't the
;;;; default.

;;; Reading signals

(defun datastar-request-p (&optional (request shiso/requests:*request*))
  "True when REQUEST came from a Datastar action, which sends a
Datastar-Request header."
  (and request
       (gethash "datastar-request" (req:request-headers request))
       t))

(defun bad-signals (cause)
  (error 'errors:bad-request :message "The Datastar signals are not a JSON object."
                             :cause cause))

(defun parse-signals (json)
  "JSON, a string, as a hash table of signals. An empty string is no signals."
  (if (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) json)))
      (make-hash-table :test 'equal)
      (let ((parsed (handler-case (let ((yason:*parse-object-as* :hash-table)
                                        (yason:*parse-json-arrays-as-vectors* nil))
                                    (yason:parse json))
                      (error (e) (bad-signals e)))))
        (unless (hash-table-p parsed)
          (bad-signals nil))
        parsed)))

(defun query-signals (request)
  (cdr (assoc "datastar" (req:request-query-parameters request) :test #'string=)))

(defun body-signals (request)
  (let ((octets (req:request-content request)))
    (and (plusp (length octets))
         (handler-case (trivial-utf-8:utf-8-bytes-to-string octets)
           (error (e) (bad-signals e))))))

(defun read-signals (&optional (request shiso/requests:*request*))
  "The signals REQUEST sent, as a hash table of names to values, empty when
it sent none. A GET sends them as JSON in the datastar query parameter.
Other methods send them as the JSON body; when the body is empty, the query
parameter is read instead. Malformed JSON signals SHISO:BAD-REQUEST."
  (let ((json (if (eq (req:request-method request) :get)
                  (query-signals request)
                  (or (body-signals request) (query-signals request)))))
    (parse-signals (or json ""))))

(defun signal-in (signals name default)
  "The value of NAME in SIGNALS. NAME may be a dotted path, such as
\"user.email\", into nested signals. Return DEFAULT when it is absent, and as
the second value whether it was present."
  (let ((value signals))
    (dolist (part (uiop:split-string name :separator ".") (values value t))
      (multiple-value-bind (next presentp)
          (and (hash-table-p value) (gethash part value))
        (unless presentp
          (return (values default nil)))
        (setf value next)))))

(defun read-signal (name &optional default (request shiso/requests:*request*))
  "The value of the signal NAME that REQUEST sent, or DEFAULT. NAME may be a
dotted path, such as \"user.email\". The second value says whether the
signal was there."
  (signal-in (read-signals request) name default))

(defmacro with-signals ((&rest bindings) &body body)
  "Bind each VAR to a signal of the current request, read once, and run BODY.
Each binding is (VAR NAME &optional DEFAULT), where NAME is a signal's name
or a dotted path:

  (with-signals ((title \"title\") (page \"page\" 1))
    ...)"
  (let ((signals (gensym "SIGNALS")))
    `(let* ((,signals (read-signals))
            ,@(loop for (var name default) in bindings
                    collect `(,var (values (signal-in ,signals ,name ,default)))))
       ,@body)))

;;; JSON

(defun to-json (value)
  "VALUE as JSON. A hash table, plist or alist is an object: keyword keys
become camelCase, as Datastar names signals, so that :user-name is
\"userName\". Another list or a vector is an array. T is true, NIL is false
and :NULL is null. A string or number is itself."
  (internal:to-json value :key-case :camel))

;;; Events

(defparameter +patch-modes+
  '(:outer :inner :replace :prepend :append :before :after :remove)
  "How a patch puts its elements in the page. :OUTER, the default, morphs
the element of the same ID.")

(defparameter +default-retry+ 1000
  "Datastar's default retry, in milliseconds: a RETRY of it isn't written.")

(defun render (elements)
  "ELEMENTS as HTML: a string is already HTML, and anything else, such as an
almighty-html node or a list of them, is rendered."
  (cond ((null elements) nil)
        ((stringp elements) elements)
        ((consp elements)
         (format nil "~{~A~}" (mapcar #'render elements)))
        (t (ah:render-to-string elements))))

(defun datastar-event (event lines id retry)
  "EVENT with one data: line for each of LINES."
  (sse:format-event :event event
                    :id id
                    :retry (and retry (/= retry +default-retry+) retry)
                    :data (and lines (format nil "~{~A~^~%~}" lines))))

(defun prefixed-lines (prefix text)
  (mapcar (lambda (line) (concatenate 'string prefix line))
          (sse::split-lines text)))

(defun keyword-name (keyword)
  (string-downcase (symbol-name keyword)))

(defun format-patch-elements (elements &key mode selector use-view-transition namespace
                                            id retry)
  "A datastar-patch-elements event that patches ELEMENTS into the page.
ELEMENTS is HTML: a string, an almighty-html node, or a list of them. MODE is
one of +PATCH-MODES+; the default, :OUTER, replaces each element that has the
same ID. SELECTOR picks the target instead of the IDs. USE-VIEW-TRANSITION
animates the patch. NAMESPACE is :SVG or :MATHML for elements of those
kinds. With :REMOVE, ELEMENTS may be NIL and SELECTOR names what to remove."
  (when mode
    (unless (member mode +patch-modes+)
      (error "~S is not a Datastar patch mode: use one of ~{~(~S~)~^, ~}." mode +patch-modes+)))
  (when namespace
    (unless (member namespace '(:html :svg :mathml))
      (error "~S is not a Datastar namespace: use :HTML, :SVG or :MATHML." namespace)))
  (let ((html (render elements)))
    (when (and (null html) (not (eq mode :remove)))
      (error "A Datastar patch needs elements, unless its mode is :REMOVE."))
    (datastar-event
     "datastar-patch-elements"
     (append (and selector (list (format nil "selector ~A" (sse::single-line selector "selector"))))
             (and mode (not (eq mode :outer)) (list (format nil "mode ~A" (keyword-name mode))))
             (and use-view-transition (list "useViewTransition true"))
             (and namespace (not (eq namespace :html))
                  (list (format nil "namespace ~A" (keyword-name namespace))))
             (and html (prefixed-lines "elements " html)))
     id retry)))

(defun format-patch-signals (signals &key only-if-missing id retry)
  "A datastar-patch-signals event that merges SIGNALS into the page's.
SIGNALS is a JSON string, or Lisp data that TO-JSON encodes, such as
(:saved t :count 3). A signal set to :NULL is removed. With ONLY-IF-MISSING,
only signals the page lacks are set."
  (let ((json (if (stringp signals) signals (to-json signals))))
    (datastar-event
     "datastar-patch-signals"
     (append (and only-if-missing (list "onlyIfMissing true"))
             (prefixed-lines "signals " json))
     id retry)))

(defun escape-attribute (value)
  (with-output-to-string (out)
    (loop for char across (princ-to-string value)
          do (case char
               (#\& (write-string "&amp;" out))
               (#\" (write-string "&quot;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (t (write-char char out))))))

(defun script-element (script auto-remove attributes)
  (with-output-to-string (out)
    (write-string "<script" out)
    (loop for (name value) on attributes by #'cddr
          do (format out " ~A=\"~A\"" (if (symbolp name) (keyword-name name) name)
                     (escape-attribute value)))
    (when auto-remove
      (write-string " data-effect=\"el.remove()\"" out))
    (write-string ">" out)
    ;; "</script" would end the element early.
    (write-string (cl-ppcre:regex-replace-all "(?i)</script" script "<\\\\/script") out)
    (write-string "</script>" out)))

(defun format-execute-script (script &key (auto-remove t) attributes id retry)
  "An event that runs SCRIPT, JavaScript, in the page: a patch that appends
a <script> element to the body. With AUTO-REMOVE, the default, the element
removes itself once it has run. ATTRIBUTES is a plist of further attributes
for the element, such as (:type \"module\")."
  (datastar-event
   "datastar-patch-elements"
   (append (list "selector body" "mode append")
           (prefixed-lines "elements " (script-element script auto-remove attributes)))
   id retry))

;;; Responses and streams

(defun datastar-response (&rest events)
  "A whole response of EVENTS, strings from FORMAT-PATCH-ELEMENTS,
FORMAT-PATCH-SIGNALS and FORMAT-EXECUTE-SCRIPT. Datastar applies each one,
then the response ends."
  (sse:sse-response events))

(defun patch-elements (stream elements &rest options)
  "Send FORMAT-PATCH-ELEMENTS's event on STREAM. OPTIONS are its keywords."
  (sse:send-raw stream (apply #'format-patch-elements elements options)))

(defun patch-signals (stream signals &rest options)
  "Send FORMAT-PATCH-SIGNALS's event on STREAM. OPTIONS are its keywords."
  (sse:send-raw stream (apply #'format-patch-signals signals options)))

(defun execute-script (stream script &rest options)
  "Send FORMAT-EXECUTE-SCRIPT's event on STREAM. OPTIONS are its keywords."
  (sse:send-raw stream (apply #'format-execute-script script options)))

(defun without-broker (options)
  (let ((options (copy-list options)))
    (remf options :broker)
    options))

(defun publish-elements (topic elements &rest options &key broker &allow-other-keys)
  "Send FORMAT-PATCH-ELEMENTS's event to every stream subscribed to TOPIC.
OPTIONS are its keywords, and BROKER. Return how many streams took it."
  (sse:publish topic (apply #'format-patch-elements elements (without-broker options))
               :broker broker))

(defun publish-signals (topic signals &rest options &key broker &allow-other-keys)
  "Send FORMAT-PATCH-SIGNALS's event to every stream subscribed to TOPIC.
Return how many streams took it."
  (sse:publish topic (apply #'format-patch-signals signals (without-broker options))
               :broker broker))

(defun publish-script (topic script &rest options &key broker &allow-other-keys)
  "Send FORMAT-EXECUTE-SCRIPT's event to every stream subscribed to TOPIC.
Return how many streams took it."
  (sse:publish topic (apply #'format-execute-script script (without-broker options))
               :broker broker))
