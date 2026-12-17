(defpackage #:shiso/cdn
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  (:export
   #:purge-cdn
   #:cdn-purge
   #:cdn-error
   #:cdn-error-status
   #:cdn-error-body
   ;; For Shiso's other parts: the request transaction and shutdown
   #:call-with-purge-after-commit
   #:stop-purge-worker
   #:purge-worker-running-p
   ;; For tests
   #:*http-post-fn*
   #:*coalesce-seconds*
   #:*retry-delays*
   #:*sleep-fn*))

(in-package #:shiso/cdn)

;;;; CDN purging: tell the CDN that pages have changed. A purge is a request:
;;;; everything, or tags, URLs and URL prefixes. A provider sends it.
;;;;
;;;; Where it goes depends on who asks. A management command asks with
;;;; :WAIT T and gets the answer. A running site queues the request for a
;;;; thread that gathers the requests of a couple of seconds into one, as the
;;;; CDN limits how often and how much it will purge. A request that writes to
;;;; the database holds its purges until the changes are saved.

(define-condition cdn-error (error)
  ((message :initarg :message :reader cdn-error-message)
   (status :initarg :status :initform nil :reader cdn-error-status)
   (body :initarg :body :initform nil :reader cdn-error-body))
  (:report (lambda (condition stream)
             (format stream "The CDN purge failed: ~a" (cdn-error-message condition))))
  (:documentation "A purge that the CDN refused, or that couldn't reach it."))

;;; Settings
;;;
;;; The worker thread doesn't see the settings that apply to a request, such
;;; as those of WITH-SETTINGS. So PURGE-CDN reads them when it is called and
;;; passes them along, and *CONFIG* holds them while a purge is sent.

(defparameter *config-names* '(:cdn/provider :cdn/zone-id :cdn/api-token :shiso/site-origin)
  "The settings a purge needs.")

(defvar *config* nil
  "The settings of the purge being sent, a plist, or NIL to read them as they are.")

(defun snapshot-config ()
  (loop for name in *config-names*
        append (list name (settei:setting name))))

(defun cdn-setting (name)
  (if *config*
      (getf *config* name)
      (settei:setting name)))

;;; Requests: (:everything BOOL :tags LIST :urls LIST :prefixes LIST)

(defun make-request (&key everything tags urls prefixes)
  (list :everything (and everything t)
        :tags (remove-duplicates (copy-list tags) :test #'string= :from-end t)
        :urls (remove-duplicates (copy-list urls) :test #'string= :from-end t)
        :prefixes (remove-duplicates (copy-list prefixes) :test #'string= :from-end t)))

(defun request-empty-p (request)
  (destructuring-bind (&key everything tags urls prefixes) request
    (not (or everything tags urls prefixes))))

(defun merge-requests (a b)
  "One request that does what both A and B do."
  (make-request :everything (or (getf a :everything) (getf b :everything))
                :tags (append (getf a :tags) (getf b :tags))
                :urls (append (getf a :urls) (getf b :urls))
                :prefixes (append (getf a :prefixes) (getf b :prefixes))))

(defun describe-request (request)
  (destructuring-bind (&key everything tags urls prefixes) request
    (if everything
        "everything"
        (format nil "~{~a~^; ~}"
                (remove nil
                        (list (and tags (format nil "tags ~{~a~^, ~}" tags))
                              (and urls (format nil "URLs ~{~a~^, ~}" urls))
                              (and prefixes (format nil "prefixes ~{~a~^, ~}" prefixes))))))))

(defun log-cdn (control &rest arguments)
  (internal:write-log (format nil "~&[~a] CDN ~?~%" (internal:format-utc-timestamp)
                              control arguments)))

;;; Providers

(defgeneric cdn-purge (provider request)
  (:documentation "Purge what REQUEST names, from the CDN PROVIDER, a keyword,
and return true. REQUEST is a plist: :EVERYTHING, :TAGS, :URLS and :PREFIXES.
Signal CDN-ERROR if the CDN refuses it. Add a method for another CDN."))

(defmethod cdn-purge ((provider (eql :none)) request)
  (log-cdn "Would purge ~a. :cdn/provider is none, so nothing is sent."
           (describe-request request))
  t)

;;; Cloudflare

(defparameter *tags-per-call* 100
  "The most tags Cloudflare purges in one call.")

(defparameter *urls-per-call* 30
  "The most URLs or prefixes Cloudflare purges in one call.")

(defvar *http-post-fn* 'curl-post
  "The function that posts to the CDN's API. It takes the URL, an alist of
headers and the body, a string, and returns the status and the body of the
answer. It signals CDN-ERROR when it can't reach the server. Tests replace it.")

(defvar *retry-delays* '(5 15 30 60)
  "The seconds to wait before each new try when Cloudflare answers 429, Too
Many Requests. After the last, the purge fails.")

(defvar *sleep-fn* 'sleep
  "The function that waits between tries. Tests replace it.")

(defun config-string (string)
  "STRING as a quoted value in a curl config file."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across string
          do (case char
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (write-char char out))))
    (write-char #\" out)))

(defun curl-post (url headers body)
  "Post BODY to URL with curl. The headers, including the token, go to curl
as a config file on its standard input, so that they never appear in the
process list. Return the status and the answer's body."
  (dolist (header headers)
    (when (find-if (lambda (char) (member char '(#\Newline #\Return))) (cdr header))
      (error 'cdn-error :message (format nil "The ~a header has a line break in it."
                                         (car header)))))
  (let ((config (with-output-to-string (out)
                  (format out "url = ~a~%" (config-string url))
                  (format out "request = \"POST\"~%")
                  (loop for (name . value) in headers
                        do (format out "header = ~a~%"
                                   (config-string (format nil "~a: ~a" name value))))
                  (format out "data = ~a~%" (config-string body))
                  (format out "silent~%show-error~%")
                  (format out "connect-timeout = 10~%max-time = 30~%")
                  (format out "write-out = ~a~%" (config-string (format nil "~%%{http_code}"))))))
    (multiple-value-bind (output error-output code)
        (handler-case
            (uiop:run-program (list "curl" "-K" "-")
                              :input (make-string-input-stream config)
                              :output :string :error-output :string
                              :ignore-error-status t)
          (error (condition)
            (error 'cdn-error :message (format nil "curl didn't run: ~a" condition))))
      (unless (zerop code)
        (error 'cdn-error
               :message (format nil "curl failed with status ~d: ~a" code
                                (string-trim '(#\Newline #\Space) error-output))))
      (let* ((newline (position #\Newline output :from-end t))
             (status (and newline (parse-integer output :start (1+ newline) :junk-allowed t))))
        (unless status
          (error 'cdn-error :message "curl gave no HTTP status."))
        (values status (subseq output 0 newline))))))

(defun json-array (strings)
  (with-output-to-string (out)
    (write-char #\[ out)
    (loop for string in strings
          for first = t then nil
          do (unless first (write-char #\, out))
             (internal:write-json-string string out))
    (write-char #\] out)))

(defun purge-body (key values)
  "The JSON body that purges VALUES, a list of strings, as KEY: tags, files
or prefixes. KEY is a string."
  (format nil "{~s:~a}" key (json-array values)))

(defun chunks (list size)
  (loop while list
        collect (loop repeat size while list collect (pop list))))

(defun site-origin ()
  (or (cdn-setting :shiso/site-origin)
      (error 'cdn-error :message "A URL to purge is a path, and :shiso/site-origin is not set.")))

(defun absolute-url (url)
  "URL, made absolute with :shiso/site-origin when it is a path."
  (if (and (plusp (length url)) (char= (char url 0) #\/))
      (concatenate 'string (string-right-trim "/" (site-origin)) url)
      url))

(defun prefix-without-scheme (prefix)
  "PREFIX as Cloudflare wants a URL prefix: host and path, with no scheme."
  (let* ((url (absolute-url prefix))
         (scheme (search "://" url)))
    (if scheme (subseq url (+ scheme 3)) url)))

(defun api-message (body)
  "The first error message in a Cloudflare answer, or BODY's start."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings "\"message\"\\s*:\\s*\"((?:[^\"\\\\]|\\\\.)*)\"" (or body ""))
    (if match
        (aref groups 0)
        (let ((body (string-trim '(#\Newline #\Space) (or body ""))))
          (subseq body 0 (min 200 (length body)))))))

(defun cloudflare-post (body)
  "Send one purge call, BODY, to Cloudflare. Wait and try again while it
answers 429. Return true, or signal CDN-ERROR."
  (let ((url (format nil "https://api.cloudflare.com/client/v4/zones/~a/purge_cache"
                     (cdn-setting :cdn/zone-id)))
        (headers (list (cons "Authorization"
                             (format nil "Bearer ~a" (cdn-setting :cdn/api-token)))
                       (cons "Content-Type" "application/json")))
        (delays *retry-delays*))
    (loop
      (multiple-value-bind (status answer) (funcall *http-post-fn* url headers body)
        (cond
          ((and (eql status 200)
                (cl-ppcre:scan "\"success\"\\s*:\\s*true" (or answer "")))
           (return t))
          ((and (eql status 429) delays)
           (funcall *sleep-fn* (pop delays)))
          (t
           (error 'cdn-error :status status :body answer
                             :message (format nil "Cloudflare answered ~a: ~a"
                                              status (api-message answer)))))))))

(defmethod cdn-purge ((provider (eql :cloudflare)) request)
  (destructuring-bind (&key everything tags urls prefixes) request
    (cond
      (everything
       (cloudflare-post "{\"purge_everything\":true}"))
      (t
       (dolist (chunk (chunks tags *tags-per-call*))
         (cloudflare-post (purge-body "tags" chunk)))
       (dolist (chunk (chunks (mapcar #'absolute-url urls) *urls-per-call*))
         (cloudflare-post (purge-body "files" chunk)))
       (dolist (chunk (chunks (mapcar #'prefix-without-scheme prefixes) *urls-per-call*))
         (cloudflare-post (purge-body "prefixes" chunk)))
       t))))

;;; The worker

(defvar *coalesce-seconds* 2
  "How long the worker gathers purge requests before it sends them as one.")

(defvar *lock* (bt2:make-lock :name "Shiso CDN purge"))

(defvar *wake* (bt2:make-condition-variable :name "Shiso CDN purge"))

(defvar *pending* nil
  "The merged request waiting for the worker, or NIL.")

(defvar *pending-config* nil
  "The settings of the latest request in *PENDING*.")

(defvar *first-at* nil
  "When *PENDING* got its first request, in internal real time.")

(defvar *worker* nil
  "The worker's state, (thread . stop-p), or NIL.")

(defun run-request (request config)
  "Send REQUEST with the settings CONFIG, and log a failure instead of
signalling it."
  (let ((*config* config))
    (handler-case (cdn-purge (provider) request)
      (error (condition)
        (log-cdn "Purging ~a failed: ~a" (describe-request request) condition)
        nil))))

(defun take-pending ()
  "The merged request waiting and its settings, which are no longer waiting.
Call with *LOCK* held."
  (multiple-value-prog1 (values *pending* *pending-config*)
    (setf *pending* nil *pending-config* nil *first-at* nil)))

(defun worker-loop (state)
  "Wait for a request, gather those that follow within *COALESCE-SECONDS*,
and send them as one. STATE is (thread . stop-p). When stopping, send what is
waiting at once, then end."
  (loop
    (let ((request nil)
          (config nil)
          (stop nil))
      (bt2:with-lock-held (*lock*)
        (loop until (or *pending* (cdr state))
              do (bt2:condition-wait *wake* *lock*))
        (loop while (and *pending* (not (cdr state)))
              do (let ((left (- *coalesce-seconds*
                                (/ (- (get-internal-real-time) *first-at*)
                                   internal-time-units-per-second))))
                   (if (plusp left)
                       (bt2:condition-wait *wake* *lock* :timeout left)
                       (return))))
        (setf (values request config) (take-pending)
              stop (cdr state)))
      (when request
        (run-request request config))
      (when stop
        (return)))))

(defun provider ()
  (cdn-setting :cdn/provider))

(defun purge-worker-running-p ()
  "True when the thread that sends purges is running."
  (let ((state *worker*))
    (and state (not (cdr state)) (bt2:thread-alive-p (car state)) t)))

(defun ensure-worker ()
  "Start the worker if it isn't running. Call with *LOCK* held."
  (unless (purge-worker-running-p)
    (let ((state (cons nil nil)))
      (setf (car state) (bt2:make-thread (lambda () (worker-loop state))
                                         :name "Shiso CDN purge")
            *worker* state))))

(defun enqueue (request config)
  (bt2:with-lock-held (*lock*)
    (setf *pending* (if *pending* (merge-requests *pending* request) request)
          *pending-config* config)
    (unless *first-at*
      (setf *first-at* (get-internal-real-time)))
    (ensure-worker)
    (bt2:condition-notify *wake*)))

(defun stop-purge-worker (&key (wait 30))
  "Stop the worker. It sends what it holds first, without waiting out the
window. Wait up to WAIT seconds for that. SHISO:STOP calls this."
  (let ((state (bt2:with-lock-held (*lock*)
                 (let ((state *worker*))
                   (when state
                     (setf (cdr state) t)
                     (bt2:condition-notify *wake*))
                   state))))
    (when state
      (let ((deadline (+ (get-internal-real-time) (* wait internal-time-units-per-second))))
        (loop while (and (bt2:thread-alive-p (car state))
                         (< (get-internal-real-time) deadline))
              do (sleep 0.01)))
      (if (bt2:thread-alive-p (car state))
          (log-cdn "The purge thread is still sending; it stops when it is done")
          (bt2:with-lock-held (*lock*)
            (when (eq *worker* state)
              (setf *worker* nil)))))
    nil))

;;; Purging

(defvar *deferred* nil
  "Inside CALL-WITH-PURGE-AFTER-COMMIT, the purges to send once the transaction
commits, as (request wait config) entries.")

(defun dispatch (request wait config)
  "Send REQUEST by the provider that CONFIG, the settings, names: at once, and
signalling a failure, when WAIT, otherwise by the worker."
  (let* ((*config* config)
         (provider (provider)))
    (cond ((or wait (eq provider :none))
           (cdn-purge provider request))
          (t
           (enqueue request config)
           t))))

(defun purge-cdn (&key everything tags urls prefixes wait)
  "Tell the CDN to forget pages: EVERYTHING it holds, or the pages with any of
TAGS (strings, from Cache-Tag), the URLS, or the pages under any of PREFIXES.
A path such as \"/works\" is made absolute with :shiso/site-origin.

With :cdn/provider NONE, log what would be purged. Otherwise a thread sends
the purge, together with those that follow it within two seconds, and logs a
failure. With WAIT, send it now and signal CDN-ERROR if the CDN refuses it.
A management command uses WAIT.

In a request that writes to the database, the purge waits until the changes
are saved, and is dropped if the request fails. Return true when a purge was
sent or queued."
  (let ((request (make-request :everything everything :tags tags
                               :urls urls :prefixes prefixes)))
    (cond ((request-empty-p request) nil)
          (*deferred*
           (vector-push-extend (list request wait (snapshot-config)) *deferred*)
           t)
          (t (dispatch request wait (snapshot-config)) t))))

(defun call-with-purge-after-commit (function)
  "Call FUNCTION, which runs a database transaction. Purges it asks for wait,
and are sent only if FUNCTION returns: when the transaction commits. If
FUNCTION exits otherwise, they are dropped with the changes. Shiso wraps each
request that writes in this."
  (if *deferred*
      (funcall function)
      (let ((deferred (make-array 0 :adjustable t :fill-pointer t)))
        (multiple-value-prog1 (let ((*deferred* deferred))
                                (funcall function))
          ;; The changes are saved: an error now can't undo them, so it is
          ;; logged rather than signalled.
          (loop for (request wait config) across deferred
                do (handler-case (dispatch request wait config)
                     (error (condition)
                       (log-cdn "Purging ~a failed after the request's changes were saved: ~a"
                                (describe-request request) condition))))))))
