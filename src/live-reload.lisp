(defpackage #:shiso/live-reload
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  (:export
   #:*path*
   #:notify-reload
   #:close-all-clients
   #:wrap-live-reload
   #:install-editor-hooks
   ;; The registry, for tests and tools
   #:register-client
   #:client-count
   #:successful-compilation-p
   #:plain-payload
   #:datastar-payload))

(in-package #:shiso/live-reload)

;;;; Live reload in development. A browser tab holds open a stream of
;;;; server-sent events at *PATH*. NOTIFY-RELOAD writes a "reload" event to
;;;; every open stream, and the tab reloads. Compiling code in SLY or SLIME
;;;; calls NOTIFY-RELOAD, so that recompiling a component or a controller
;;;; updates the tab at once.
;;;;
;;;; The stream is served only when :server/debugp is true.

(defparameter *path* "/__shiso/live-reload"
  "The URL of the stream. Everything under /__shiso/ is Shiso's own.")

(defparameter *ping-seconds* 15
  "How long a stream waits between comments. A comment keeps proxies from
closing an idle stream, and fails at once for a tab that has gone, which
frees the thread that served it.")

;;; Payloads

(defun plain-payload ()
  "The event for a browser's EventSource."
  (format nil "event: reload~%data: 1~%~%"))

(defun datastar-payload ()
  "The event for Datastar 1.x: patch a script into the body, which reloads
the page. The script removes its own element, as Datastar's SDKs do for
scripts they send."
  (format nil "event: datastar-patch-elements~%~
               data: mode append~%~
               data: selector body~%~
               data: elements <script data-effect=\"el.remove()\">~
               window.location.reload()</script>~%~%"))

(defun payload (mode)
  (ecase mode
    (:datastar (datastar-payload))
    (:plain (plain-payload))))

;;; The registry of open streams

(defstruct (client (:constructor make-client (writer mode)))
  "One open stream. WRITER is a Clack writer: a function of a string, and of
:CLOSE. LOCK guards writes and DONEP. A thread that serves the stream waits
on WAKE until DONEP."
  writer
  mode
  (lock (bt2:make-lock :name "Shiso live-reload client"))
  (wake (bt2:make-condition-variable :name "Shiso live-reload client"))
  (donep nil))

(defvar *clients* '()
  "The open streams.")

(defvar *clients-lock* (bt2:make-lock :name "Shiso live-reload clients"))

(defun register-client (writer &optional (mode :plain))
  "Add a stream that writes through WRITER, in MODE, :PLAIN or :DATASTAR.
Return the client."
  (check-type mode (member :plain :datastar))
  (let ((client (make-client writer mode)))
    (bt2:with-lock-held (*clients-lock*)
      (push client *clients*))
    client))

(defun client-count ()
  "How many streams are open."
  (bt2:with-lock-held (*clients-lock*)
    (length *clients*)))

(defun forget-client (client)
  (bt2:with-lock-held (*clients-lock*)
    (setf *clients* (remove client *clients*))))

(defun write-locked (client text)
  "Write TEXT to CLIENT, whose lock the caller holds. True when it was
written; NIL, with CLIENT done, when the stream is closed or broken."
  (unless (client-donep client)
    (handler-case (progn (funcall (client-writer client) text) t)
      (error ()
        (setf (client-donep client) t)
        (bt2:condition-notify (client-wake client))
        nil))))

(defun write-to-client (client text)
  (bt2:with-lock-held ((client-lock client))
    (write-locked client text)))

(defun finish-client (client &key close)
  "Forget CLIENT and wake the thread that serves it. With CLOSE, end its
stream first."
  (forget-client client)
  (bt2:with-lock-held ((client-lock client))
    (when (and close (not (client-donep client)))
      (ignore-errors (funcall (client-writer client) "" :close t)))
    (setf (client-donep client) t)
    (bt2:condition-notify (client-wake client))))

(defun notify-reload ()
  "Tell every open browser tab to reload. Remove each stream that has closed
or broken. Return how many tabs were told. Call it from anywhere: an editor's
compile hook, or your own code."
  (let ((clients (bt2:with-lock-held (*clients-lock*) (copy-list *clients*)))
        (told 0))
    (dolist (client clients)
      (if (write-to-client client (payload (client-mode client)))
          (incf told)
          (finish-client client)))
    told))

(defun close-all-clients ()
  "End every open stream and forget it. SHISO:STOP calls it first: a server
can't stop while a thread is still serving a stream."
  (let ((clients (bt2:with-lock-held (*clients-lock*)
                   (prog1 *clients* (setf *clients* '())))))
    (dolist (client clients)
      (finish-client client :close t))
    (length clients)))

;;; The stream

(defun debugp ()
  (ignore-errors (settei:setting :server/debugp)))

(defun query-parameter (env name)
  "The value of NAME in ENV's query string, or NIL. Not decoded: the values
this file reads are plain words."
  (let ((query (getf env :query-string)))
    (when (and query (plusp (length query)))
      (loop with start = 0
            for end = (or (position #\& query :start start) (length query))
            for equals = (position #\= query :start start :end end)
            when (and equals (string= name query :start2 start :end2 equals))
              do (return (subseq query (1+ equals) end))
            while (< end (length query))
            do (setf start (1+ end))))))

(defun request-mode (env)
  ":DATASTAR for ?mode=datastar, and for a request that has Datastar's own
header, unless ?mode=plain says otherwise. Otherwise :PLAIN."
  (let ((mode (query-parameter env "mode")))
    (cond ((equal mode "plain") :plain)
          ((equal mode "datastar") :datastar)
          ((internal:env-header env "datastar-request") :datastar)
          (t :plain))))

(defun serve-stream (env)
  "The response that opens the stream: a function of Clack's responder.
Hunchentoot serves each request on a thread of its own, and ends the
response when the handler returns, so on its sockets the function waits until
the stream is done. Woo's sockets are asynchronous: waiting would stop its
event loop, so it answers 204, which tells EventSource not to retry."
  (let ((io (getf env :clack.io))
        (mode (request-mode env)))
    (if (and io (clack.socket:socket-async-p io))
        (list 204 '() '())
        (lambda (responder)
          (let* ((writer (funcall responder
                                  (list 200 (list :content-type "text/event-stream"
                                                  :cache-control "no-cache"
                                                  :x-accel-buffering "no"))))
                 (client (register-client writer mode)))
            ;; A comment, so that the browser sees the stream open at once.
            (write-to-client client (format nil ": connected~%~%"))
            (when io
              (wait-until-done client)))))))

(defun wait-until-done (client)
  "Hold this thread until CLIENT is done, writing a comment every
*PING-SECONDS*."
  (unwind-protect
       (bt2:with-lock-held ((client-lock client))
         (loop until (client-donep client)
               do (bt2:condition-wait (client-wake client) (client-lock client)
                                      :timeout *ping-seconds*)
                  (unless (client-donep client)
                    (write-locked client (format nil ": ping~%~%")))))
    (forget-client client)))

(defun wrap-live-reload (app)
  "Serve the stream at *PATH* when :server/debugp is true, read for each
request. Everything else goes to APP."
  (lambda (env)
    (if (and (eq (getf env :request-method) :get)
             (equal (getf env :path-info) *path*)
             (debugp))
        (serve-stream env)
        (funcall app env))))

;;; Compiling in the editor

(defun successful-compilation-p (values)
  "True when VALUES, what an editor's compile command returned, holds a
successful compilation result: (:COMPILATION-RESULT notes successp ...), or a
list of them. SLY and SLIME shape them alike."
  (flet ((successful (result)
           (and (consp result)
                (eq (first result) :compilation-result)
                (third result)
                t)))
    (let ((result (and (consp values) (first values))))
      (or (successful result)
          (and (consp result) (some #'successful result))))))

(defparameter *editors*
  '(("SLYNK" "SLYNK-BACKEND")
    ("SWANK" "SWANK/BACKEND"))
  "Each editor's Lisp-side package, and its backend's, which wraps functions.")

(defparameter *compile-commands*
  '("COMPILE-STRING-FOR-EMACS" "COMPILE-FILE-FOR-EMACS"
    "COMPILE-MULTIPLE-STRINGS-FOR-EMACS")
  "What C-c C-c and C-c C-k call.")

(defun reload-after-compile (values)
  (when (ignore-errors (successful-compilation-p values))
    (ignore-errors (notify-reload))))

(defun install-editor-hooks ()
  "Have SLY's Slynk and SLIME's Swank call NOTIFY-RELOAD after a compile
command succeeds. Do nothing for an editor that isn't loaded, and for one
already hooked. Return the names of the editors hooked now. SHISO:START calls
it in debug mode, so it finds an editor loaded after Shiso."
  (let ((hooked '()))
    (loop for (package-name backend-name) in *editors*
          for package = (find-package package-name)
          for backend = (find-package backend-name)
          for wrap = (and backend (find-symbol "WRAP" backend))
          for wrapped-p = (and backend (find-symbol "WRAPPED-P" backend))
          when (and package wrap (fboundp wrap) wrapped-p (fboundp wrapped-p))
            do (let ((installed nil))
                 (dolist (command *compile-commands*)
                   (let ((function (find-symbol command package)))
                     (when (and function (fboundp function)
                                (not (funcall wrapped-p function 'shiso-live-reload)))
                       (ignore-errors
                        (funcall wrap function 'shiso-live-reload
                                 :after 'reload-after-compile)
                        (setf installed t)))))
                 (when installed (push package-name hooked))))
    (nreverse hooked)))

(install-editor-hooks)
