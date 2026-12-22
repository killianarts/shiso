(defpackage #:shiso/live-reload
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:client-address #:shiso/client-address)
                    (#:internal #:shiso/internal)
                    (#:sse #:shiso/sse))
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
;;;; server-sent events at *PATH*, subscribed to a topic of shiso/sse.
;;;; NOTIFY-RELOAD publishes a "reload" event to every open stream, and the
;;;; tab reloads. Compiling code in SLY or SLIME
;;;; calls NOTIFY-RELOAD, so that recompiling a component or a controller
;;;; updates the tab at once.
;;;;
;;;; The stream is served only when :server/debugp is true. It works on
;;;; Hunchentoot and on Shiso's vendored Woo.

(defparameter *path* "/__shiso/live-reload"
  "The URL of the stream. Everything under /__shiso/ is Shiso's own.")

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

;;; The streams, a topic for each payload

(defun topic (mode)
  (list :shiso/live-reload mode))

(defparameter *modes* '(:plain :datastar))

(defun register-client (writer &optional (mode :plain))
  "Add a stream that writes through WRITER, a Clack writer, in MODE, :PLAIN
or :DATASTAR. Return the stream. For tests and tools: a tab's stream comes
from the request."
  (check-type mode (member :plain :datastar))
  (sse:attach-writer writer :topics (list (topic mode))))

(defun client-count ()
  "How many streams are open."
  (loop for mode in *modes* sum (sse:subscriber-count (topic mode))))

(defun notify-reload ()
  "Tell every open browser tab to reload. A stream that has closed or broken
is removed. Return how many tabs were told. Call it from anywhere: an
editor's compile hook, or your own code."
  (loop for mode in *modes*
        sum (sse:publish (topic mode) (payload mode))))

(defun close-all-clients ()
  "End every open stream and forget it. Return how many there were."
  (let ((streams (loop for mode in *modes*
                       append (sse::topic-streams (topic mode) sse:*broker*))))
    (dolist (stream streams)
      (unless (sse:close-stream stream)
        (sse::finish-stream stream :broken t)))
    (length streams)))

(defun wait-until-done (client)
  "Hold this thread until CLIENT's stream is closed."
  (sse:wait-until-closed client))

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
  "The response that opens the stream, subscribed to its mode's topic. Never
compressed: a reload carries a few bytes."
  (let ((mode (request-mode env)))
    (sse:subscribe (topic mode)
                   :env env
                   :compression nil
                   ;; A comment, so that the browser sees the stream open at once.
                   :initial-events (list (sse:format-comment "connected")))))

(defun wrap-live-reload (app)
  "Serve the stream at *PATH* to a browser on this machine when :server/debugp
is true, read for each request. Everything else goes to APP."
  (lambda (env)
    (if (and (eq (getf env :request-method) :get)
             (equal (getf env :path-info) *path*)
             (debugp)
             (client-address:local-request-p env))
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
