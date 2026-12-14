(defpackage #:shiso/management
  (:use #:cl)
  (:local-nicknames (#:clingon  #:clingon)
                    (#:auth     #:shiso/auth)
                    (#:settei   #:almighty-settei)
                    (#:database #:shiso/database)
                    (#:static   #:shiso/static)
                    (#:mail-queue #:shiso/mail-queue))
  (:export
   #:register-command
   #:run-cli
   #:*commands*))
(in-package #:shiso/management)

;;;; Management commands for application binaries.
;;;;
;;;; The standalone `shiso' scaffolder (shiso/cli) can't host commands like
;;;; `createsuperuser': those need the *application's* database configuration
;;;; and tables, which only exist inside the app's image. So — as with
;;;; Django's `manage.py' vs `django-admin' — the framework owns the commands
;;;; and their logic, but they're dispatched through the app binary, whose
;;;; `main' delegates to `run-cli'.
;;;;
;;;; `run-cli' builds a clingon command tree from the registry: each
;;;; registered command becomes a subcommand, and a bare invocation falls
;;;; through to the app's server entry point.

(defstruct (mcommand (:constructor %make-mcommand))
  "A registered management command. HANDLER is a function of one argument,
the clingon command object, from which positional arguments
(`clingon:command-arguments') and options (`clingon:getopt') are read."
  name description usage handler options (needs-db t))

(defvar *commands* (make-hash-table :test 'equal)
  "Registry of management commands, keyed by name string. Built-ins are
registered at load time; applications add their own via `register-command'.")

(defun register-command (name handler &key description usage options (needs-db t))
  "Register a management command named NAME (a string), dispatched by
`run-cli'. HANDLER receives the clingon command object. OPTIONS is a list of
clingon options for the subcommand. When NEEDS-DB is true (the default), the
`:setup-db' thunk passed to `run-cli' runs before HANDLER — so commands that
touch the database don't each have to connect. Re-registering a name replaces
the previous definition. Returns NAME."
  (check-type name string)
  (setf (gethash name *commands*)
        (%make-mcommand :name name
                        :handler handler
                        :description (or description "")
                        :usage (or usage "")
                        :options options
                        :needs-db needs-db))
  name)

(defun %clingon-subcommand (mcmd setup-db)
  "Build a clingon command from a registered MCOMMAND, wrapping its handler
so the SETUP-DB thunk runs first when the command needs the database."
  (let ((handler (mcommand-handler mcmd))
        (needs-db (mcommand-needs-db mcmd)))
    (clingon:make-command
     :name (mcommand-name mcmd)
     :description (mcommand-description mcmd)
     :usage (mcommand-usage mcmd)
     :options (mcommand-options mcmd)
     :handler (lambda (cmd)
                (when (and needs-db setup-db)
                  (funcall setup-db))
                (funcall handler cmd)))))

(defun %subcommands (setup-db)
  (let (acc)
    (maphash (lambda (name mcmd)
               (declare (ignore name))
               (push (%clingon-subcommand mcmd setup-db) acc))
             *commands*)
    acc))

(defun run-cli (args &key (setup-db #'database:setup-database) serve
                          (program "app") (version "0.1")
                          (description "Application server and management commands."))
  "Entry point for an application binary's `main'.

ARGS is the program's argument list, e.g. `(uiop:command-line-arguments)'.
A recognized management subcommand runs — after SETUP-DB if it needs the DB —
and the process exits (clingon handles exit codes, `--help' and `--version').
A bare or unrecognized invocation calls SERVE, the app's server entry point;
SERVE is expected to block, so it never returns.

The settings are loaded first: every command, and the server, read them.
SETUP-DB defaults to Shiso's (`shiso:setup-database'), which connects from
the :database/ settings; SERVE is the app's. Built-in commands (e.g.
`createsuperuser', `settings') and any the app registered via
`register-command' are all available."
  (unless (settei:settings-loaded-p)
    (handler-case (settei:load-settings)
      (settei:settings-invalid (condition)
        (format *error-output* "~&~A~%" condition)
        (uiop:quit 1))))
  (let ((top (clingon:make-command
              :name program
              :version version
              :description description
              ;; Bare invocation (no subcommand) → run the server.
              :handler (lambda (cmd)
                         (declare (ignore cmd))
                         (funcall serve))
              :sub-commands (%subcommands setup-db))))
    (clingon:run top args)))

;;; Built-in commands ---------------------------------------------------------

(register-command
 "createsuperuser"
 (lambda (cmd)
   (handler-case
       (auth:create-superuser :email (first (clingon:command-arguments cmd)))
     (auth:superuser-error (e)
       (format *error-output* "~&~A~%" e)
       (uiop:quit 1))))
 :description "Create or promote a staff (admin) user."
 :usage "[EMAIL]")

(register-command
 "settings"
 (lambda (cmd)
   (settei:print-settings :changed (clingon:getopt cmd :changed)))
 :description "List the settings: each one's value, where it came from, its environment variables and what it does."
 :options (list (clingon:make-option :flag
                                     :description "only the settings not at their defaults"
                                     :long-name "changed"
                                     :key :changed))
 :needs-db nil)

(defun quit-on-error (thunk)
  "Call THUNK. On an error, print it and exit with status 1."
  (handler-case (funcall thunk)
    (error (e)
      (format *error-output* "~&~A~%" e)
      (uiop:quit 1))))

;; :needs-db nil: MIGRATE connects for itself. SETUP-DATABASE would also run
;; the application's :after-database, which may read a table that the
;; migration has yet to change.
(register-command
 "migrate"
 (lambda (cmd)
   (let ((models (clingon:command-arguments cmd)))
     (quit-on-error
      (lambda ()
        (if (clingon:getopt cmd :dry-run)
            (apply #'database:show-migrations models)
            (apply #'database:migrate models))))))
 :description "Change the database's tables to match the models: all of them, or the ones named."
 :usage "[MODEL]..."
 :options (list (clingon:make-option :flag
                                     :description "print the SQL without running it"
                                     :long-name "dry-run"
                                     :key :dry-run))
 :needs-db nil)

(register-command
 "collect-static"
 (lambda (cmd)
   (let ((target (clingon:getopt cmd :target)))
     (quit-on-error
      (lambda ()
        (apply #'static:collect-static
               :hash (clingon:getopt cmd :hash)
               (and target
                    (list :target (merge-pathnames (uiop:ensure-directory-pathname target)
                                                   (uiop:getcwd)))))))))
 :description "Copy each module's static files into one directory, for a web server to serve."
 :options (list (clingon:make-option :flag
                                     :description "also write content-hashed copies and staticfiles.json, for CACHED-STATIC"
                                     :long-name "hash"
                                     :key :hash)
                (clingon:make-option :string
                                     :description "the directory to copy into (default: static/)"
                                     :long-name "target"
                                     :key :target))
 :needs-db nil)

(defun print-mail-queue ()
  "Print how many messages the email queue holds in each state, and the ones
it gave up on."
  (destructuring-bind (&key pending sending sent failed) (mail-queue:mail-queue-counts)
    (format t "~&Pending: ~d~%Sending: ~d~%Sent:    ~d~%Failed:  ~d~%" pending sending sent failed))
  (dolist (message (mail-queue:failed-mail))
    (destructuring-bind (&key id created-at recipients attempts error) message
      (multiple-value-bind (second minute hour day month year) (decode-universal-time created-at 0)
        (format t "~%~d  ~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0dZ  to~{ ~a~^,~}  (~d tr~:@p)~%    ~a~%"
                id year month day hour minute second recipients attempts error)))))

;; :needs-db nil: the queue has a database of its own.
(register-command
 "email-queue"
 (lambda (cmd)
   (quit-on-error
    (lambda ()
      (let ((retry (clingon:getopt cmd :retry-failed))
            (send (clingon:getopt cmd :send)))
        (when retry
          (format t "~&Queued ~d failed message~:p again.~%" (mail-queue:retry-failed-mail)))
        (when send
          (format t "~&Sent ~d message~:p.~%" (mail-queue:send-queued-mail)))
        (print-mail-queue)))))
 :description "Show the email queue: how many messages wait, were sent or failed, and why each failed one did."
 :options (list (clingon:make-option :flag
                                     :description "queue the failed messages again"
                                     :long-name "retry-failed"
                                     :key :retry-failed)
                (clingon:make-option :flag
                                     :description "send the messages that are due now, without waiting for the server"
                                     :long-name "send"
                                     :key :send))
 :needs-db nil)
