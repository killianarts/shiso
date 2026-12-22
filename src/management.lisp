(defpackage #:shiso/management
  (:use #:cl)
  (:local-nicknames (#:clingon  #:clingon)
                    (#:auth     #:shiso/auth)
                    (#:settei   #:almighty-settei)
                    (#:database #:shiso/database)
                    (#:static   #:shiso/static)
                    (#:cdn      #:shiso/cdn)
                    (#:internal #:shiso/internal)
                    (#:mail-queue #:shiso/mail-queue))
  (:export
   #:register-command
   #:define-command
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

(internal:define-registry
  :var *commands*
  :test equal
  :documentation "Registry of management commands, keyed by name string. Built-ins are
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

;;; Defining commands --------------------------------------------------------

(defmacro define-command (name (&key description usage (needs-db t) args options
                                     (error-type ''error))
                          &body body)
  "Define and register the management command NAME, a string or symbol.

DESCRIPTION, USAGE and NEEDS-DB are as for REGISTER-COMMAND. ARGS, a symbol,
is bound in BODY to the list of positional arguments.

Each of OPTIONS is (VAR TYPE DESCRIPTION &key LONG-NAME SHORT-NAME
INITIAL-VALUE KEY), and binds VAR in BODY to the option's value. TYPE is a
clingon option type, such as :FLAG or :STRING. LONG-NAME defaults to VAR's
name in lowercase, and KEY to the keyword of the same name. SHORT-NAME is a
character.

When BODY signals a condition of type ERROR-TYPE (by default ERROR), the
command prints it and exits with status 1. With :ERROR-TYPE NIL, BODY's
conditions are left to the caller.

  (shiso:define-command \"greet\"
      (:description \"Greet someone.\" :needs-db nil
       :options ((name :string \"whom to greet\" :initial-value \"world\")))
    (format t \"Hello, ~a!~%\" name))"
  (let ((command (gensym "COMMAND"))
        (condition (gensym "CONDITION"))
        (error-type (if (and (consp error-type) (eq (first error-type) 'quote))
                        (second error-type)
                        error-type))
        (bindings '())
        (option-forms '()))
    (dolist (option options)
      (destructuring-bind (var type description
                           &key (long-name (string-downcase (symbol-name var)))
                                (short-name nil short-name-p)
                                (initial-value nil initial-value-p)
                                (key (intern (symbol-name var) :keyword)))
          option
        (push `(,var (clingon:getopt ,command ,key)) bindings)
        (push `(clingon:make-option
                ,type
                :description ,description
                :long-name ,long-name
                :key ,key
                ,@(when short-name-p `(:short-name ,short-name))
                ,@(when initial-value-p `(:initial-value ,initial-value)))
              option-forms)))
    (when args
      (push `(,args (clingon:command-arguments ,command)) bindings))
    (let ((run `(let ,(reverse bindings)
                  (declare (ignorable ,@(mapcar #'first (reverse bindings))))
                  ,@body)))
      `(register-command
        ,(if (stringp name) name (string-downcase (symbol-name name)))
        (lambda (,command)
          (declare (ignorable ,command))
          ,(if error-type
               `(handler-case ,run
                  (,error-type (,condition)
                    (format *error-output* "~&~A~%" ,condition)
                    (uiop:quit 1)))
               run))
        :description ,description
        :usage ,usage
        :options (list ,@(reverse option-forms))
        :needs-db ,needs-db))))

;;; Built-in commands ---------------------------------------------------------

(define-command "createsuperuser"
    (:description "Create or promote a staff (admin) user."
     :usage "[EMAIL]"
     :args args
     :error-type auth:superuser-error)
  (auth:create-superuser :email (first args)))

;; Run it daily: a session whose browser never comes back stays until then.
(define-command "clearsessions"
    (:description "Delete the sessions that have expired.")
  (format t "~&Deleted ~d expired session~:p.~%" (auth:clear-expired-sessions)))

(define-command "settings"
    (:description "List the settings: each one's value, where it came from, its environment variables and what it does."
     :options ((changed :flag "only the settings not at their defaults"))
     :needs-db nil
     :error-type nil)
  (settei:print-settings :changed changed))

;; :needs-db nil: MIGRATE connects for itself. SETUP-DATABASE would also run
;; the application's :after-database, which may read a table that the
;; migration has yet to change.
(define-command "migrate"
    (:description "Change the database's tables to match the models: all of them, or the ones named."
     :usage "[MODEL]..."
     :args models
     :options ((dry-run :flag "print the SQL without running it"))
     :needs-db nil)
  (if dry-run
      (apply #'database:show-migrations models)
      (apply #'database:migrate models)))

(define-command "collect-static"
    (:description "Copy each module's static files into one directory, for a web server to serve."
     :options ((hash :flag "also write content-hashed copies and staticfiles.json, for CACHED-STATIC")
               (target :string "the directory to copy into (default: static/)"))
     :needs-db nil)
  (apply #'static:collect-static
         :hash hash
         (and target
              (list :target (merge-pathnames (uiop:ensure-directory-pathname target)
                                             (uiop:getcwd))))))

;; :needs-db nil: it only talks to the CDN. The provider's errors, a refused
;; purge as well as a missing setting, end in status 1.
(define-command "purge-cache"
    (:description "Tell the CDN to forget cached pages: everything, or the pages with a tag or at a URL."
     :options ((everything :flag "purge everything the CDN holds")
               (tag :list "purge the pages with this Cache-Tag; repeat for more" :key :tags)
               (url :list "purge this URL or path, such as /works; repeat for more" :key :urls))
     :needs-db nil)
  (unless (or everything tag url)
    (error "Say what to purge: --everything, --tag or --url."))
  (cdn:purge-cdn :everything everything :tags tag :urls url :wait t)
  (unless (eq (settei:setting :cdn/provider) :none)
    (format t "~&Purged ~:[~{~a~^, ~}~;everything~*~].~%"
            everything
            (append (mapcar (lambda (tag) (format nil "tag ~a" tag)) tag) url))))

(defun print-mail-queue ()
  "Print how many messages the email queue holds in each state, and the ones
it gave up on."
  (destructuring-bind (&key pending sending sent failed) (mail-queue:mail-queue-counts)
    (format t "~&Pending: ~d~%Sending: ~d~%Sent:    ~d~%Failed:  ~d~%" pending sending sent failed))
  (dolist (message (mail-queue:failed-mail))
    (destructuring-bind (&key id created-at recipients attempts error) message
      (format t "~%~d  ~a  to~{ ~a~^,~}  (~d tr~:@p)~%    ~a~%"
              id (internal:format-utc-timestamp created-at) recipients attempts error))))

;; :needs-db nil: the queue has a database of its own.
(define-command "email-queue"
    (:description "Show the email queue: how many messages wait, were sent or failed, and why each failed one did."
     :options ((retry-failed :flag "queue the failed messages again")
               (send :flag "send the messages that are due now, without waiting for the server"))
     :needs-db nil)
  (when retry-failed
    (format t "~&Queued ~d failed message~:p again.~%" (mail-queue:retry-failed-mail)))
  (when send
    (format t "~&Sent ~d message~:p.~%" (mail-queue:send-queued-mail)))
  (print-mail-queue))
