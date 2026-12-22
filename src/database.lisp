(defpackage #:shiso/database
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:store #:shiso/auth/session-store)
                    (#:models #:shiso/models))
  (:export #:setup-database #:connect-database #:*after-database*
           #:migrate #:show-migrations))

(in-package #:shiso/database)

;;;; The database: Shiso connects to it from the :database/ settings and
;;;; makes the tables Shiso and the application's models need, when the server
;;;; starts. An application has nothing to do, unless it gives a function of
;;;; its own to run after (DEFINE-APPLICATION's :after-database).

(defvar *after-database* nil
  "A function the application gives, called with no arguments once the
database is connected and its tables made: to seed data, say.")

(defvar *connected-to* nil
  "The settings the current connection was made with, so that connecting
again with the same ones does nothing.")

(defun connection-arguments ()
  "MITO:CONNECT-TOPLEVEL's arguments, from the :database/ settings."
  (let ((driver (settei:setting :database/driver)))
    (append (list driver :database-name (settei:setting :database/name))
            (unless (eq driver :sqlite3)
              (loop for (key name) in '((:host :database/host) (:port :database/port)
                                        (:username :database/user)
                                        (:password :database/password))
                    for value = (settei:setting name)
                    when value
                      append (list key value))))))

(defun apply-sqlite-pragmas ()
  "Run the :database/sqlite-pragmas on the current connection."
  (dolist (pragma (settei:setting :database/sqlite-pragmas))
    (mito:execute-sql (format nil "PRAGMA ~A" pragma))))

(defun connect-database ()
  "Connect to the database the settings name, unless already connected to
it. For SQLite, the file's directory is made first, and the connection gets
the :database/sqlite-pragmas."
  (let ((arguments (connection-arguments)))
    (unless (and mito:*connection* (equal arguments *connected-to*))
      (when (eq (first arguments) :sqlite3)
        (ensure-directories-exist (getf (rest arguments) :database-name)))
      (apply #'mito:connect-toplevel arguments)
      (when (eq (first arguments) :sqlite3)
        (apply-sqlite-pragmas))
      (setf *connected-to* arguments))
    mito:*connection*))

(defun make-tables ()
  "Make the tables that aren't there: the session table, and each model's.
A model's table that is there isn't changed."
  (store:ensure-session-table)
  (dolist (name (models:all-models))
    (mito:ensure-table-exists (models:model-class name))))

(defun setup-database ()
  "Connect to the database, and make the tables that aren't there: the
session table, and each model's. A model's table that is there isn't changed,
so a changed model needs a migration. Then call the application's
*AFTER-DATABASE*."
  (connect-database)
  (make-tables)
  (when *after-database*
    (funcall *after-database*))
  mito:*connection*)

;;; Migrations ---------------------------------------------------------------
;;;
;;; Mito compares each model's class with its table in the database, and
;;; writes the SQL that makes the table match. There are no migration files.

(defun migration-models (models)
  "MODELS, after checking that each names a model, or every registered
model, in alphabetical order, when MODELS is empty."
  (if models
      (dolist (name models models)
        (unless (models:model-class name)
          (error "There's no model named ~S to migrate." name)))
      (sort (models:all-models) #'string< :key #'symbol-name)))

(defun pending-statements (class)
  "The SQL statements that make CLASS's table match CLASS: the table's
definition when there's no table, else Mito's migration expressions."
  (if (mito.db:table-exists-p mito:*connection* (mito.class:table-name class))
      (mito:migration-expressions class)
      (mito:table-definition class)))

(defun statement-sql (statement)
  "STATEMENT, an SxQL statement, as SQL text, with any bound values after it."
  (multiple-value-bind (sql binds) (sxql:yield statement)
    (if binds
        (format nil "~A; -- with ~{~S~^, ~}" sql binds)
        (format nil "~A;" sql))))

(defun print-statements (model class statements)
  (format t "~&~(~A~) (table ~A):~%" model (mito.class:table-name class))
  (dolist (statement statements)
    (dolist (line (uiop:split-string (statement-sql statement) :separator '(#\Newline)))
      (format t "  ~A~%" line))))

(defun show-migrations (&rest models)
  "Print the SQL that MIGRATE would run for MODELS, model names such as
'ARTICLE, or for every model when there are none. Changes nothing.
Return an alist of each model that has changes and its SQL statements."
  (connect-database)
  (let ((changes
          (loop for model in (migration-models models)
                for class = (models:model-class model)
                for statements = (pending-statements class)
                when statements
                  do (print-statements model class statements)
                  and collect (cons model (mapcar #'statement-sql statements)))))
    (unless changes
      (format t "~&No migrations to apply.~%"))
    changes))

(defun migrate (&rest models)
  "Change the database's tables to match MODELS, model names such as
'ARTICLE, or every model when there are none. A missing table is made. A
column the model adds is added, and one it no longer has is dropped, with
its data. Each table changes in its own transaction. The session table is
brought up to date too.

Print each statement as it runs, and return the names of the models whose
tables changed. Run SHOW-MIGRATIONS first to see the SQL without running it."
  (connect-database)
  (store:ensure-session-table)
  (let ((changed
          (loop for model in (migration-models models)
                for class = (models:model-class model)
                for statements = (pending-statements class)
                when statements
                  do (print-statements model class statements)
                     (dbi:with-transaction mito:*connection*
                       (mapc #'mito:execute-sql statements))
                  and collect model)))
    (format t "~&~:[No migrations to apply.~;Migrated ~:*~D table~:P.~]~%"
            (and changed (length changed)))
    changed))
