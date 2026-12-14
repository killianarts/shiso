(defpackage #:shiso/t/database
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:management #:shiso/management)))

(in-package #:shiso/t/database)

;;; Helpers -------------------------------------------------------------------

(defmacro with-test-database (&body body)
  "Run BODY connected to a new in-memory database, as MIGRATE connects: from
the test settings. The output MIGRATE prints is discarded."
  `(shiso/t/settings::with-environment ("SHISO_ENV" "test")
     (let ((mito:*connection* nil)
           (shiso/database::*connected-to* nil)
           (mito:*mito-logger-stream* nil)
           (*standard-output* (make-broadcast-stream)))
       (unwind-protect (progn ,@body)
         (when mito:*connection*
           (dbi:disconnect mito:*connection*))))))

(defmacro with-scratch-model ((name) &body body)
  "Run BODY, then remove the model NAME from the registry, so that tests
which make every model's table don't see it."
  `(unwind-protect (progn ,@body)
     (remhash ',name shiso/models/registry:*model-registry*)
     (remhash (symbol-name ',name) shiso/models/registry::*model-name-index*)))

(defun define-note (&rest extra-slots)
  "Define the model MIG-NOTE with a title and EXTRA-SLOTS."
  (eval `(shiso:define-model mig-note
           ((title :col-type :text)
            ,@extra-slots))))

(defun column-names (table)
  (mapcar (lambda (row) (getf row :name))
          (mito:retrieve-by-sql (format nil "SELECT name FROM pragma_table_info('~A')" table))))

;;; migrate and show-migrations ----------------------------------------------

(define-test migrate-makes-a-missing-table ()
  (with-scratch-model (mig-note)
    (with-test-database
      (define-note)
      (assert-equal '(mig-note) (shiso:migrate 'mig-note))
      (assert-true (member "title" (column-names "mig_note") :test #'string=))
      ;; The session table is made too.
      (assert-true (column-names "shiso_session")))))

(define-test migrate-adds-a-column-and-keeps-the-rows ()
  (with-scratch-model (mig-note)
    (with-test-database
      (define-note)
      (shiso:migrate 'mig-note)
      (mito:create-dao 'mig-note :title "kept")
      (define-note '(body :col-type (or :text :null)))
      ;; SHOW-MIGRATIONS gives the SQL and changes nothing.
      (let ((pending (shiso:show-migrations 'mig-note)))
        (assert-true (assoc 'mig-note pending))
        (assert-true (every #'stringp (cdr (assoc 'mig-note pending))))
        (assert-false (member "body" (column-names "mig_note") :test #'string=)))
      (assert-equal '(mig-note) (shiso:migrate 'mig-note))
      (assert-true (member "body" (column-names "mig_note") :test #'string=))
      (assert-equal '("kept")
                    (mapcar (lambda (row) (getf row :title))
                            (mito:retrieve-by-sql "SELECT title FROM mig_note")))
      ;; Once the table matches, there is nothing to do.
      (assert-false (shiso:migrate 'mig-note))
      (assert-false (shiso:show-migrations 'mig-note)))))

(define-test migrate-names-an-unknown-model ()
  (with-test-database
    (assert-error 'error (shiso:migrate 'no-such-model))
    (assert-error 'error (shiso:show-migrations 'no-such-model))))

;;; Management commands --------------------------------------------------------

(define-test migrate-and-collect-static-are-commands ()
  (dolist (name '("migrate" "collect-static"))
    (let ((command (gethash name management:*commands*)))
      (assert-true command name)
      ;; Neither runs SETUP-DATABASE first: MIGRATE connects for itself,
      ;; and COLLECT-STATIC needs no database.
      (assert-false (management::mcommand-needs-db command) name))))
