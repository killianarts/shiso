(defpackage #:shiso/t/management
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:management #:shiso/management)
                    (#:settei #:almighty-settei)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/management)

(defvar *seen* nil
  "What the command under test saw.")

(defun run (args &key setup-db)
  "Run ARGS through RUN-CLI. Return the exit statuses asked for, in order, and
what went to *ERROR-OUTPUT*."
  (let ((statuses '())
        (errors (make-string-output-stream)))
    (th:with-stubbed-functions
        ((uiop:quit (lambda (&optional (code 0) finish-output)
                      (declare (ignore finish-output))
                      (push code statuses)
                      nil))
         (settei:settings-loaded-p (lambda (&rest args)
                                     (declare (ignore args))
                                     t)))
      (let ((*error-output* errors))
        (management:run-cli args
                            :setup-db setup-db
                            :serve (lambda () (push :served *seen*)))))
    (values (nreverse statuses) (get-output-stream-string errors))))

(defmacro with-fresh-commands (&body body)
  `(let ((management:*commands* (make-hash-table :test 'equal))
         (*seen* '()))
     ,@body))

(defun define-greet ()
  (eval '(shiso:define-command greet
             (:needs-db nil
              :args names
              :options ((loud-mode :flag "shout")
                        (greeting :string "what to say"
                                  :long-name "say" :short-name #\s
                                  :initial-value "hello")))
           (push (list loud-mode greeting names) *seen*))))

(define-test command-binds-options-and-arguments ()
  (with-fresh-commands
    (define-greet)
    (run '("greet" "--loud-mode" "--say" "hi" "ada" "grace"))
    (run '("greet" "-s" "yo"))
    (run '("greet"))
    (assert-equal '((t "hi" ("ada" "grace"))
                    (nil "yo" ())
                    (nil "hello" ()))
                  (reverse *seen*))))

(define-test command-runs-setup-db-only-when-it-needs-the-database ()
  (with-fresh-commands
    (eval '(shiso:define-command "with-db" () (push :ran *seen*)))
    (eval '(shiso:define-command "without-db" (:needs-db nil) (push :ran *seen*)))
    (flet ((setup () (push :setup *seen*)))
      (run '("with-db") :setup-db #'setup)
      (assert-equal '(:setup :ran) (reverse *seen*))
      (setf *seen* '())
      (run '("without-db") :setup-db #'setup)
      (assert-equal '(:ran) *seen*))))

(define-test defining-a-command-again-replaces-it ()
  (with-fresh-commands
    (eval '(shiso:define-command "twice" (:needs-db nil) (push :old *seen*)))
    (eval '(shiso:define-command "twice" (:needs-db nil) (push :new *seen*)))
    (run '("twice"))
    (assert-equal '(:new) *seen*)
    (assert-eql 1 (hash-table-count management:*commands*))))

(define-test command-error-is-printed-and-exits-1 ()
  (with-fresh-commands
    (eval '(shiso:define-command "boom" (:needs-db nil) (error "it broke")))
    (multiple-value-bind (statuses errors) (run '("boom"))
      (assert-eql 1 (first statuses))
      (assert-true (search "it broke" errors) errors))))

(define-test command-without-error-type-lets-errors-through ()
  (with-fresh-commands
    (eval '(shiso:define-command "raw" (:needs-db nil :error-type nil)
             (error "it broke")))
    (assert-error 'simple-error
                  (funcall (management::mcommand-handler
                            (gethash "raw" management:*commands*))
                           nil))))

;;; The built-in commands, as registered when Shiso loaded.

(defun long-names (command)
  (mapcar #'clingon:option-long-name
          (management::mcommand-options (gethash command management:*commands*))))

(define-test built-in-commands-keep-their-options ()
  (assert-equal '() (long-names "createsuperuser"))
  (assert-equal '("changed") (long-names "settings"))
  (assert-equal '("dry-run") (long-names "migrate"))
  (assert-equal '("hash" "target") (long-names "collect-static"))
  (assert-equal '("retry-failed" "send") (long-names "email-queue")))

(define-test built-in-commands-pass-their-options-on ()
  (let ((*seen* '()))
    (th:with-stubbed-functions
        ((shiso/database:show-migrations
          (lambda (&rest models) (push (cons :show models) *seen*)))
         (shiso/database:migrate
          (lambda (&rest models) (push (cons :migrate models) *seen*)))
         (settei:print-settings
          (lambda (&key changed) (push (list :settings changed) *seen*)))
         (shiso/static:collect-static
          (lambda (&key hash target)
            (push (list :collect hash (and target t)) *seen*))))
      (run '("migrate" "--dry-run" "book"))
      (run '("migrate"))
      (run '("settings" "--changed"))
      (run '("collect-static" "--hash" "--target" "out")))
    (assert-equal '((:show "book") (:migrate) (:settings t) (:collect t t))
                  (reverse *seen*))))

(define-test createsuperuser-reports-its-own-error ()
  (let ((*seen* '()))
    (th:with-stubbed-functions
        ((shiso/auth:create-superuser
          (lambda (&key email)
            (push email *seen*)
            (error 'shiso/auth:superuser-error :message "no such luck"))))
      (multiple-value-bind (statuses errors)
          (run '("createsuperuser" "a@example.com"))
        (assert-eql 1 (first statuses))
        (assert-true (plusp (length errors)))))
    (assert-equal '("a@example.com") *seen*)))
