(defpackage #:shiso/t/mail-queue
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:mq #:shiso/mail-queue)
                    (#:mail #:shiso/mail)
                    (#:server #:shiso/server)
                    (#:settei #:almighty-settei)
                    (#:fake #:almighty-smtp/t/server)))

(in-package #:shiso/t/mail-queue)

;;; The email queue: messages saved in a database of their own, and sent by
;;; SEND-QUEUED-MAIL, which the queue's thread calls. Each test has its own
;;; database file; the SMTP server is a fake one on this machine.

(defmacro with-queue-database ((&rest settings) &body body)
  "Run BODY with the QUEUE backend and a fresh queue database, and SETTINGS
on top. Logged errors are kept out of the output."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (uiop:ensure-directory-pathname
                        (merge-pathnames (format nil "shiso-queue-~a/" (almighty-email:random-token 4))
                                         (uiop:temporary-directory))))
           (*error-output* (make-broadcast-stream)))
       (unwind-protect
            (shiso:with-settings (:email/backend :queue
                                  :email/queue-database (merge-pathnames "email.db" ,directory)
                                  :email/default-from "Shiso <noreply@example.com>"
                                  :email/host "localhost"
                                  :email/security :none
                                  :email/timeout 5
                                  ,@settings)
              (unwind-protect (progn ,@body)
                (mq:close-mail-queue)))
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun rows ()
  "Each row of the queue, oldest first, as a plist."
  (loop for (id state attempts next recipients error)
          in (mq::with-queue (handle)
               (sqlite:execute-to-list
                handle "SELECT id, state, attempts, next_attempt_at, recipients, last_error
                          FROM shiso_outbox ORDER BY id"))
        collect (list :id id :state state :attempts attempts :next next
                      :recipients recipients :error error)))

(defun sql (statement &rest parameters)
  (mq::with-queue (handle)
    (apply #'sqlite:execute-non-query handle statement parameters)))

(defun with-smtp-server (script client &key (extensions '()))
  "Run SCRIPT as a fake SMTP server offering EXTENSIONS, and CLIENT with
:email/port set to it. Return CLIENT's value and the peer."
  (fake:call-with-fake-server
   (lambda (server)
     (apply #'fake:greet-client server extensions)
     (funcall script server))
   (lambda (port)
     (setf (shiso:setting :email/port) port)
     (funcall client))))

(defun accept (server &rest replies)
  "Accept one message, answering each RCPT TO with the next of REPLIES.
Return the message."
  (fake:expect server "MAIL FROM:")
  (fake:say server "250 ok")
  (dolist (reply (or replies '("250 ok")))
    (fake:expect server "RCPT TO:")
    (fake:say server reply))
  (fake:expect server "DATA")
  (fake:say server "354 go on")
  (prog1 (fake:hear-data server)
    (fake:say server "250 queued")))

(defun refuse-sender (server reply)
  (fake:expect server "MAIL FROM:")
  (fake:say server reply)
  (fake:expect server "RSET")
  (fake:say server "250 reset"))

(defconstant +now+ 1800000000 "A fixed time, in seconds since 1970.")

;;; Queueing

(define-test sending-saves-the-message-and-returns ()
  (with-queue-database ()
    (assert-eql 1 (shiso:send-mail :to "a@example.com" :subject "Hello" :text "Hi."))
    (assert-equal '(:pending 1 :sending 0 :sent 0 :failed 0) (shiso:mail-queue-counts))
    (assert-equal "a@example.com" (getf (first (rows)) :recipients))))

(define-test the-queue-is-its-own-database ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (let ((path (merge-pathnames (shiso:setting :email/queue-database) (uiop:getcwd))))
      (assert-true (probe-file path)))))

(define-test the-queue-outlives-its-connection ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (mq:close-mail-queue)
    (assert-eql 1 (getf (shiso:mail-queue-counts) :pending))))

(define-test bad-messages-are-refused-at-once ()
  (with-queue-database ()
    (assert-error 'shiso:mail-invalid (shiso:send-mail :to "not an address" :text "Hi."))
    (assert-false (rows))))

;;; Sending

(define-test sending-delivers-what-is-due ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :subject "Queued" :text "Hi.")
    (shiso:send-mail :to "b@example.com" :subject "Queued too" :text "Hi.")
    (let ((data '()))
      (multiple-value-bind (sent server)
          (with-smtp-server (lambda (server)
                              (push (accept server) data)
                              (push (accept server) data)
                              (fake:drain server))
                            (lambda () (shiso:send-queued-mail)))
        (assert-eql 2 sent)
        (assert-eql 1 (count-if (lambda (line) (search "EHLO" line)) (fake:received server))))
      (assert-true (search "Subject: Queued" (second data)))
      (assert-equal '(:pending 0 :sending 0 :sent 2 :failed 0) (shiso:mail-queue-counts)))))

(define-test a-temporary-failure-waits-and-tries-again ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (with-smtp-server (lambda (server) (refuse-sender server "451 try later") (fake:drain server))
                      (lambda () (assert-eql 0 (shiso:send-queued-mail :now +now+))))
    (let ((row (first (rows))))
      (assert-equal "pending" (getf row :state))
      (assert-eql 1 (getf row :attempts))
      (assert-eql (+ +now+ 60) (getf row :next))
      (assert-true (search "451" (getf row :error))))
    ;; Not due yet: nothing is claimed, and no connection is made.
    (assert-eql 0 (shiso:send-queued-mail :now (+ +now+ 59)))
    (with-smtp-server (lambda (server) (accept server) (fake:drain server))
                      (lambda () (assert-eql 1 (shiso:send-queued-mail :now (+ +now+ 60)))))
    (assert-equal "sent" (getf (first (rows)) :state))))

(define-test the-wait-doubles ()
  (assert-equal '(60 120 240 480) (mapcar #'mq::retry-delay '(1 2 3 4)))
  (assert-eql (* 6 60 60) (mq::retry-delay 20)))

(define-test a-permanent-failure-gives-up ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (with-smtp-server (lambda (server) (refuse-sender server "550 not you") (fake:drain server))
                      (lambda () (shiso:send-queued-mail)))
    (assert-equal "failed" (getf (first (rows)) :state))
    (let ((failed (first (shiso:failed-mail))))
      (assert-equal '("a@example.com") (getf failed :recipients))
      (assert-true (search "550" (getf failed :error))))))

(define-test giving-up-after-the-last-attempt ()
  (with-queue-database (:email/max-attempts 2)
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (dotimes (i 2)
      (with-smtp-server (lambda (server) (refuse-sender server "451 try later") (fake:drain server))
                        (lambda () (shiso:send-queued-mail :now (+ +now+ (* i 3600))))))
    (assert-equal "failed" (getf (first (rows)) :state))
    (assert-eql 2 (getf (first (rows)) :attempts))))

(define-test an-unreachable-server-is-tried-again ()
  (with-queue-database (:email/host "127.0.0.1" :email/port 1)
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (shiso:send-mail :to "b@example.com" :text "Hi.")
    (assert-eql 0 (shiso:send-queued-mail :now +now+))
    (assert-equal '(("pending" 1) ("pending" 1))
                  (mapcar (lambda (row) (list (getf row :state) (getf row :attempts))) (rows)))))

(define-test no-host-is-tried-again ()
  ;; A missing setting can be fixed: the message waits for it.
  (with-queue-database (:email/host nil)
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (shiso:send-queued-mail)
    (assert-true (search ":email/host" (getf (first (rows)) :error)))
    (assert-equal "pending" (getf (first (rows)) :state))))

(define-test a-lost-connection-puts-the-rest-back ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "1")
    (shiso:send-mail :to "b@example.com" :text "2")
    (shiso:send-mail :to "c@example.com" :text "3")
    ;; The server takes the first message, then hangs up.
    (with-smtp-server (lambda (server) (accept server) (fake:expect server "MAIL FROM:"))
                      (lambda () (assert-eql 1 (shiso:send-queued-mail :now +now+))))
    (assert-equal '(("sent" 1) ("pending" 1) ("pending" 0))
                  (mapcar (lambda (row) (list (getf row :state) (getf row :attempts))) (rows)))))

(define-test recipients-refused-for-now-are-queued-again ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com, b@example.com" :text "Hi.")
    (with-smtp-server (lambda (server) (accept server "250 ok" "450 mailbox busy") (fake:drain server))
                      (lambda () (assert-eql 1 (shiso:send-queued-mail :now +now+))))
    (destructuring-bind (first second) (rows)
      (assert-equal "sent" (getf first :state))
      (assert-equal "pending" (getf second :state))
      (assert-equal "b@example.com" (getf second :recipients))
      (assert-eql (+ +now+ 60) (getf second :next)))))

;;; Looking after the queue

(define-test messages-left-sending-are-recovered ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (sql "UPDATE shiso_outbox SET state = 'sending'")
    (assert-eql 1 (mq::recover-claimed-mail))
    (assert-eql 1 (getf (shiso:mail-queue-counts) :pending))))

(define-test failed-messages-can-be-retried ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    (sql "UPDATE shiso_outbox SET state = 'failed', attempts = 10")
    (assert-eql 1 (shiso:retry-failed-mail))
    (assert-equal "pending" (getf (first (rows)) :state))
    (assert-eql 0 (getf (first (rows)) :attempts))
    (assert-eql 0 (shiso:retry-failed-mail))))

(define-test old-sent-messages-are-removed ()
  (with-queue-database (:email/keep-sent-days 7)
    (shiso:send-mail :to "old@example.com" :text "Hi.")
    (shiso:send-mail :to "new@example.com" :text "Hi.")
    (sql "UPDATE shiso_outbox SET state = 'sent', sent_at = ? WHERE recipients = 'old@example.com'"
         (- +now+ (* 8 24 60 60)))
    (sql "UPDATE shiso_outbox SET state = 'sent', sent_at = ? WHERE recipients = 'new@example.com'"
         (- +now+ (* 1 24 60 60)))
    (shiso:send-queued-mail :now +now+)
    (assert-equal '("new@example.com") (mapcar (lambda (row) (getf row :recipients)) (rows)))))

;;; The request's transaction

(defun make-env (method)
  (list :request-method method :request-uri "/" :path-info "/" :script-name ""
        :query-string nil :server-name "localhost" :server-port 5000
        :server-protocol :http/1.1 :url-scheme "http" :remote-addr "127.0.0.1"
        :remote-port 12345 :headers (make-hash-table :test 'equal)
        :raw-body (flex:make-in-memory-input-stream #())))

(defmacro with-request-database (&body body)
  "A database for the request's transaction, apart from the queue's."
  `(let ((saved mito:*connection*))
     (unwind-protect
          (progn
            (setf mito:*connection* (dbi:connect :sqlite3 :database-name ":memory:"))
            ,@body)
       (ignore-errors (dbi:disconnect mito:*connection*))
       (setf mito:*connection* saved))))

(defun post (handler)
  "Run HANDLER as a POST, in the request's transaction. Return its response,
or the error that left it."
  (handler-case (funcall (server::wrap-atomic-requests handler) (make-env :post))
    (error (condition) condition)))

(define-test a-failed-request-sends-no-email ()
  (with-queue-database ()
    (with-request-database
      (assert-typep 'error (post (lambda (env)
                                   (declare (ignore env))
                                   (shiso:send-mail :to "a@example.com" :text "Hi.")
                                   (error "after sending")))))
    (assert-false (rows))))

(define-test a-request-that-succeeds-queues-its-email ()
  (with-queue-database ()
    (with-request-database
      (let ((queued-during nil))
        (post (lambda (env)
                (declare (ignore env))
                (shiso:send-mail :to "a@example.com" :text "Hi.")
                (setf queued-during (length (rows)))
                '(200 () ("ok"))))
        ;; Saved only once the request's changes were.
        (assert-eql 0 queued-during)))
    (assert-eql 1 (length (rows)))))

(define-test a-bad-message-fails-the-request-at-once ()
  (with-queue-database ()
    (with-request-database
      (assert-typep 'shiso:mail-invalid
                    (post (lambda (env)
                            (declare (ignore env))
                            (shiso:send-mail :to "not an address" :text "Hi.")))))))

(define-test other-backends-wait-for-the-transaction-too ()
  (let ((*error-output* (make-broadcast-stream)))
    (shiso:with-settings (:email/backend :memory
                          :email/default-from "Shiso <noreply@example.com>")
      (shiso:clear-outbox)
      (mail:call-with-mail-after-commit
       (lambda () (ignore-errors
                   (mail:call-with-mail-after-commit
                    (lambda () (shiso:send-mail :to "a@example.com" :text "kept"))))))
      (ignore-errors
       (mail:call-with-mail-after-commit
        (lambda ()
          (shiso:send-mail :to "a@example.com" :text "dropped")
          (error "rolled back"))))
      (assert-equal '("kept") (mapcar #'almighty-email:message-text (shiso:outbox)))
      (shiso:clear-outbox))))

;;; The thread

(defmacro with-global-settings (&body body)
  "Run BODY with this thread's settings as the program's, as the queue's
thread reads them."
  (let ((saved (gensym)))
    `(let ((,saved (sb-ext:symbol-global-value 'settei::*configuration*)))
       (unwind-protect
            (progn
              (setf (sb-ext:symbol-global-value 'settei::*configuration*) settei::*configuration*)
              ,@body)
         (setf (sb-ext:symbol-global-value 'settei::*configuration*) ,saved)))))

(define-test the-thread-sends-queued-email ()
  (with-queue-database ()
    (with-smtp-server
        (lambda (server) (accept server) (fake:drain server))
      (lambda ()
        (with-global-settings
          (unwind-protect
               (progn
                 (assert-true (shiso:start-mail-queue))
                 ;; A second start doesn't start a second thread.
                 (let ((thread (car mq::*sender*)))
                   (shiso:start-mail-queue)
                   (assert-eq thread (car mq::*sender*)))
                 (shiso:send-mail :to "a@example.com" :text "Hi.")
                 (loop repeat 100
                       until (eql 1 (getf (shiso:mail-queue-counts) :sent))
                       do (sleep 0.05))
                 (assert-eql 1 (getf (shiso:mail-queue-counts) :sent)))
            (shiso:stop-mail-queue)))
        (assert-false (shiso:mail-queue-running-p))))))

(define-test the-thread-runs-only-for-the-queue ()
  (shiso:with-settings (:email/backend :console)
    (assert-false (shiso:start-mail-queue))))

(define-test stopping-leaves-the-rest-untried ()
  (with-queue-database ()
    (dotimes (i 3) (shiso:send-mail :to "a@example.com" :text "Hi."))
    (with-smtp-server (lambda (server) (accept server) (fake:drain server))
                      (lambda ()
                        (assert-eql 1 (shiso:send-queued-mail
                                       :stop-p (lambda () (plusp (getf (shiso:mail-queue-counts) :sent)))))))
    (assert-equal '(("sent" 1) ("pending" 0) ("pending" 0))
                  (mapcar (lambda (row) (list (getf row :state) (getf row :attempts))) (rows)))))

(define-test a-start-waits-for-a-thread-still-stopping ()
  (with-queue-database ()
    (shiso:send-mail :to "a@example.com" :text "Hi.")
    ;; The old thread is still sending this one; it isn't due again for a day.
    (sql "UPDATE shiso_outbox SET state = 'sending', next_attempt_at = ?" (+ (mq::unix-now) 86400))
    (let ((old (bt2:make-thread (lambda () (sleep 0.3)) :name "old sender")))
      (with-global-settings
        (unwind-protect
             (progn
               (setf mq::*sender* (cons old t))
               (assert-false (shiso:mail-queue-running-p))
               (assert-true (shiso:start-mail-queue))
               ;; Started only once the old thread had ended, and then the
               ;; message it left was put back.
               (assert-false (bt2:thread-alive-p old))
               (assert-false (eq old (car mq::*sender*)))
               (assert-equal "pending" (getf (first (rows)) :state)))
          (shiso:stop-mail-queue))))
    (assert-false mq::*sender*)))

(define-test no-file-until-a-message-is-queued ()
  (with-queue-database ()
    (let ((path (merge-pathnames (shiso:setting :email/queue-database) (uiop:getcwd))))
      (assert-equal '(:pending 0 :sending 0 :sent 0 :failed 0) (shiso:mail-queue-counts))
      (assert-eql 0 (shiso:send-queued-mail))
      (assert-false (shiso:failed-mail))
      (assert-eql 0 (shiso:retry-failed-mail))
      (assert-false (probe-file path))
      (shiso:send-mail :to "a@example.com" :text "Hi.")
      (assert-true (probe-file path)))))

(define-test the-queue-cant-be-the-applications-database ()
  (shiso:with-settings (:database/driver :sqlite3 :database/name "db/site.db")
    (assert-error 'shiso:setting-invalid
                  (setf (shiso:setting :email/queue-database) "db/site.db"))
    (setf (shiso:setting :email/queue-database) "db/email.db")
    (assert-equal "email.db" (file-namestring (shiso:setting :email/queue-database)))))
