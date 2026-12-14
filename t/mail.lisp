(defpackage #:shiso/t/mail
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:email #:almighty-email)
                    (#:fake #:almighty-smtp/t/server)))

(in-package #:shiso/t/mail)

;;; Email in Shiso: its settings, its four backends, and its conditions. The
;;; SMTP tests send to a fake server on this machine.

(defmacro with-mail ((&rest settings) &body body)
  "Run BODY with the memory backend, an empty outbox, a default From, and
SETTINGS on top. Errors logged while sending are kept out of the output."
  `(let ((*error-output* (make-broadcast-stream)))
     (shiso:with-settings (:email/backend :memory
                           :email/default-from "Shiso <noreply@example.com>"
                           ,@settings)
       (shiso:clear-outbox)
       (unwind-protect (progn ,@body)
         (shiso:clear-outbox)))))

(define-test send-mail-goes-to-the-outbox ()
  (with-mail ()
    (assert-eql 1 (shiso:send-mail :to "taro@example.jp" :subject "Hello" :text "Hi."))
    (let ((message (first (shiso:outbox))))
      (assert-eql 1 (length (shiso:outbox)))
      (assert-equal "Hello" (email:message-subject message))
      (assert-equal "noreply@example.com" (email:envelope-sender message)))))

(define-test from-overrides-the-default ()
  (with-mail ()
    (shiso:send-mail :from "Desk <desk@example.com>" :to "a@example.com" :text "Hi.")
    (assert-equal "desk@example.com" (email:envelope-sender (first (shiso:outbox))))))

(define-test no-from-at-all ()
  (with-mail (:email/default-from nil)
    (let ((condition (handler-case (shiso:send-mail :to "a@example.com" :text "Hi.")
                       (error (condition) condition))))
      (assert-typep 'shiso:mail-invalid condition)
      ;; Shiso's condition, not the library's.
      (assert-equal "SHISO/MAIL" (package-name (symbol-package (type-of condition)))))))

(define-test injection-is-mail-invalid ()
  (with-mail ()
    (assert-error 'shiso:mail-invalid
                  (shiso:send-mail :to "a@example.com"
                                   :subject (format nil "Hi~c~cBcc: evil@x.test" #\Return #\Newline)
                                   :text "Hi."))
    (assert-false (shiso:outbox))))

(define-test errors-show-in-every-backend ()
  ;; An inline image without HTML can't be written. The memory backend says
  ;; so, as SMTP would in production.
  (with-mail ()
    (let ((message (shiso:make-email :to "a@example.com" :text "Hi.")))
      (shiso:add-inline message "x" :filename "x.png")
      (assert-error 'shiso:mail-invalid (shiso:send-email message)))))

(define-test fail-silently ()
  (with-mail (:email/default-from nil)
    (assert-eql 0 (shiso:send-mail :to "a@example.com" :text "Hi." :fail-silently t))
    (assert-false (shiso:outbox))))

(define-test many-messages-at-once ()
  (with-mail ()
    (assert-eql 2 (shiso:send-email (list (shiso:make-email :to "a@example.com" :text "1")
                                          (shiso:make-email :to "b@example.com" :text "2"))))
    (assert-equal '("1" "2") (mapcar #'email:message-text (shiso:outbox)))))

(define-test attachments-by-pathname ()
  (with-mail ()
    (shiso:send-mail :to "a@example.com" :text "Attached."
                     :attachments (list (asdf:system-relative-pathname "shiso" "shiso.asd")))
    (assert-equal '("shiso.asd")
                  (mapcar #'email:attachment-filename
                          (email:message-attachments (first (shiso:outbox)))))))

(define-test the-console-backend-prints ()
  (with-mail (:email/backend :console)
    (let ((printed (with-output-to-string (*standard-output*)
                     (shiso:send-mail :to "a@example.com" :subject "Printed" :text "Hi."))))
      (assert-true (search "Subject: Printed" printed))
      (assert-true (search "(not sent)" printed))
      (assert-false (find #\Return printed)))))

(define-test the-file-backend-writes-eml-files ()
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "shiso-mail-~a/" (email:random-token 4))
                                     (uiop:temporary-directory)))))
    (unwind-protect
         (with-mail (:email/backend :file :email/file-path directory)
           (shiso:send-mail :to "a@example.com" :subject "Filed" :text "Hi.")
           (let ((files (directory (merge-pathnames "*.eml" directory))))
             (assert-eql 1 (length files))
             (assert-true (search "Subject: Filed" (uiop:read-file-string (first files))))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defclass counting-backend (shiso:mail-backend)
  ((sent :initform '() :accessor sent)))

(defmethod shiso:send-messages ((backend counting-backend) messages)
  (setf (sent backend) (append (sent backend) messages))
  (values (length messages) '()))

(define-test a-backend-of-your-own ()
  (let ((backend (make-instance 'counting-backend)))
    (with-mail ()
      (let ((shiso:*mail-backend* backend))
        (shiso:send-mail :to "a@example.com" :text "Hi.")))
    (assert-eql 1 (length (sent backend)))
    (assert-false (shiso:outbox))))

;;; Settings

(define-test the-port-follows-the-security ()
  (with-mail (:email/security :tls)
    (assert-eql 465 (shiso:setting :email/port)))
  (with-mail (:email/security :none)
    (assert-eql 25 (shiso:setting :email/port)))
  (with-mail (:email/security :starttls :email/port 2525)
    (assert-eql 2525 (shiso:setting :email/port))))

(define-test default-from-must-be-an-address ()
  (with-mail ()
    (assert-error 'shiso:setting-invalid
                  (setf (shiso:setting :email/default-from) "not an address"))))

(define-test the-password-is-secret ()
  (assert-true (almighty-settei:setting-secret-p (shiso:find-setting :email/password))))

;;; SMTP, against a fake server

(defun smtp-session (script client &key (extensions '()))
  "Run SCRIPT as a fake SMTP server that offers EXTENSIONS, and CLIENT with
the :email/ settings pointing at it. Return CLIENT's value and the peer."
  (fake:call-with-fake-server
   (lambda (server)
     (apply #'fake:greet-client server extensions)
     (funcall script server)
     (fake:drain server))
   (lambda (port)
     (with-mail (:email/backend :smtp :email/host "localhost" :email/port port
                 :email/security :none :email/timeout 5)
       (handler-case (multiple-value-list (funcall client))
         (error (condition) condition))))))

(defun accept (server &rest replies)
  "Accept one message, answering each RCPT TO with the next of REPLIES."
  (fake:expect server "MAIL FROM:")
  (fake:say server "250 ok")
  (dolist (reply (or replies '("250 ok")))
    (fake:expect server "RCPT TO:")
    (fake:say server reply))
  (fake:expect server "DATA")
  (fake:say server "354 go on")
  (prog1 (fake:hear-data server)
    (fake:say server "250 queued")))

(define-test smtp-sends-over-one-connection ()
  (multiple-value-bind (result server)
      (smtp-session (lambda (server) (accept server) (accept server))
                    (lambda ()
                      (shiso:send-email (list (shiso:make-email :to "a@example.com" :text "1")
                                              (shiso:make-email :to "b@example.com" :text "2")))))
    (assert-equal '(2 ()) result)
    (let ((received (fake:received server)))
      (assert-eql 1 (count-if (lambda (line) (search "EHLO" line)) received))
      (assert-eql 2 (count "DATA" received :test #'string=))
      (assert-true (member "MAIL FROM:<noreply@example.com>" received :test #'string=)))))

(define-test smtp-carries-the-whole-message ()
  (let ((data nil))
    (smtp-session (lambda (server) (setf data (accept server "250 ok" "250 ok")))
                  (lambda () (shiso:send-mail :to "a@example.com" :bcc "hidden@example.com"
                                              :subject "Hello" :text "Hi.")))
    (assert-true (search "Subject: Hello" data))
    (assert-true (search "Hi." data))
    (assert-false (search "hidden@example.com" data))))

(define-test smtp-reports-refused-recipients ()
  (let ((result (smtp-session (lambda (server) (accept server "550 no such user" "250 ok"))
                              (lambda () (shiso:send-mail :to "gone@example.com, b@example.com"
                                                          :text "Hi.")))))
    (assert-eql 1 (first result))
    (assert-equal '("gone@example.com") (mapcar #'car (second result)))))

(define-test smtputf8-when-an-address-needs-it ()
  (multiple-value-bind (result server)
      (smtp-session (lambda (server) (accept server))
                    (lambda () (shiso:send-mail :to "山田@example.jp" :text "Hi."))
                    :extensions '("SMTPUTF8" "8BITMIME"))
    (assert-equal '(1 ()) result)
    (let ((mail-from (find "MAIL FROM:" (fake:received server) :test #'search)))
      (assert-true (search " SMTPUTF8" mail-from)))))

(define-test a-refused-message-is-mail-not-sent ()
  (let ((result (smtp-session (lambda (server)
                                (fake:expect server "MAIL FROM:")
                                (fake:say server "553 not you")
                                (fake:expect server "RSET")
                                (fake:say server "250 reset"))
                              (lambda () (shiso:send-mail :to "a@example.com" :text "Hi.")))))
    (assert-typep 'shiso:mail-not-sent result)
    (assert-typep 'almighty-smtp:sender-refused (shiso:mail-error-cause result))))

(define-test smtp-without-a-host ()
  (with-mail (:email/backend :smtp :email/host nil)
    (let ((condition (handler-case (shiso:send-mail :to "a@example.com" :text "Hi.")
                       (error (condition) condition))))
      (assert-typep 'shiso:mail-not-sent condition)
      (assert-true (search ":email/host" (princ-to-string condition))))))

(define-test smtp-when-nothing-listens ()
  (with-mail (:email/backend :smtp :email/host "127.0.0.1" :email/port 1
              :email/security :none :email/timeout 2)
    (assert-error 'shiso:mail-not-sent (shiso:send-mail :to "a@example.com" :text "Hi."))))

(define-test smtp-when-the-host-doesnt-exist ()
  ;; .invalid never resolves (RFC 2606).
  (with-mail (:email/backend :smtp :email/host "no-such-host.invalid" :email/timeout 5)
    (let ((condition (handler-case (shiso:send-mail :to "a@example.com" :text "Hi.")
                       (error (condition) condition))))
      (assert-typep 'shiso:mail-not-sent condition))
    (assert-eql 0 (shiso:send-mail :to "a@example.com" :text "Hi." :fail-silently t))))

(define-test a-message-without-from-is-mail-invalid ()
  ;; Built with almighty-email directly, so no default From fills it in.
  (with-mail ()
    (assert-error 'shiso:mail-invalid
                  (shiso:send-email (email:make-message :to "a@example.com" :text "Hi.")))))

(define-test errors-are-converted-without-unwinding ()
  ;; A handler outside sees Shiso's condition while almighty-email's frames are
  ;; still on the stack: the REPL debugger opens where the error happened.
  (with-mail ()
    (let ((backtrace
            (block signalled
              (handler-bind ((shiso:mail-invalid
                               (lambda (condition)
                                 (declare (ignore condition))
                                 (return-from signalled
                                   (with-output-to-string (out)
                                     (sb-debug:print-backtrace :stream out))))))
                (shiso:send-mail :to "not an address" :text "Hi.")))))
      (assert-true (search "ALMIGHTY-EMAIL" backtrace)))))
