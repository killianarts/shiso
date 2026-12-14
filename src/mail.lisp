(defpackage #:shiso/mail
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:email #:almighty-email)
                    (#:smtp #:almighty-smtp)
                    (#:errors #:shiso/errors))
  (:export
   ;; Sending
   #:make-email
   #:send-email
   #:send-mail
   #:add-attachment
   #:add-inline
   ;; Backends
   #:mail-backend
   #:smtp-mail-backend
   #:console-mail-backend
   #:file-mail-backend
   #:memory-mail-backend
   #:send-messages
   #:*mail-backend*
   #:current-mail-backend
   #:register-mail-backend
   ;; For Shiso's other parts: the outbox queue and the request transaction
   #:written-message
   #:open-smtp-connection
   #:call-with-mail-after-commit
   ;; The outbox, for tests
   #:outbox
   #:clear-outbox
   ;; Conditions
   #:mail-error
   #:mail-error-cause
   #:mail-invalid
   #:mail-not-sent))

(in-package #:shiso/mail)

;;;; Email: build a message with MAKE-EMAIL, send it with SEND-EMAIL, or do
;;;; both with SEND-MAIL. A backend decides where it goes: an SMTP server in
;;;; production, the console in development, an outbox in memory in tests.
;;;;
;;;; Messages are built by almighty-email and carried by almighty-smtp. A
;;;; Shiso user sees Shiso's names: these functions, the :email/ settings,
;;;; and MAIL-ERROR.

;;; Settings

(settei:define-setting :email/backend settei:choice-setting
  "Where email goes. QUEUE saves it in :email/queue-database, and a thread
sends it to the SMTP server :email/host names, trying again when sending
fails. SMTP sends it at once, while the caller waits. CONSOLE prints it,
FILE writes each message to :email/file-path, and MEMORY keeps it in the
outbox, for tests. In production QUEUE, in tests MEMORY, otherwise CONSOLE."
  :options '(:queue :smtp :console :file :memory)
  :default (settei:per-environment :production :queue :test :memory :otherwise :console))

(settei:define-setting :email/host settei:string-setting
  "The SMTP server to send email through, such as smtp.example.com.")

(settei:define-setting :email/security settei:choice-setting
  "How the connection to the SMTP server is encrypted. STARTTLS starts
plain and switches to TLS; TLS uses it from the start; NONE never does, for
a relay on this machine only."
  :options '(:starttls :tls :none)
  :default :starttls)

(settei:define-setting :email/port settei:integer-setting
  "The SMTP server's port. By default, 587 for STARTTLS, 465 for TLS and 25
for NONE."
  :minimum 1 :maximum 65535
  :default (lambda (configuration)
             (ecase (settei:setting :email/security configuration)
               (:starttls 587)
               (:tls 465)
               (:none 25))))

(settei:define-setting :email/user settei:string-setting
  "The user name to log in to the SMTP server with. Without one, Shiso
doesn't log in.")

(settei:define-setting :email/password settei:string-setting
  "The password to log in to the SMTP server with."
  :secret t)

(settei:define-setting :email/default-from settei:string-setting
  "The From address for email that doesn't name its own, such as
\"Example <noreply@example.com>\"."
  :validator (lambda (address configuration)
               (declare (ignore configuration))
               (handler-case (progn (email:parse-address address) nil)
                 (email:email-error (condition)
                   (email:address-invalid-reason condition)))))

(settei:define-setting :email/timeout settei:integer-setting
  "Seconds to wait for the SMTP server to connect, and then for each of its
replies. Sending takes several replies, so a request that sends email can
wait several times this long."
  :minimum 1
  :default 20)

(settei:define-setting :email/verify-certificate settei:boolean-setting
  "Whether to check the SMTP server's TLS certificate, and that it names
:email/host. Turn it off only for a test server."
  :default t)

(settei:define-setting :email/ca-file settei:pathname-setting
  "A PEM file of certificates to trust in place of the system's, for an
SMTP server with a private certificate authority.")

(settei:define-setting :email/allow-insecure-auth settei:boolean-setting
  "Whether to log in to the SMTP server without TLS. Turn it on only for a
relay on this machine, with :email/security NONE."
  :default nil)

(settei:define-setting :email/file-path settei:pathname-setting
  "The directory the FILE backend writes messages to, relative to the
directory the server runs in unless absolute."
  :default #p"tmp/email/")

;;; Conditions

(define-condition mail-error (error)
  ((cause :initarg :cause :initform nil :reader mail-error-cause))
  (:report (lambda (condition stream)
             (format stream "~a" (or (mail-error-cause condition) "Email failed."))))
  (:documentation "Email failed. MAIL-ERROR-CAUSE holds the reason."))

(define-condition mail-invalid (mail-error) ()
  (:report (lambda (condition stream)
             (format stream "This email can't be sent: ~a" (mail-error-cause condition))))
  (:documentation "The message can't be built or written: an invalid address,
a line break in a header, or no From address."))

(define-condition mail-not-sent (mail-error) ()
  (:report (lambda (condition stream)
             (format stream "Email was not sent: ~a" (mail-error-cause condition))))
  (:documentation "The message was fine, and delivering it failed: the SMTP
server refused it or couldn't be reached, or the file couldn't be written."))

(defmacro with-mail-errors (&body body)
  "Run BODY, signalling the library's errors as Shiso's. The handlers don't
unwind, so the debugger shows where the error happened."
  `(handler-bind ((email:email-error
                    (lambda (condition) (error 'mail-invalid :cause condition)))
                  (smtp:smtp-error
                    (lambda (condition) (error 'mail-not-sent :cause condition))))
     ,@body))

;;; Building messages

(defun default-from ()
  (or (settei:setting :email/default-from)
      (error 'mail-invalid
             :cause "it has no From address, and :email/default-from is not set")))

(defun make-email (&key from to cc bcc reply-to subject text html headers attachments)
  "A message, ready for SEND-EMAIL. FROM defaults to :email/default-from.

TO, CC, BCC and REPLY-TO are each an address, a string of addresses
separated by commas, or a list. An address is a string such as
\"Yamada Taro <taro@example.jp>\". BCC addresses get the message, and no
header names them.

Give TEXT, HTML, or both. HEADERS adds headers, as a list of (name . value).
ATTACHMENTS is a list of pathnames to attach."
  (with-mail-errors
    (let ((message (email:make-message :from (or from (default-from))
                                       :to to :cc cc :bcc bcc :reply-to reply-to
                                       :subject subject :text text :html html
                                       :headers headers)))
      (dolist (pathname attachments)
        (email:add-attachment message (pathname pathname)))
      message)))

(defun add-attachment (message data &key filename content-type)
  "Attach DATA to MESSAGE: an octet vector, a string or a pathname. Return
the attachment."
  (with-mail-errors
    (email:add-attachment message data :filename filename :content-type content-type)))

(defun add-inline (message data &key filename content-type)
  "Add DATA, such as an image, for MESSAGE's HTML to show. Return its
Content-ID: write <img src=\"cid:ID\"> in the HTML to show it."
  (with-mail-errors
    (email:add-inline message data :filename filename :content-type content-type)))

;;; Writing messages

(defun needs-smtputf8-p (message)
  "Whether an address in MESSAGE has a local part that isn't ASCII. Only
SMTPUTF8 can carry it."
  (some (lambda (address) (not (email:ascii-p (email:address-local-part address))))
        (remove nil (list* (email:message-from message)
                           (append (email:message-to message) (email:message-cc message)
                                   (email:message-bcc message)
                                   (email:message-reply-to message))))))

(defun message-policy (message)
  "The policy to write MESSAGE with: ASCII headers, unless an address needs
SMTPUTF8."
  (if (needs-smtputf8-p message) email:*smtputf8-policy* email:*smtp-policy*))

(defun written-message (message)
  "MESSAGE written as the SMTP backend would send it, with its envelope.
Every backend calls this, so an error in a message shows in development as
it would in production."
  (let ((policy (message-policy message)))
    (with-mail-errors
      (values (email:message-octets message :policy policy)
              (email:envelope-sender message policy)
              (email:envelope-recipients message policy)
              (eq policy email:*smtputf8-policy*)))))

;;; Backends

(defclass mail-backend () ()
  (:documentation "Where email goes. Subclass it, and define SEND-MESSAGES,
to send email another way, such as through a provider's HTTP API."))

(defgeneric send-messages (backend messages)
  (:documentation "Send MESSAGES, a list, through BACKEND. Return how many
were sent, and the recipients refused, as a list of (address . reason)."))

(defvar *mail-backend* nil
  "A backend to use in place of the one :email/backend names. Bind it to a
backend of your own, or to a MEMORY-MAIL-BACKEND in a test.")

;;; SMTP

(defclass smtp-mail-backend (mail-backend) ()
  (:documentation "Sends email to the SMTP server the :email/ settings name,
over one connection for each call."))

(defun open-smtp-connection ()
  (let ((host (or (settei:setting :email/host)
                  (error 'mail-not-sent
                         :cause "email goes over SMTP, and :email/host is not set")))
        (user (settei:setting :email/user))
        (timeout (settei:setting :email/timeout)))
    (smtp:open-connection host
                          :port (settei:setting :email/port)
                          :security (settei:setting :email/security)
                          :credentials (and user (list user (or (settei:setting :email/password) "")))
                          :verify (settei:setting :email/verify-certificate)
                          :ca-file (settei:setting :email/ca-file)
                          :allow-insecure-auth (settei:setting :email/allow-insecure-auth)
                          :connect-timeout timeout
                          :timeout timeout
                          :data-timeout timeout)))

(defmethod send-messages ((backend smtp-mail-backend) messages)
  (let ((written (mapcar (lambda (message) (multiple-value-list (written-message message)))
                         messages))
        (sent 0)
        (refused '()))
    (with-mail-errors
      (let ((connection (open-smtp-connection)))
        (unwind-protect
             (loop for (octets from recipients utf-8-p) in written
                   do (let ((rejected (smtp:send-message connection from recipients octets
                                                         :smtputf8 utf-8-p)))
                        (incf sent)
                        (loop for (address . reply) in rejected
                              do (push (cons address (princ-to-string reply)) refused))))
          (smtp:close-connection connection))))
    (values sent (nreverse refused))))

;;; Console

(defclass console-mail-backend (mail-backend)
  ((stream :initarg :stream :initform nil :reader backend-stream
           :documentation "Where messages are written. NIL means *STANDARD-OUTPUT*."))
  (:documentation "Prints each message, with LF line endings, for
development."))

(defmethod send-messages ((backend console-mail-backend) messages)
  (let ((stream (or (backend-stream backend) *standard-output*)))
    (dolist (message messages)
      (written-message message)
      (format stream "~&---------- Email (not sent) ----------~%")
      (with-mail-errors
        (email:write-message message stream :policy email:*display-policy*))
      (format stream "~&--------------------------------------~%")
      (force-output stream))
    (values (length messages) '())))

;;; File

(defclass file-mail-backend (mail-backend)
  ((directory :initarg :directory :initform nil :reader backend-directory
              :documentation "NIL means :email/file-path."))
  (:documentation "Writes each message to its own .eml file, which mail
programs can open."))

(defun message-filename (directory)
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (get-universal-time) 0)
    (merge-pathnames (format nil "~4,'0d~2,'0d~2,'0d-~2,'0d~2,'0d~2,'0d-~a.eml"
                             year month day hour minute second (email:random-token 4))
                     directory)))

(defmethod send-messages ((backend file-mail-backend) messages)
  (let ((directory (uiop:ensure-directory-pathname
                    (or (backend-directory backend) (settei:setting :email/file-path)))))
    (dolist (message messages)
      (let ((octets (written-message message))
            (path (message-filename directory)))
        (handler-bind ((file-error
                         (lambda (condition) (error 'mail-not-sent :cause condition))))
          (ensure-directories-exist path)
          (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                    :if-exists :error)
            (write-sequence octets out)))))
    (values (length messages) '())))

;;; Memory

(defvar *outbox* '()
  "The messages the MEMORY backend has sent, newest first.")

(defvar *outbox-lock* (bt2:make-lock :name "Shiso outbox"))

(defclass memory-mail-backend (mail-backend) ()
  (:documentation "Keeps each message in the outbox, for tests to read with
OUTBOX."))

(defmethod send-messages ((backend memory-mail-backend) messages)
  (dolist (message messages)
    (written-message message)
    (bt2:with-lock-held (*outbox-lock*)
      (push message *outbox*)))
  (values (length messages) '()))

(defun outbox ()
  "The messages the MEMORY backend has sent, oldest first."
  (bt2:with-lock-held (*outbox-lock*)
    (reverse *outbox*)))

(defun clear-outbox ()
  "Empty the outbox."
  (bt2:with-lock-held (*outbox-lock*)
    (setf *outbox* '()))
  nil)

;;; Sending

(defvar *backend-classes* '((:smtp . smtp-mail-backend)
                             (:console . console-mail-backend)
                             (:file . file-mail-backend)
                             (:memory . memory-mail-backend))
  "Each :email/backend value, and the class of its backend.")

(defun register-mail-backend (name class-name)
  "Make NAME, a value of :email/backend, mean a backend of CLASS-NAME."
  (let ((entry (assoc name *backend-classes*)))
    (if entry
        (setf (cdr entry) class-name)
        (push (cons name class-name) *backend-classes*)))
  name)

(defun current-mail-backend ()
  "*MAIL-BACKEND* if set; otherwise the backend :email/backend names."
  (or *mail-backend*
      (let ((name (settei:setting :email/backend)))
        (make-instance (or (cdr (assoc name *backend-classes*))
                           (error "No email backend is registered for ~s." name))))))

(defun log-refused (refused)
  (when refused
    (errors::write-log
     (format nil "~&[~a] EMAIL The SMTP server refused ~d recipient~:p:~{ ~a~^,~}~%"
             (errors::log-timestamp) (length refused) (mapcar #'car refused)))))

(defun call-with-mail-failures (fail-silently function)
  "Call FUNCTION. If FAIL-SILENTLY is true, a MAIL-ERROR is logged, and the
result is 0 messages sent. Otherwise the error goes on, without unwinding."
  (block sending
    (handler-bind ((mail-error
                     (lambda (condition)
                       (when fail-silently
                         (errors::write-log (format nil "~&[~a] EMAIL ~a~%"
                                                    (errors::log-timestamp) condition))
                         (return-from sending (values 0 '()))))))
      (funcall function))))

(defun deliver (backend messages)
  (multiple-value-bind (sent refused) (send-messages backend messages)
    (log-refused refused)
    (values sent refused)))

;;; After the request's transaction

(defvar *deferred-mail* nil
  "Inside CALL-WITH-MAIL-AFTER-COMMIT, the email to send once the transaction
commits, as (backend . messages) entries.")

(defun call-with-mail-after-commit (function)
  "Call FUNCTION, which runs a database transaction. Email it sends is
checked at once, and sent only if FUNCTION returns: when the transaction
commits. If FUNCTION exits otherwise, the email is dropped with the changes.
Shiso wraps each request that writes in this."
  (if *deferred-mail*
      (funcall function)
      (let ((deferred (make-array 0 :adjustable t :fill-pointer t)))
        (multiple-value-prog1 (let ((*deferred-mail* deferred))
                                (funcall function))
          ;; The changes are saved: an error now can't undo them, so it is
          ;; logged rather than signalled.
          (loop for (backend . messages) across deferred
                do (handler-case (deliver backend messages)
                     (mail-error (condition)
                       (errors::write-log
                        (format nil "~&[~a] EMAIL after the request's changes were saved: ~a~%"
                                (errors::log-timestamp) condition)))))))))

(defun send-email (messages &key fail-silently)
  "Send MESSAGES, one message from MAKE-EMAIL or a list of them, through the
current backend. Over SMTP, they share one connection.

Return how many messages were sent, or queued, and the recipients the server
refused, as a list of (address . reason). Signal MAIL-ERROR if sending fails,
unless FAIL-SILENTLY is true: then log the error and return 0.

In a request that writes to the database, the messages are checked now, and
sent once the request's changes are saved. If the request fails, they aren't
sent. The second value is then always empty."
  (let ((messages (if (listp messages) messages (list messages))))
    (call-with-mail-failures
     fail-silently
     (lambda ()
       (let ((backend (current-mail-backend)))
         (cond (*deferred-mail*
                (mapc #'written-message messages)
                (vector-push-extend (cons backend messages) *deferred-mail*)
                (values (length messages) '()))
               (t
                (deliver backend messages))))))))

(defun send-mail (&rest arguments &key fail-silently &allow-other-keys)
  "Build a message from ARGUMENTS, as MAKE-EMAIL does, and send it. Return 1
when it was sent, or queued. FAIL-SILENTLY is as for SEND-EMAIL, and also covers a
message that can't be built."
  (call-with-mail-failures
   fail-silently
   (lambda ()
     (send-email (apply #'make-email (loop for (key value) on arguments by #'cddr
                                           unless (eq key :fail-silently)
                                             append (list key value)))))))
