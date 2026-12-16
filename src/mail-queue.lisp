(defpackage #:shiso/mail-queue
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:smtp #:almighty-smtp)
                    (#:mail #:shiso/mail)
                    (#:internal #:shiso/internal))
  (:export
   #:queued-mail-backend
   #:send-queued-mail
   #:mail-queue-counts
   #:failed-mail
   #:retry-failed-mail
   #:start-mail-queue
   #:stop-mail-queue
   #:mail-queue-running-p
   #:close-mail-queue))

(in-package #:shiso/mail-queue)

;;;; The email queue: the QUEUE backend saves each message in an SQLite
;;;; database of its own, and a thread sends what is due over SMTP. A request
;;;; doesn't wait for the SMTP server, and a message that can't be sent now
;;;; is tried again later, after the program restarts if need be.
;;;;
;;;; The database is apart from the application's: it holds nothing but
;;;; email. Shiso uses cl-sqlite directly, not cl-dbi or Mito, so its
;;;; statements aren't counted among a request's queries.
;;;;
;;;; A row's state is pending (waiting until next_attempt_at), sending
;;;; (claimed by a sender), sent or failed (given up). A message is sent at
;;;; least once: if the program stops while a message is sending, it is sent
;;;; again when the queue starts.

;;; Settings

(defun same-file-p (a b)
  (equal (uiop:native-namestring (merge-pathnames a (uiop:getcwd)))
         (uiop:native-namestring (merge-pathnames b (uiop:getcwd)))))

(settei:define-setting :email/queue-database settei:pathname-setting
  "The SQLite database the QUEUE backend keeps email in, relative to the
directory the server runs in unless absolute. It holds only email: it can't
be the application's database. Shiso makes it when the first message is
queued."
  :validator (lambda (path configuration)
               (let ((database (ignore-errors
                                (and (eq (settei:setting :database/driver configuration) :sqlite3)
                                     (settei:setting :database/name configuration)))))
                 (when (and database
                            (string/= database ":memory:")
                            (same-file-p path database))
                   "is the application's database; the email queue needs a file of its own")))
  :default #p"db/email.db")

(settei:define-setting :email/max-attempts settei:integer-setting
  "How many times to try sending a queued message before giving up. The wait
doubles after each try, from one minute up to six hours: ten tries span
about eight and a half hours."
  :minimum 1
  :default 10)

(settei:define-setting :email/keep-sent-days settei:integer-setting
  "Days to keep sent messages in the queue's database, for you to look
back on. 0 removes them soon after sending."
  :minimum 0
  :default 7)

;;; Time

(defconstant +unix-epoch+ 2208988800
  "The universal time of 1970-01-01T00:00:00Z.")

(defun unix-now ()
  "Seconds since 1970, as the database keeps times: datetime(t, 'unixepoch')
shows one."
  (- (get-universal-time) +unix-epoch+))

(defun retry-delay (attempts)
  "Seconds to wait after the ATTEMPTSth failed try: one minute, doubling, at
most six hours."
  (min (* 60 (expt 2 (max 0 (1- attempts)))) (* 6 60 60)))

;;; The database

(defparameter *schema*
  '("CREATE TABLE IF NOT EXISTS shiso_outbox (
       id INTEGER PRIMARY KEY,
       created_at INTEGER NOT NULL,
       sender TEXT NOT NULL,
       recipients TEXT NOT NULL,
       smtputf8 INTEGER NOT NULL,
       message BLOB NOT NULL,
       state TEXT NOT NULL,
       attempts INTEGER NOT NULL DEFAULT 0,
       next_attempt_at INTEGER NOT NULL,
       last_error TEXT,
       sent_at INTEGER)"
    "CREATE INDEX IF NOT EXISTS shiso_outbox_due ON shiso_outbox (state, next_attempt_at)"))

(defvar *lock* (bt2:make-lock :name "Shiso email queue")
  "Held while the connection is used. Every thread shares one connection.")

(defvar *handle* nil
  "The connection to the queue's database, or NIL until it is needed.")

(defvar *handle-path* nil
  "The file *HANDLE* is connected to.")

(defun database-path ()
  (merge-pathnames (settei:setting :email/queue-database) (uiop:getcwd)))

(defun handle ()
  "The connection to :email/queue-database, opened and its table made if
need be. Call it with *LOCK* held."
  (let ((path (database-path)))
    (unless (and *handle* (equal path *handle-path*))
      (when *handle*
        (ignore-errors (sqlite:disconnect *handle*))
        (setf *handle* nil))
      (ensure-directories-exist path)
      (let ((handle (sqlite:connect path :busy-timeout 5000))
            (ready nil))
        (unwind-protect
             (progn
               (sqlite:execute-single handle "PRAGMA journal_mode=WAL")
               (sqlite:execute-non-query handle "PRAGMA synchronous=NORMAL")
               (dolist (statement *schema*)
                 (sqlite:execute-non-query handle statement))
               (setf ready t))
          (unless ready
            (ignore-errors (sqlite:disconnect handle))))
        (setf *handle* handle
              *handle-path* path)))
    *handle*))

(defun close-mail-queue ()
  "Close the connection to the queue's database. The next use opens it
again."
  (bt2:with-lock-held (*lock*)
    (when *handle*
      (ignore-errors (sqlite:disconnect *handle*))
      (setf *handle* nil
            *handle-path* nil)))
  nil)

(defun queue-exists-p ()
  "Whether the queue's database is open or has been made. Until a message is
queued, a site that sends no email has no file to read."
  (or (and *handle* (equal *handle-path* (database-path)))
      (probe-file (database-path))))

(defmacro with-queue ((handle) &body body)
  "Run BODY with HANDLE bound to the queue's connection, and *LOCK* held."
  `(bt2:with-lock-held (*lock*)
     (let ((,handle (handle)))
       ,@body)))

(defmacro with-immediate-transaction ((handle) &body body)
  "Run BODY in a transaction that takes the write lock at once, so that two
programs sharing the file can't both claim a row."
  (let ((ok (gensym "OK")) (h (gensym "HANDLE")))
    `(let ((,h ,handle) (,ok nil))
       (sqlite:execute-non-query ,h "BEGIN IMMEDIATE")
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (setf ,ok t))
         (sqlite:execute-non-query ,h (if ,ok "COMMIT" "ROLLBACK"))))))

(defun changes (handle)
  (sqlite:execute-single handle "SELECT changes()"))

(defun error-text (condition)
  "CONDITION as the queue keeps it: one line, secrets masked, at most 1000
characters."
  (let ((text (substitute #\Space #\Newline
                          (or (ignore-errors (settei:redact (princ-to-string condition)))
                              (princ-to-string condition)))))
    (subseq text 0 (min 1000 (length text)))))

(defun log-queue (control &rest arguments)
  (internal:write-log
   (format nil "~&[~a] EMAIL ~?~%" (internal:format-utc-timestamp) control arguments)))

;;; Queueing

(defun insert-row (handle &key sender recipients smtputf8 octets (attempts 0) next-attempt-at
                             (now (unix-now)))
  (sqlite:execute-non-query
   handle
   "INSERT INTO shiso_outbox
      (created_at, sender, recipients, smtputf8, message, state, attempts, next_attempt_at)
    VALUES (?, ?, ?, ?, ?, 'pending', ?, ?)"
   now sender (format nil "~{~a~^~%~}" recipients) (if smtputf8 1 0)
   (coerce octets '(simple-array (unsigned-byte 8) (*)))
   attempts (or next-attempt-at now)))

(defclass queued-mail-backend (mail:mail-backend) ()
  (:documentation "Saves each message in :email/queue-database, for the
queue's thread to send over SMTP. Sending returns once the message is saved."))

(mail:register-mail-backend :queue 'queued-mail-backend)

(defmethod mail:send-messages ((backend queued-mail-backend) messages)
  (let ((written (mapcar (lambda (message) (multiple-value-list (mail:written-message message)))
                         messages)))
    (handler-bind (((or sqlite:sqlite-error file-error)
                     (lambda (condition) (error 'mail:mail-not-sent :cause condition))))
      (with-queue (handle)
        (with-immediate-transaction (handle)
          (loop for (octets sender recipients smtputf8) in written
                do (insert-row handle :sender sender :recipients recipients
                                      :smtputf8 smtputf8 :octets octets)))))
    (wake-sender)
    (values (length messages) '())))

;;; Sending

(defstruct (row (:type list))
  id sender recipients smtputf8 octets attempts)

(defun claim-due-rows (now limit)
  "Mark up to LIMIT rows that are due as sending, and return them."
  (with-queue (handle)
    (with-immediate-transaction (handle)
      (let ((rows (sqlite:execute-to-list
                   handle
                   "SELECT id, sender, recipients, smtputf8, message, attempts
                      FROM shiso_outbox
                     WHERE state = 'pending' AND next_attempt_at <= ?
                     ORDER BY id LIMIT ?"
                   now limit)))
        (dolist (row rows)
          (sqlite:execute-non-query handle "UPDATE shiso_outbox SET state = 'sending' WHERE id = ?"
                                    (row-id row)))
        rows))))

(defun mark-sent (row now)
  (with-queue (handle)
    (sqlite:execute-non-query
     handle "UPDATE shiso_outbox SET state = 'sent', sent_at = ?, attempts = attempts + 1,
                    last_error = NULL WHERE id = ?"
     now (row-id row))))

(defun mark-failed (row condition now)
  "Give up on ROW."
  (declare (ignore now))
  (with-queue (handle)
    (sqlite:execute-non-query
     handle "UPDATE shiso_outbox SET state = 'failed', attempts = attempts + 1, last_error = ?
              WHERE id = ?"
     (error-text condition) (row-id row)))
  (log-queue "Gave up on message ~d to ~a: ~a"
             (row-id row) (substitute #\, #\Newline (row-recipients row)) (error-text condition)))

(defun retry-later (row condition now)
  "Try ROW again after a wait, or give up on it after :email/max-attempts."
  (let ((attempts (1+ (row-attempts row))))
    (if (>= attempts (settei:setting :email/max-attempts))
        (mark-failed row condition now)
        (progn
          (with-queue (handle)
            (sqlite:execute-non-query
             handle "UPDATE shiso_outbox SET state = 'pending', attempts = ?, next_attempt_at = ?,
                            last_error = ? WHERE id = ?"
             attempts (+ now (retry-delay attempts)) (error-text condition) (row-id row)))
          (log-queue "Message ~d not sent, try ~d; trying again in ~d s: ~a"
                     (row-id row) attempts (retry-delay attempts) (error-text condition))))))

(defun release (rows)
  "Put ROWS, claimed and not tried, back in the queue as they were."
  (when rows
    (with-queue (handle)
      (dolist (row rows)
        (sqlite:execute-non-query
         handle "UPDATE shiso_outbox SET state = 'pending' WHERE id = ? AND state = 'sending'"
         (row-id row))))))

(defun temporary-reply-p (reply)
  (<= 400 (smtp:reply-code reply) 499))

(defun temporary-failure-p (condition)
  "Whether trying again later might send the message: a 4xx reply. For
refused recipients, any refused with a 4xx."
  (typecase condition
    (smtp:recipients-refused
     (some (lambda (entry) (temporary-reply-p (cdr entry)))
           (smtp:recipients-refused-recipients condition)))
    (smtp:smtp-reply-error
     (temporary-reply-p (smtp:smtp-reply-error-reply condition)))))

(defun requeue-recipients (row addresses now)
  "Queue ROW's message again for ADDRESSES alone: the recipients refused for
now while the others took it."
  (let ((attempts (1+ (row-attempts row))))
    (if (>= attempts (settei:setting :email/max-attempts))
        (log-queue "Gave up on message ~d to~{ ~a~^,~}" (row-id row) addresses)
        (with-queue (handle)
          (insert-row handle :sender (row-sender row) :recipients addresses
                             :smtputf8 (eql 1 (row-smtputf8 row)) :octets (row-octets row)
                             :attempts attempts :next-attempt-at (+ now (retry-delay attempts))
                             :now now)))))

(defun send-row (connection row now)
  "Send ROW over CONNECTION and record how it went: :SENT, :NOT-SENT, or
:CONNECTION-LOST when the connection can't be used for another message."
  (handler-case
      (let ((refused (smtp:send-message connection (row-sender row)
                                        (uiop:split-string (row-recipients row)
                                                           :separator '(#\Newline))
                                        (row-octets row)
                                        :smtputf8 (eql 1 (row-smtputf8 row)))))
        (mark-sent row now)
        (when refused
          (log-queue "Message ~d sent; the server refused~{ ~a~^,~}"
                     (row-id row) (mapcar #'car refused))
          (let ((later (loop for (address . reply) in refused
                             when (temporary-reply-p reply) collect address)))
            (when later
              (requeue-recipients row later now))))
        :sent)
    ((or smtp:smtp-connection-error smtp:smtp-tls-error smtp:smtp-protocol-error) (condition)
      (retry-later row condition now)
      :connection-lost)
    (smtp:smtp-error (condition)
      (if (temporary-failure-p condition)
          (retry-later row condition now)
          (mark-failed row condition now))
      :not-sent)
    (error (condition)
      (retry-later row condition now)
      :not-sent)))

(defun purge-sent (now)
  (with-queue (handle)
    (sqlite:execute-non-query
     handle "DELETE FROM shiso_outbox WHERE state = 'sent' AND sent_at < ?"
     (- now (* 24 60 60 (settei:setting :email/keep-sent-days))))))

(defun send-queued-mail (&key (now (unix-now)) (limit 100) stop-p)
  "Send up to LIMIT queued messages that are due, over one SMTP connection.
Return how many were sent. The queue's thread calls this; call it yourself
to send at once, as the email-queue command's --send does.

STOP-P, a function of no arguments, is called before each message: when it
returns true, the rest wait in the queue, untried."
  (unless (queue-exists-p)
    (return-from send-queued-mail 0))
  (purge-sent now)
  (let ((rows (claim-due-rows now limit))
        (sent 0))
    (when rows
      (let ((connection (handler-case (mail:open-smtp-connection)
                          ;; A missing :email/host, a refused login or an
                          ;; unreachable server: try them all again later.
                          (error (condition)
                            (dolist (row rows)
                              (retry-later row condition now))
                            (return-from send-queued-mail 0))))
            (left rows))
        (unwind-protect
             (loop while (and left (not (and stop-p (funcall stop-p))))
                   do (let ((outcome (send-row connection (pop left) now)))
                        (case outcome
                          (:sent (incf sent))
                          (:connection-lost (return)))))
          (release left)
          (smtp:close-connection connection))))
    sent))

;;; Looking at the queue

(defun mail-queue-counts ()
  "How many messages the queue holds in each state, as a plist:
(:pending n :sending n :sent n :failed n)."
  (let ((counts (and (queue-exists-p)
                     (with-queue (handle)
                       (sqlite:execute-to-list handle "SELECT state, count(*) FROM shiso_outbox GROUP BY state")))))
    (loop for state in '(:pending :sending :sent :failed)
          append (list state (or (second (assoc (string-downcase state) counts :test #'string=))
                                 0)))))

(defun failed-mail ()
  "The messages the queue gave up on, newest first, each a plist of :ID,
:CREATED-AT (a universal time), :RECIPIENTS, :ATTEMPTS and :ERROR."
  (loop for (id created recipients attempts error)
          in (and (queue-exists-p)
                  (with-queue (handle)
                    (sqlite:execute-to-list
                     handle "SELECT id, created_at, recipients, attempts, last_error
                               FROM shiso_outbox WHERE state = 'failed' ORDER BY id DESC")))
        collect (list :id id :created-at (+ created +unix-epoch+)
                      :recipients (uiop:split-string recipients :separator '(#\Newline))
                      :attempts attempts :error error)))

(defun retry-failed-mail (&optional ids)
  "Queue again the messages the queue gave up on: those with IDS, or all.
Each gets :email/max-attempts more tries. Return how many."
  (unless (queue-exists-p)
    (return-from retry-failed-mail 0))
  (let ((count (with-queue (handle)
                 (with-immediate-transaction (handle)
                   (if ids
                       (loop for id in ids
                             do (sqlite:execute-non-query
                                 handle "UPDATE shiso_outbox SET state = 'pending', attempts = 0,
                                                next_attempt_at = ? WHERE id = ? AND state = 'failed'"
                                 (unix-now) id)
                             sum (changes handle))
                       (progn
                         (sqlite:execute-non-query
                          handle "UPDATE shiso_outbox SET state = 'pending', attempts = 0,
                                         next_attempt_at = ? WHERE state = 'failed'"
                          (unix-now))
                         (changes handle)))))))
    (when (plusp count)
      (wake-sender))
    count))

(defun recover-claimed-mail ()
  "Put back rows left sending when the program stopped. Their messages may
have been sent: they will be sent again."
  (unless (queue-exists-p)
    (return-from recover-claimed-mail 0))
  (with-queue (handle)
    (sqlite:execute-non-query handle "UPDATE shiso_outbox SET state = 'pending' WHERE state = 'sending'")
    (let ((count (changes handle)))
      (when (plusp count)
        (log-queue "~d message~:p left sending when the program stopped will be sent again" count))
      count)))

(defun seconds-until-due (now)
  "Seconds until the next pending message is due: 0 if one is due now, at
most 60."
  (let ((next (and (queue-exists-p)
                   (with-queue (handle)
                (sqlite:execute-single
                 handle "SELECT min(next_attempt_at) FROM shiso_outbox WHERE state = 'pending'")))))
    (if next (max 0 (min 60 (- next now))) 60)))

;;; The thread

(defvar *sender* nil
  "The thread sending queued email, and its stop flag: (thread . stop-p).")

(defvar *sender-lock* (bt2:make-lock :name "Shiso email sender"))

(defvar *wake-lock* (bt2:make-lock :name "Shiso email wake"))

(defvar *wake* (bt2:make-condition-variable :name "Shiso email wake"))

(defvar *woken* nil)

(defun wake-sender ()
  "Tell the thread there is email to send."
  (bt2:with-lock-held (*wake-lock*)
    (setf *woken* t)
    (bt2:condition-notify *wake*)))

(defun sender-loop (state)
  "Send what is due, then sleep until more is, or until woken. STATE is
(thread . stop-p); stop when stop-p is true, between messages."
  (let ((stop-p (lambda () (cdr state))))
    (loop until (cdr state)
          do (handler-case (send-queued-mail :stop-p stop-p)
               (error (condition)
                 (log-queue "The queue's thread couldn't send: ~a" (error-text condition))))
             (let ((wait (handler-case (seconds-until-due (unix-now))
                           (error () 60))))
               (bt2:with-lock-held (*wake-lock*)
                 (unless (or *woken* (cdr state) (zerop wait))
                   (bt2:condition-wait *wake* *wake-lock* :timeout wait))
                 (setf *woken* nil))))))

(defun mail-queue-running-p ()
  "Whether the thread sending queued email is running, and not stopping."
  (let ((sender *sender*))
    (and sender (not (cdr sender)) (bt2:thread-alive-p (car sender)) t)))

(defun start-mail-queue ()
  "Start the thread that sends queued email, when :email/backend is QUEUE and
it isn't running. SHISO:START calls this. A thread still stopping is waited
for first: it finishes the message it is sending. Then messages left sending
when the program last stopped are queued again."
  (bt2:with-lock-held (*sender-lock*)
    (when (and (eq (settei:setting :email/backend) :queue)
               (not (mail-queue-running-p)))
      (let ((old *sender*))
        (when old
          ;; Stopping: it ends after its current message. Its rows must not
          ;; be recovered while it may still send them.
          (setf (cdr old) t)
          (wake-sender)
          (bt2:join-thread (car old))
          (setf *sender* nil)))
      (recover-claimed-mail)
      (let ((state (cons nil nil)))
        (setf (car state) (bt2:make-thread (lambda () (sender-loop state))
                                           :name "Shiso email sender")
              *sender* state))))
  (mail-queue-running-p))

(defun stop-mail-queue (&key (wait 30))
  "Stop the thread that sends queued email. It finishes the message it is
sending; the rest wait in the queue for the next start. Wait up to WAIT
seconds for it. SHISO:STOP calls this."
  (let ((state (bt2:with-lock-held (*sender-lock*) *sender*)))
    (when state
      (setf (cdr state) t)
      (wake-sender)
      (loop with deadline = (+ (get-internal-real-time) (* wait internal-time-units-per-second))
            while (and (bt2:thread-alive-p (car state))
                       (< (get-internal-real-time) deadline))
            do (sleep 0.05))
      (if (bt2:thread-alive-p (car state))
          (log-queue "The queue's thread is still sending; it stops after this message")
          (bt2:with-lock-held (*sender-lock*)
            (when (eq *sender* state)
              (setf *sender* nil)))))
    nil))
