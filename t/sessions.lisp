(defpackage #:shiso/t/sessions
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:store #:shiso/auth/session-store)
                    (#:session #:shiso/auth/session)
                    (#:user #:shiso/auth/user)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/sessions)

;;;; The session table, its middleware, and sign-in through both.

(defun visit (cookie controller &key (method :get) secure)
  "Request / through the session middleware, with COOKIE, a session ID or NIL.
CONTROLLER runs during the request. Return the response, and what CONTROLLER
returned."
  (let* ((result nil)
         (app (store:wrap-session
               (lambda (env)
                 (th:with-request-env (env)
                   (setf result (funcall controller)))
                 (list 200 (list :content-type "text/plain") (list "ok")))
               :secure secure)))
    (values (funcall app (th:make-test-env
                          "/" :method method
                          :headers (and cookie
                                        (list "cookie" (format nil "lack.session=~A" cookie)))))
            result)))

(defun set-cookie (response)
  (th:response-header response :set-cookie))

(defun session-id (response)
  "The session ID that RESPONSE gives the browser, or NIL."
  (let ((cookie (set-cookie response)))
    (and cookie
         (subseq cookie (1+ (position #\= cookie)) (position #\; cookie)))))

(defun store-color (&optional (color "blue"))
  (lambda () (setf (shiso:session-value :color) color)))

(defun color ()
  (shiso:session-value :color))

(defun rows ()
  (mito:retrieve-by-sql "SELECT * FROM shiso_session"))

(defun age-session (id &key (seen 0) (made 0))
  "Move the times of the session ID back by SEEN and MADE seconds."
  (dbi:do-sql mito:*connection*
    "UPDATE shiso_session SET last_seen_at = last_seen_at - ?, created_at = created_at - ? WHERE id = ?"
    (list seen made id)))

(defmacro with-sessions ((&key tables) &body body)
  `(th:with-memory-db (:session-table t :tables ,tables)
     (shiso:with-settings (:session/idle-timeout 1000 :session/absolute-timeout 5000)
       ,@body)))

;;; IDs ------------------------------------------------------------------------

(define-test a-session-lasts-between-requests ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color)))))
      (assert-eql 40 (length id))
      (multiple-value-bind (response color) (visit id #'color)
        (assert-equal "blue" color)
        ;; The browser has the cookie already, and a cache can keep the page.
        (assert-false (set-cookie response))))))

(define-test an-id-the-server-did-not-make-is-replaced ()
  (with-sessions ()
    (dolist (planted (list "0123456789012345678901234567890123456789" "short" ""
                           "../../etc/passwd" (make-string 40 :initial-element #\Z)))
      (let ((id (session-id (visit planted (store-color)))))
        (assert-eql 40 (length id))
        (assert-false (equal planted id))
        (assert-equal nil (nth-value 1 (visit planted #'color)))))))

(define-test a-page-that-stores-nothing-makes-no-session ()
  (with-sessions ()
    (assert-false (set-cookie (visit nil (constantly nil))))
    (assert-false (set-cookie (visit "0123456789012345678901234567890123456789" (constantly nil))))
    (assert-false (rows))))

;;; The cookie --------------------------------------------------------------------

(define-test the-cookie-ends-with-the-session ()
  (with-sessions ()
    (let ((cookie (set-cookie (visit nil (store-color)))))
      (assert-true (search "; Max-Age=5000;" cookie))
      (assert-true (search "; HttpOnly" cookie))
      (assert-true (search "; SameSite=Lax" cookie))
      (assert-false (search "Secure" cookie)))
    (assert-true (search "; Secure" (set-cookie (visit nil (store-color) :secure t))))
    (shiso:with-settings (:session/absolute-timeout 0)
      (assert-true (search "; Max-Age=34560000;" (set-cookie (visit nil (store-color))))))))

(define-test signing-out-expires-the-cookie-and-deletes-the-row ()
  (with-sessions ()
    (let* ((id (session-id (visit nil (store-color))))
           (response (visit id #'shiso:logout-user)))
      (assert-true (search "lack.session=; Max-Age=0; Expires=Thu, 01 Jan 1970 00:00:00 GMT;"
                           (set-cookie response)))
      (assert-false (rows))
      (assert-equal nil (nth-value 1 (visit id #'color))))))

(define-test signing-out-without-a-session-expires-the-cookie-too ()
  (with-sessions ()
    (dolist (id '(nil "0123456789012345678901234567890123456789"))
      (assert-true (search "lack.session=; Max-Age=0;"
                           (set-cookie (visit id #'shiso:logout-user)))
                   id))
    (assert-false (rows))))

;;; Ending --------------------------------------------------------------------------

(define-test an-idle-session-ends ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color)))))
      (age-session id :seen 900)
      (assert-equal "blue" (nth-value 1 (visit id #'color)))
      ;; That visit counted, so another 900 seconds are not too many.
      (age-session id :seen 900)
      (assert-equal "blue" (nth-value 1 (visit id #'color)))
      (age-session id :seen 1001)
      (assert-equal nil (nth-value 1 (visit id #'color)))
      (assert-false (rows)))))

(define-test an-old-session-ends-however-busy ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color)))))
      (age-session id :made 5001)
      (assert-equal nil (nth-value 1 (visit id #'color)))
      (assert-false (rows)))))

(define-test limits-of-zero-are-off ()
  (with-sessions ()
    (shiso:with-settings (:session/idle-timeout 0 :session/absolute-timeout 0)
      (let ((id (session-id (visit nil (store-color)))))
        (age-session id :seen 100000000 :made 100000000)
        (assert-eql 0 (shiso:clear-expired-sessions))
        (assert-equal "blue" (nth-value 1 (visit id #'color)))))))

(define-test a-visit-writes-the-time-only-now-and-then ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color)))))
      (flet ((seen () (getf (first (rows)) :last-seen-at)))
        (age-session id :seen 30)
        (let ((before (seen)))
          (visit id #'color)
          (assert-eql before (seen))
          (age-session id :seen 40)
          (visit id #'color)
          (assert-true (> (seen) before)))))))

(define-test clearing-deletes-only-expired-sessions ()
  (with-sessions ()
    (let ((kept (session-id (visit nil (store-color "kept"))))
          (idle (session-id (visit nil (store-color))))
          (old (session-id (visit nil (store-color)))))
      (age-session idle :seen 1001)
      (age-session old :made 5001)
      (assert-eql 2 (shiso:clear-expired-sessions))
      (assert-eql 0 (shiso:clear-expired-sessions))
      (assert-eql 1 (length (rows)))
      (assert-equal "kept" (nth-value 1 (visit kept #'color))))))

(define-test a-slow-request-does-not-bring-back-a-deleted-session ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color)))))
      (visit id (lambda ()
                  ;; Another request signs out while this one runs.
                  (visit id #'shiso:logout-user)
                  (setf (shiso:session-value :color) "red")))
      (assert-false (rows)))))

;;; Data -----------------------------------------------------------------------------

(define-test values-keep-their-types ()
  (with-sessions ()
    (let* ((values (list :keyword 'cl:car "text" (coerce "base" 'simple-base-string)
                         42 -1.5 3/4 1.5d0 "日本語" '(1 (:a "b") nil) nil t))
           (id (session-id (visit nil (lambda ()
                                        (setf (shiso:session-value :values) values)))))
           (*package* (find-package :keyword)))
      (assert-equal values (nth-value 1 (visit id (lambda () (shiso:session-value :values))))))))

(defvar *ran* nil)

(define-test a-row-can-not-run-code ()
  (with-sessions ()
    (let ((id (session-id (visit nil (store-color))))
          (*ran* nil)
          (*error-output* (make-broadcast-stream)))
      (dolist (text (list "#.(setf shiso/t/sessions::*ran* t)" "(1 2" "42" ""))
        (dbi:do-sql mito:*connection* "UPDATE shiso_session SET session_data = ? WHERE id = ?"
          (list (cl-base64:string-to-base64-string text) id))
        (assert-equal nil (nth-value 1 (visit id #'color))))
      (assert-false *ran*))))

;;; The table --------------------------------------------------------------------------

(define-test the-table-of-shiso-1-is-replaced ()
  (th:with-memory-db ()
    (dbi:do-sql mito:*connection*
      "CREATE TABLE shiso_session (id TEXT PRIMARY KEY, session_data TEXT, created_at TEXT, updated_at TEXT)")
    (dbi:do-sql mito:*connection* "INSERT INTO shiso_session (id, session_data) VALUES ('a', 'b')")
    (let ((log (with-output-to-string (*error-output*)
                 (shiso:ensure-session-table))))
      (assert-true (search "Everyone has to sign in again" log)))
    (assert-false (rows))
    (let ((id (session-id (visit nil (store-color)))))
      ;; The new table stays, with its rows.
      (shiso:ensure-session-table)
      (assert-equal "blue" (nth-value 1 (visit id #'color))))))

;;; Signing in --------------------------------------------------------------------------

(defun user-email ()
  (let ((user (shiso:current-user)))
    (and user (shiso:user-email user))))

(define-test signing-in-starts-the-session-afresh ()
  (with-sessions (:tables (user:user))
    (let* ((user (user:make-user "a@example.com" "secretpass1"))
           (session:*session-keys-kept-at-login* '(:cart :absent))
           (token nil)
           (id (session-id (visit nil (lambda ()
                                        (setf token (shiso:csrf-token-value)
                                              (shiso:session-value :color) "blue"
                                              (shiso:session-value :cart) '(1 2))))))
           (new-id (session-id (visit id (lambda () (shiso:login-user user))))))
      (assert-true new-id)
      (assert-false (equal id new-id))
      (assert-eql 1 (length (rows)))
      (assert-eql (mito:object-id user) (getf (first (rows)) :user-id))
      ;; The old ID is no use.
      (assert-equal nil (nth-value 1 (visit id #'user-email)))
      (destructuring-bind (email color cart new-token)
          (nth-value 1 (visit new-id (lambda ()
                                       (list (user-email) (color) (shiso:session-value :cart)
                                             (shiso:csrf-token-value)))))
        (assert-equal "a@example.com" email)
        (assert-equal nil color)
        (assert-equal '(1 2) cart)
        (assert-false (equal token new-token))))))

(define-test signing-in-starts-the-absolute-limit-again ()
  (with-sessions (:tables (user:user))
    (let* ((user (user:make-user "a@example.com" "secretpass1"))
           (id (session-id (visit nil (store-color)))))
      (age-session id :made 4900)
      (let ((new-id (session-id (visit id (lambda () (shiso:login-user user))))))
        (age-session new-id :made 200)
        (assert-equal "a@example.com" (nth-value 1 (visit new-id #'user-email)))))))

(define-test a-new-password-signs-out-the-other-sessions ()
  (with-sessions (:tables (user:user))
    (let ((user (user:make-user "a@example.com" "secretpass1")))
      (flet ((sign-in () (session-id (visit nil (lambda () (shiso:login-user user))))))
        (let* ((phone (sign-in))
               (laptop (sign-in))
               (new-laptop (session-id
                            (visit laptop (lambda ()
                                            (shiso:set-password user "secretpass2")
                                            (shiso:update-session-auth-hash user))))))
          (assert-equal nil (nth-value 1 (visit phone #'user-email)))
          (assert-equal nil (nth-value 1 (visit laptop #'user-email)))
          (assert-equal "a@example.com" (nth-value 1 (visit new-laptop #'user-email)))
          ;; Without UPDATE-SESSION-AUTH-HASH, every session is signed out.
          (shiso:set-password user "secretpass3")
          (assert-equal nil (nth-value 1 (visit new-laptop #'user-email))))))))

(define-test a-session-without-a-password-hash-is-signed-out ()
  (with-sessions (:tables (user:user))
    (let* ((user (user:make-user "a@example.com" "secretpass1"))
           (id (session-id (visit nil (lambda ()
                                        (setf (shiso:session-value :user-id)
                                              (mito:object-id user)))))))
      (assert-equal nil (nth-value 1 (visit id #'user-email))))))
