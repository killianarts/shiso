(defpackage #:mysite/t/polls-routes
  (:use #:cl #:lisp-unit2))

(in-package #:mysite/t/polls-routes)

(defun make-env (path &key (method :GET) (query ""))
  (list :request-method method
        :request-uri path
        :path-info path
        :query-string query
        :server-name "localhost"
        :server-port 5000
        :server-protocol :http/1.1
        :url-scheme "http"
        :remote-addr "127.0.0.1"
        :remote-port 12345
        :content-type nil
        :content-length nil
        :headers (make-hash-table :test 'equal)
        :input (make-string-input-stream "")))

(defun make-post-env (path params)
  "A POST of PARAMS, an alist of strings, as a browser's form sends it."
  (let* ((body (quri:url-encode-params params))
         (octets (flex:string-to-octets body :external-format :utf-8)))
    (list :request-method :POST
          :request-uri path
          :path-info path
          :query-string ""
          :server-name "localhost"
          :server-port 5000
          :server-protocol :http/1.1
          :url-scheme "http"
          :remote-addr "127.0.0.1"
          :remote-port 12345
          :content-type "application/x-www-form-urlencoded"
          :content-length (length octets)
          :headers (make-hash-table :test 'equal)
          :raw-body (flex:make-in-memory-input-stream octets)
          :input (make-string-input-stream body))))

(defmacro with-fresh-db (&body body)
  `(let ((mito.connection:*connection* nil))
     (mito:connect-toplevel :sqlite3 :database-name ":memory:")
     (unwind-protect
          (progn
            (dolist (name (shiso/models:all-models))
              (mito:ensure-table-exists (shiso/models:model-class name)))
            ,@body)
       (mito:disconnect-toplevel))))

(define-test index-renders-200-when-empty ()
  (with-fresh-db
    (let* ((mod (shiso:get-module :polls))
           (response (lack/component:call mod (make-env "/"))))
      (assert-eql 200 (first response))
      (assert-true (search "No polls are available."
                           (first (third response)))))))

(define-test index-lists-questions ()
  (with-fresh-db
    (mito:create-dao (shiso/models:model-class 'polls/models::question)
                     :question-text "What is your name?")
    (let* ((mod (shiso:get-module :polls))
           (response (lack/component:call mod (make-env "/")))
           (body (first (third response))))
      (assert-eql 200 (first response))
      (assert-true (search "What is your name?" body)))))

(define-test detail-404s-for-missing-id ()
  (with-fresh-db
    (let* ((mod (shiso:get-module :polls))
           (response (lack/component:call mod (make-env "/9999"))))
      (assert-eql 404 (first response)))))

(defun make-question-with-choices (text &rest choice-texts)
  "A question called TEXT with a choice for each of CHOICE-TEXTS. Return the
question and its choices."
  (let ((question (mito:create-dao (shiso/models:model-class 'polls/models::question)
                                   :question-text text)))
    (values question
            (mapcar (lambda (choice-text) (polls/models:create-choice question choice-text))
                    choice-texts))))

(defun vote (question params)
  (lack/component:call (shiso:get-module :polls)
                       (make-post-env (format nil "/~D/vote" (mito:object-id question))
                                      params)))

(define-test vote-counts-the-choice-and-redirects-to-the-results ()
  (with-fresh-db
    (multiple-value-bind (question choices) (make-question-with-choices "Best?" "Yes" "No")
      (let ((response (vote question `(("choice" . ,(princ-to-string (mito:object-id (first choices))))))))
        (assert-eql 302 (first response))
        (assert-true (search (format nil "/~D/results" (mito:object-id question))
                             (getf (second response) :location)))
        (assert-eql 1 (polls/models:votes (mito:find-dao (shiso/models:model-class 'polls/models::choice)
                                                         :id (mito:object-id (first choices)))))))))

(define-test vote-without-a-choice-shows-the-question-again ()
  (with-fresh-db
    (let ((question (make-question-with-choices "Best?" "Yes")))
      (let ((response (vote question '())))
        (assert-eql 200 (first response))
        (assert-true (search "This field is required." (first (third response))))))))

(define-test vote-for-another-questions-choice-is-not-counted ()
  (with-fresh-db
    (let ((question (make-question-with-choices "Best?" "Yes")))
      (multiple-value-bind (other other-choices) (make-question-with-choices "Worst?" "Maybe")
        (declare (ignore other))
        (let ((response (vote question `(("choice" . ,(princ-to-string (mito:object-id (first other-choices))))))))
          (assert-eql 200 (first response))
          (assert-true (search "Select a valid choice." (first (third response))))
          (assert-eql 0 (polls/models:votes (mito:find-dao (shiso/models:model-class 'polls/models::choice)
                                                           :id (mito:object-id (first other-choices))))))))))

(define-test vote-for-a-choice-that-does-not-exist-is-rejected ()
  (with-fresh-db
    (let ((question (make-question-with-choices "Best?" "Yes")))
      (dolist (bad '("9999" "abc" "-1"))
        (let ((response (vote question `(("choice" . ,bad)))))
          (assert-eql 200 (first response) bad)
          (assert-true (search "Select a valid choice." (first (third response))) bad))))))
