(defpackage #:shiso/t/datastar
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:ds #:shiso/datastar)
                    (#:sse #:shiso/sse)
                    (#:ah #:almighty-html)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/datastar)

;;; Datastar 1.x: reading signals, and the events that patch the page.

(defmacro with-request ((&rest env-args) &body body)
  `(th:with-request-env ((th:make-test-env ,@env-args))
     ,@body))

(defun lines (&rest lines)
  "LINES as an event: each ends in a newline, and a blank line ends them."
  (format nil "~{~A~%~}~%" lines))

;;; Reading signals -------------------------------------------------------------

(define-test datastar-request-p-reads-the-header ()
  (with-request ("/" :headers '("datastar-request" "true"))
    (assert-true (ds:datastar-request-p)))
  (with-request ("/")
    (assert-false (ds:datastar-request-p))))

(define-test a-get-sends-signals-in-the-query ()
  (with-request ("/" :query (format nil "datastar=~A"
                                    (quri:url-encode "{\"title\":\"Hi\",\"user\":{\"email\":\"a@b.co\"}}")))
    (let ((signals (ds:read-signals)))
      (assert-equal "Hi" (gethash "title" signals))
      (assert-equal "a@b.co" (ds:read-signal "user.email"))
      (assert-equal "none" (ds:read-signal "user.phone" "none"))
      (assert-equal '("none" nil) (multiple-value-list (ds:read-signal "missing" "none"))))))

(define-test a-post-sends-signals-in-the-body ()
  (with-request ("/" :method :post :body "{\"count\":3,\"done\":true,\"tags\":[\"a\",\"b\"]}"
                     :content-type "application/json")
    (assert-eql 3 (ds:read-signal "count"))
    (assert-eq t (ds:read-signal "done"))
    (assert-equal '("a" "b") (ds:read-signal "tags"))))

(define-test a-delete-may-send-signals-in-the-query ()
  (with-request ("/" :method :delete :query (format nil "datastar=~A" (quri:url-encode "{\"id\":9}")))
    (assert-eql 9 (ds:read-signal "id"))))

(define-test no-signals-is-an-empty-table ()
  (with-request ("/")
    (assert-eql 0 (hash-table-count (ds:read-signals))))
  (with-request ("/" :method :post)
    (assert-eql 0 (hash-table-count (ds:read-signals)))))

(define-test malformed-signals-are-a-bad-request ()
  (with-request ("/" :query "datastar=%7Bnope")
    (assert-error 'shiso:bad-request (ds:read-signals)))
  (with-request ("/" :query (format nil "datastar=~A" (quri:url-encode "[1,2]")))
    (assert-error 'shiso:bad-request (ds:read-signals))))

(define-test with-signals-binds-each-signal ()
  (with-request ("/" :query (format nil "datastar=~A" (quri:url-encode "{\"title\":\"T\"}")))
    (ds:with-signals ((title "title") (page "page" 1))
      (assert-equal "T" title)
      (assert-eql 1 page))))

;;; Patching elements -----------------------------------------------------------

(define-test patch-elements-writes-only-what-isnt-default ()
  (assert-equal (lines "event: datastar-patch-elements"
                       "data: elements <div id=\"feed\">1</div>")
                (ds:format-patch-elements "<div id=\"feed\">1</div>"))
  (assert-equal (lines "event: datastar-patch-elements"
                       "data: elements <p>x</p>")
                (ds:format-patch-elements "<p>x</p>" :mode :outer :namespace :html :retry 1000)))

(define-test patch-elements-writes-each-option ()
  (assert-equal (lines "event: datastar-patch-elements"
                       "id: 4"
                       "retry: 500"
                       "data: selector #list"
                       "data: mode append"
                       "data: useViewTransition true"
                       "data: namespace svg"
                       "data: elements <circle/>")
                (ds:format-patch-elements "<circle/>" :mode :append :selector "#list"
                                                      :use-view-transition t :namespace :svg
                                                      :id 4 :retry 500)))

(define-test patch-elements-takes-every-mode ()
  (dolist (mode ds:+patch-modes+)
    (let ((event (ds:format-patch-elements "<i></i>" :mode mode)))
      (if (eq mode :outer)
          (assert-false (search "data: mode" event))
          (assert-true (search (format nil "data: mode ~(~A~)~%" mode) event) mode))))
  (assert-error 'error (ds:format-patch-elements "<i></i>" :mode :sideways))
  (assert-error 'error (ds:format-patch-elements "<i></i>" :namespace :xml)))

(define-test remove-needs-no-elements ()
  (assert-equal (lines "event: datastar-patch-elements"
                       "data: selector #gone"
                       "data: mode remove")
                (ds:format-patch-elements nil :mode :remove :selector "#gone"))
  (assert-error 'error (ds:format-patch-elements nil)))

(define-test patch-elements-sends-each-line-of-html ()
  (assert-equal (lines "event: datastar-patch-elements"
                       "data: elements <ul>"
                       "data: elements   <li>a</li>"
                       "data: elements </ul>")
                (ds:format-patch-elements (format nil "<ul>~%  <li>a</li>~C~C</ul>"
                                                  #\Return #\Linefeed))))

(define-test patch-elements-renders-almighty-html ()
  (let ((event (ds:format-patch-elements (ah:</> (div :id "x" (span "a < b"))))))
    (assert-true (search "data: elements <div id=\"x\"><span>a &lt; b</span></div>" event)))
  (let ((event (ds:format-patch-elements (list (ah:</> (p "one")) (ah:</> (p "two"))))))
    (assert-true (search "data: elements <p>one</p><p>two</p>" event))))

(define-test a-selector-may-not-break-the-event ()
  (assert-error 'error (ds:format-patch-elements "<p></p>" :selector (format nil "#a~%data: x"))))

;;; Patching signals ------------------------------------------------------------

(define-test patch-signals-encodes-lisp-data ()
  (assert-equal (lines "event: datastar-patch-signals"
                       "data: signals {\"saved\":true}")
                (ds:format-patch-signals (list :saved t)))
  (let ((event (ds:format-patch-signals (list :user-name "Ann" :count 2 :done nil
                                              :gone :null :tags '("a" "b")))))
    (assert-true (search "\"userName\":\"Ann\"" event) "keywords become camelCase")
    (assert-true (search "\"count\":2" event))
    (assert-true (search "\"done\":false" event))
    (assert-true (search "\"gone\":null" event))
    (assert-true (search "\"tags\":[\"a\",\"b\"]" event))))

(define-test patch-signals-takes-json-and-tables ()
  (assert-equal (lines "event: datastar-patch-signals"
                       "data: onlyIfMissing true"
                       "data: signals {\"a\":1}")
                (ds:format-patch-signals "{\"a\":1}" :only-if-missing t))
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "b" table) 2)
    (assert-true (search "data: signals {\"b\":2}" (ds:format-patch-signals table))))
  (assert-true (search "data: signals {\"c\":3}" (ds:format-patch-signals '(("c" . 3)))))
  (assert-equal (lines "event: datastar-patch-signals"
                       "data: signals {"
                       "data: signals   \"a\": 1"
                       "data: signals }")
                (ds:format-patch-signals (format nil "{~%  \"a\": 1~%}"))
                "each line of JSON is its own data line"))

;;; Running scripts -------------------------------------------------------------

(define-test execute-script-appends-a-script-to-the-body ()
  (assert-equal (lines "event: datastar-patch-elements"
                       "data: selector body"
                       "data: mode append"
                       "data: elements <script data-effect=\"el.remove()\">console.log('hi')</script>")
                (ds:format-execute-script "console.log('hi')"))
  (assert-true (search "<script type=\"module\" nonce=\"a&quot;b\">x()</script>"
                       (ds:format-execute-script "x()" :auto-remove nil
                                                       :attributes '(:type "module" :nonce "a\"b"))))
  (assert-true (search "<\\/script>alert(1)" (ds:format-execute-script "'</script>alert(1)'"))
               "a script can't end its element early"))

;;; Responses and streams -------------------------------------------------------

(define-test datastar-response-is-a-whole-stream ()
  (let ((response (ds:datastar-response (ds:format-patch-elements "<p id=\"a\"></p>")
                                        (ds:format-patch-signals '(:saved t)))))
    (assert-eql 200 (first response))
    (assert-equal "text/event-stream; charset=utf-8" (getf (second response) :content-type))
    (assert-true (search "datastar-patch-elements" (th:response-body response)))
    (assert-true (search "datastar-patch-signals" (th:response-body response)))))

(define-test stream-and-publish-helpers-send-events ()
  (let* ((broker (sse:make-broker "ds"))
         (log '())
         (writer (lambda (text &key close) (declare (ignore close)) (push text log))))
    (unwind-protect
         (let ((stream (sse:attach-writer writer :topics '((:board 1)) :broker broker)))
           (ds:patch-elements stream "<p id=\"a\"></p>" :mode :inner)
           (ds:patch-signals stream '(:n 1))
           (ds:execute-script stream "go()")
           (assert-eql 1 (ds:publish-elements '(:board 1) "<p id=\"b\"></p>" :broker broker))
           (assert-eql 1 (ds:publish-signals '(:board 1) '(:n 2) :broker broker))
           (assert-eql 1 (ds:publish-script '(:board 1) "stop()" :broker broker))
           (let ((log (reverse log)))
             (assert-eql 6 (length log))
             (assert-true (search "data: mode inner" (first log)))
             (assert-true (search "{\"n\":1}" (second log)))
             (assert-true (search "go()" (third log)))
             (assert-true (search "id=\"b\"" (fourth log)))
             (assert-true (search "{\"n\":2}" (fifth log)))
             (assert-true (search "stop()" (sixth log)))))
      (sse:close-all-streams :broker broker))))
