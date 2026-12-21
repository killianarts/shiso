(defpackage #:shiso/t/htmx
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:hx #:shiso/htmx)
                    (#:sse #:shiso/sse)
                    (#:ah #:almighty-html)
                    (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/htmx)

;;; HTMX: the request's HX-* headers, HX-* response headers, 286, and
;;; htmx-ext-sse events.

(defmacro with-request ((&rest headers) &body body)
  `(th:with-request-env ((th:make-test-env "/" :headers (list ,@headers)))
     ,@body))

(defun header (response name) (th:response-header response name))

;;; The request ---------------------------------------------------------------

(define-test the-request-predicates-read-hx-headers ()
  (with-request ("hx-request" "true" "hx-boosted" "true" "hx-history-restore-request" "true")
    (assert-true (hx:htmx-request-p))
    (assert-true (hx:htmx-boosted-p))
    (assert-true (hx:htmx-history-restore-p)))
  (with-request ()
    (assert-false (hx:htmx-request-p))
    (assert-false (hx:htmx-boosted-p))
    (assert-false (hx:htmx-history-restore-p)))
  (with-request ("hx-request" "false")
    (assert-false (hx:htmx-request-p))))

(define-test the-request-readers-return-hx-values ()
  (with-request ("hx-current-url" "http://localhost/items" "hx-target" "list"
                 "hx-trigger" "add" "hx-trigger-name" "title" "hx-prompt" "yes")
    (assert-equal "http://localhost/items" (hx:htmx-current-url))
    (assert-equal "list" (hx:htmx-target))
    (assert-equal "add" (hx:htmx-trigger))
    (assert-equal "title" (hx:htmx-trigger-name))
    (assert-equal "yes" (hx:htmx-prompt)))
  (with-request ()
    (assert-false (hx:htmx-target))))

;;; Responses -----------------------------------------------------------------

(define-test htmx-response-renders-the-body ()
  (let ((response (hx:htmx-response "<p>hi</p>")))
    (assert-eql 200 (first response))
    (assert-equal "text/html; charset=utf-8" (header response :content-type))
    (assert-equal "<p>hi</p>" (th:response-body response))
    (assert-equal "HX-Request" (header response :vary)))
  (assert-equal "<p>a</p>" (th:response-body (hx:htmx-response (ah:</> (p "a")))))
  (assert-equal "<p>a</p><p>b</p>"
                (th:response-body (hx:htmx-response (list (ah:</> (p "a")) "<p>b</p>")))
                "a list of nodes is their HTML in turn")
  (let ((response (hx:htmx-response "{}" :headers '(:content-type "application/json"))))
    (assert-equal "application/json" (header response :content-type))
    (assert-eql 1 (count :content-type (second response)) "one Content-Type"))
  (let ((response (hx:htmx-response nil :code 204 :vary nil)))
    (assert-eql 204 (first response))
    (assert-false (header response :content-type))
    (assert-false (header response :vary))
    (assert-equal "" (th:response-body response))))

(define-test htmx-response-sets-each-header ()
  (let ((response (hx:htmx-response nil :redirect "/items/" :refresh t :location "/next/"
                                        :push-url "/pushed" :replace-url :false
                                        :retarget "#main" :reswap "outerHTML"
                                        :reselect "#part")))
    (assert-equal "/items" (header response :hx-redirect) "a local URL is canonicalized")
    (assert-equal "true" (header response :hx-refresh))
    (assert-equal "/next" (header response :hx-location))
    (assert-equal "/pushed" (header response :hx-push-url))
    (assert-equal "/pushed" (header (hx:htmx-response nil :push-url "/pushed/") :hx-push-url)
                  "a pushed URL is canonicalized too")
    (assert-equal "/a?b=1" (header (hx:htmx-response nil :replace-url "/a/?b=1") :hx-replace-url))
    (assert-equal "false" (header response :hx-replace-url))
    (assert-equal "#main" (header response :hx-retarget))
    (assert-equal "outerHTML" (header response :hx-reswap))
    (assert-equal "#part" (header response :hx-reselect))))

(define-test a-location-may-be-structured ()
  (let ((value (header (hx:htmx-response nil :location '(:path "/items/" :target "#main"))
                       :hx-location)))
    (assert-true (search "\"path\":\"/items\"" value))
    (assert-true (search "\"target\":\"#main\"" value))))

(define-test triggers-are-names-or-json ()
  (assert-equal "saved" (header (hx:htmx-response nil :trigger "saved") :hx-trigger))
  (assert-equal "item-added" (header (hx:htmx-response nil :trigger :item-added) :hx-trigger))
  (assert-equal "saved, closed" (header (hx:htmx-response nil :trigger '("saved" :closed))
                                        :hx-trigger))
  (assert-equal "saved, closed" (header (hx:htmx-response nil :trigger '(:saved :closed))
                                        :hx-trigger)
                "keywords alone are names, though they pair up like a plist")
  (assert-equal "a, b, c" (header (hx:htmx-response nil :trigger '(:a :b :c)) :hx-trigger))
  (assert-equal "{\"show-message\":\"Saved!\"}"
                (header (hx:htmx-response nil :trigger '(:show-message "Saved!")) :hx-trigger)
                "a string value is a detail")
  (assert-equal "{\"item-added\":{\"id\":7}}"
                (header (hx:htmx-response nil :trigger '(:item-added (:id 7))) :hx-trigger)
                "keys keep their dashes: they name events")
  (assert-equal "{\"done\":true}"
                (header (hx:htmx-response nil :trigger-after-settle '(:done t))
                        :hx-trigger-after-settle))
  (assert-equal "swapped" (header (hx:htmx-response nil :trigger-after-swap "swapped")
                                  :hx-trigger-after-swap)))

(define-test vary-joins-a-vary-you-gave ()
  (assert-equal "Accept-Language, HX-Request"
                (header (hx:htmx-response "" :headers '(:vary "Accept-Language")) :vary))
  (assert-equal "hx-request"
                (header (hx:htmx-response "" :headers '(:vary "hx-request")) :vary)))

(define-test the-shortcuts ()
  (assert-equal "/login" (header (hx:htmx-redirect "/login") :hx-redirect))
  (assert-equal "true" (header (hx:htmx-refresh) :hx-refresh))
  (let ((response (hx:htmx-stop-polling "<p>done</p>")))
    (assert-eql 286 (first response))
    (assert-equal "<p>done</p>" (th:response-body response)))
  (assert-eql 286 (first (hx:htmx-stop-polling))))

;;; htmx-ext-sse --------------------------------------------------------------

(define-test sse-events-name-the-swap ()
  (assert-equal (format nil "event: message~%data: <li>a</li>~%~%")
                (hx:format-sse-event "message" "<li>a</li>"))
  (assert-equal (format nil "event: feed~%id: 3~%data: <ul>~%data: <li>b</li>~%data: </ul>~%~%")
                (hx:format-sse-event "feed" (format nil "<ul>~%<li>b</li>~%</ul>") :id 3))
  (assert-equal (format nil "event: x~%data: <b>&lt;</b>~%~%")
                (hx:format-sse-event "x" (ah:</> (b "<")))))

(define-test send-close-and-publish ()
  (let* ((broker (sse:make-broker "hx"))
         (log '())
         (writer (lambda (text &key close)
                   (push text log)
                   (when close (push :closed log)))))
    (unwind-protect
         (let ((stream (sse:attach-writer writer :topics '("feed") :broker broker)))
           (hx:send-event stream "message" "<p>1</p>")
           (assert-eql 1 (hx:publish-event "feed" "message" "<p>2</p>" :broker broker))
           (hx:close-sse stream "done")
           (assert-false (sse:stream-open-p stream))
           (assert-equal (list (format nil "event: message~%data: <p>1</p>~%~%")
                               (format nil "event: message~%data: <p>2</p>~%~%")
                               (format nil "event: done~%data: ~%~%")
                               ""
                               :closed)
                         (reverse log)
                         "sse-close's event comes, with data so that it fires, then the end"))
      (sse:close-all-streams :broker broker))))
