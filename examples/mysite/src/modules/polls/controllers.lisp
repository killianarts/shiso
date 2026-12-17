(defpackage #:polls/controllers
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:ah #:almighty-html)
                    (#:models #:polls/models)
                    (#:forms #:polls/forms)
                    (#:hy #:polls/hypermedia))
  (:export #:index
           #:detail
           #:results
           #:vote))

(in-package #:polls/controllers)

(defun render (title body)
  (s:http-response (hy:page title body)))

;;; --------------------------------------------------------------------
;;; Index — list the latest five questions.

(defun question-list (questions)
  (ah:</>
   (ul :class "questions"
     (loop :for q :in questions
           :for id-str := (princ-to-string (mito:object-id q))
           :for href := (s:url "polls:detail" :id id-str)
           :collect (ah:</>
                     (li (a :href href (models:question-text q))))))))

(defun index ()
  (let* ((questions (models:all-questions :limit 5))
         (body-content (cond ((null questions)
                              (ah:</> (p "No polls are available.")))
                             (t (question-list questions)))))
    (render
     "Polls"
     (ah:</>
      (div
        (h1 "Latest polls")
        body-content
        (a :href "/admin" "Admin"))))))

;;; --------------------------------------------------------------------
;;; Detail — show a question and a form to vote.

(defun choice-radios (question)
  (ah:</>
   (<>
     (loop for choice in (models:choices-for-question question)
           for cid = (princ-to-string (mito:object-id choice))
           collect (ah:</>
                    (label
                      (input :type "radio"
                        :name "choice"
                        :value cid)
                      (models:choice-text choice)))))))

(defun choice-errors (changeset)
  "The errors of the choice field of CHANGESET, as a list, or nothing."
  (when changeset
    (let ((errors (s:field-errors changeset 'forms::choice)))
      (when errors
        (ah:</> (ul :class "error"
                  (loop :for message :in errors
                        :collect (ah:</> (li message)))))))))

(defun detail-page (question id-str &optional changeset)
  "The page of QUESTION and its voting form. CHANGESET, a validated
VOTE-CHANGESET, brings its errors back to the form."
  (let ((q-text (models:question-text question)))
    (render
     q-text
     (ah:</>
      (div
        (h1 q-text)
        (choice-errors changeset)
        (form :class "vote" :method "POST"
          :action (s:url "polls:vote" :id id-str)
          (s:ac-csrf-input)
          (choice-radios question)
          (button :type "submit" "Vote")))))))

(defun detail (id-str)
  (let* ((id (parse-integer id-str :junk-allowed t))
         (question (models:find-question id)))
    (if question
        (detail-page question id-str)
        (s:http-response "Question not found." :code 404))))

;;; --------------------------------------------------------------------
;;; Results — show the vote tally for a question.

(defun results-list (question)
  (ah:</>
   (ul :class "results"
     (loop for c in (models:choices-for-question question)
           collect (ah:</>
                    (li (format nil "~A — ~D vote~:P"
                                (models:choice-text c)
                                (models:votes c))))))))

(defun results (id-str)
  (let* ((id (parse-integer id-str :junk-allowed t))
         (question (models:find-question id)))
    (cond
      ((null question)
       (s:http-response "Question not found." :code 404))
      (t
       (let ((q-text (models:question-text question)))
         (render
          (format nil "Results for ~A" q-text)
          (ah:</>
           (div
             (h1 q-text)
             (results-list question)
             (a :href (s:url "polls:detail" :id id-str) "Vote again")))))))))

;;; --------------------------------------------------------------------
;;; Vote — POST handler that increments the chosen choice and redirects
;;; to the results page. A vote that names no choice, or a choice of
;;; another question, shows the question again with an error.

(defun choice-of-question (changeset question)
  "The choice that the valid CHANGESET names, when it belongs to QUESTION."
  (let ((choice (mito:find-dao (shiso/models:model-class 'choice)
                               :id (s:cleaned-value changeset 'forms::choice))))
    (and choice
         (eql (models:question-id choice) (mito:object-id question))
         choice)))

(defun vote (id-str)
  (let* ((id (parse-integer id-str :junk-allowed t))
         (question (models:find-question id)))
    (if (null question)
        (s:http-response "Question not found." :code 404)
        (let* ((changeset (s:cast 'forms:vote-changeset :data (s:request-params)))
               (choice (and (s:validate-changeset changeset)
                            (choice-of-question changeset question))))
          (cond
            (choice
             (incf (models:votes choice))
             (mito:save-dao choice)
             (s:redirect-response (s:url "polls:results" :id id-str)))
            (t
             ;; A valid id of another question's choice is not a valid choice.
             (when (s:changeset-validp changeset)
               (s:add-error changeset 'forms::choice "Select a valid choice."))
             (detail-page question id-str changeset)))))))
