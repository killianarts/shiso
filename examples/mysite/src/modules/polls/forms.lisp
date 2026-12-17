(defpackage #:polls/forms
  (:use #:cl)
  (:local-nicknames (#:s #:shiso))
  (:export #:vote-changeset))

(in-package #:polls/forms)

;;; The voting form has one field: the choice. A :FOREIGN-KEY field accepts
;;; the id of a CHOICE record that exists, and shows "Select a valid choice."
;;; for any other id. Whether the choice belongs to the question is checked
;;; where the question is known: see VOTE in controllers.lisp.
(s:define-changeset vote-changeset
    ((choice :type :foreign-key :foreign-key "choice")))
