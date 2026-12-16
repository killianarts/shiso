;;;; The todo forms. Each one takes its fields, labels and rules from the
;;;; TODO model.

(defpackage #:todos/changesets
  (:use #:cl)
  (:local-nicknames (#:s #:shiso))
  (:export #:add-todo-changeset
           #:edit-todo-changeset))

(in-package #:todos/changesets)

;;; The add form exposes only TITLE; DONE stays at its model default.
(s:define-changeset add-todo-changeset ()
  (:model todo :fields (title)))

;;; The edit form exposes every editable field: TITLE and DONE.
(s:define-changeset edit-todo-changeset ()
  (:model todo))
