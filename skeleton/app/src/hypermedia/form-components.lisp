;;;; Form components — THIS FILE IS YOURS.
;;;;
;;;; Shiso stamped it into your project so that form markup lives in your
;;;; source tree, not the framework's. Edit `control' and `ac-field' to
;;;; restyle every form in the app at once, and add a branch to `control'
;;;; for a widget of your own. A widget that needs its own coercion also
;;;; needs a `shiso:cast-field-value' method.
;;;;
;;;; The data contract is `shiso:field-context': a plist with
;;;;   :name-string :label :help-text :value :checkedp :errors :requiredp
;;;;   :widget :choices :max-length
;;;; Pass one as the :field prop. Children given to `ac-field' replace
;;;; the control while keeping the label and errors:
;;;;
;;;;   (ac-field :field ctx
;;;;     (input :type "text" :name "title" :class "fancy"))
;;;;
;;;; Every field row carries id="form-row-<name>", so a row is directly
;;;; addressable as an htmx swap target for inline validation.

(defpackage #:<% @var application-name %>/hypermedia/form-components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:s  #:shiso))
  (:import-from #:shiso
                #:ac-csrf-input)
  (:export #:ac-csrf-input
           #:ac-errors
           #:ac-field
           #:ac-fields))

(in-package #:<% @var application-name %>/hypermedia/form-components)

(ah:define-component ac-errors (&key errors class children)
  "A list of ERRORS, or nothing when there are none."
  (declare (ignore children))
  (when errors
    (ah:</> (ul :class class
              (loop :for message :in errors
                    :collect (ah:</> (li message)))))))

(defun control (field)
  "The form control for FIELD, a `shiso:field-context' plist. Its :value is
already formatted for HTML, and is empty for a password."
  (let ((name (getf field :name-string))
        (value (getf field :value))
        (widget (getf field :widget))
        (max-length (getf field :max-length)))
    (case widget
      (:textarea
       (ah:</> (textarea :name name :id name :maxlength max-length value)))
      (:checkbox
       (ah:</> (input :type "checkbox" :name name :id name
                 :checked (getf field :checkedp))))
      (:select
       (ah:</> (select :name name :id name
                 (option :value "" "---")
                 (loop :for choice :in (getf field :choices)
                       :collect (ah:</>
                                 (option :value (getf choice :value)
                                   :selected (getf choice :selectedp)
                                   (getf choice :label)))))))
      (t
       (ah:</> (input :type (case widget
                              ((:email :url :number :date :datetime-local
                                :password :hidden)
                               (string-downcase (symbol-name widget)))
                              (t "text"))
                 :name name :id name
                 ;; A password is never sent back to the page.
                 :value (unless (eq widget :password) value)
                 :maxlength max-length
                 ;; Without a step, browsers reject a time with seconds, and
                 ;; a number with a fraction.
                 :step (cond ((eq widget :datetime-local) "1")
                             ((and (eq widget :number)
                                   (eq (getf field :type) :decimal))
                              "any"))))))))

(ah:define-component ac-field (&key field children)
  "One form field: the wrapper, label, help text and errors around a control.
FIELD is a `shiso:field-context' plist. CHILDREN, when given, replace the
control."
  (let* ((name (getf field :name-string))
         (label-text (getf field :label))
         (help-text (getf field :help-text))
         (errors (getf field :errors))
         (widget (getf field :widget))
         (row-id (concatenate 'string "form-row-" name))
         (wrap-class (if errors "field has-errors" "field"))
         (error-block (ah:</> (ac-errors :class "field-errors" :errors errors)))
         (help-block (when help-text
                       (ah:</> (p :class "help-text" help-text))))
         (input (or children (control field))))
    (case widget
      ;; A hidden input has no label, but its errors must still show.
      (:hidden (ah:</> (<> input error-block)))
      ;; A checkbox's label wraps the control and follows it.
      (:checkbox
       (ah:</> (div :class wrap-class :id row-id
                 (label input " " label-text)
                 help-block
                 error-block)))
      (t
       (ah:</> (div :class wrap-class :id row-id
                 (label :for name label-text)
                 input
                 help-block
                 error-block))))))

(ah:define-component ac-fields (&key changeset children)
  "The errors and fields of CHANGESET, in declaration order. Put them inside
your own <form> with `ac-csrf-input' and a submit button."
  (declare (ignore children))
  (ah:</>
   (<>
     (ac-errors :class "field-errors" :errors (s:non-field-errors changeset))
     (loop :for field :in (s:changeset-field-contexts changeset)
           :collect (ac-field :field field)))))
