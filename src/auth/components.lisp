(defpackage #:shiso/auth/components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:cs #:shiso/changesets)
                    (#:i18n #:shiso/i18n))
  (:import-from #:shiso/components
                #:ac-csrf-input)
  (:export
   #:ac-auth-page
   #:ac-auth-errors
   #:ac-auth-field
   #:ac-auth-form))

(in-package #:shiso/auth/components)

(ah:define-component ac-auth-page (&key title children)
  (ah:</>
   (html :lang (i18n:locale-html-lang (i18n:current-locale))
     (head
       (meta :charset "utf-8")
       (meta :name "viewport" :content "width=device-width, initial-scale=1")
       (title title))
     (body
       (main :class "auth-page"
         (div :class "auth-form"
           (h1 title)
           children))))))

(ah:define-component ac-auth-errors (&key errors class children)
  (declare (ignore children))
  (when errors
    (ah:</> (ul :class class
              (loop :for message :in errors
                    :collect (ah:</> (li message)))))))

(defun input-type (widget)
  "The type= of the <input> for WIDGET. An unlisted widget, such as
:TEXT-INPUT, is a text input."
  (case widget
    ((:password :email :hidden :url :number :date :datetime-local)
     (string-downcase (symbol-name widget)))
    (t "text")))

(ah:define-component ac-auth-field (&key field children)
  "One labeled input. FIELD is a plist from SHISO:FIELD-CONTEXT. A password's
:VALUE is always empty, so a submitted password never returns to the page."
  (declare (ignore children))
  (let ((name (getf field :name-string))
        (errors (getf field :errors)))
    (ah:</>
     (div :class (if errors "form-group has-errors" "form-group")
       :id (concatenate 'string "form-row-" name)
       (label :for name (getf field :label))
       (input :type (input-type (getf field :widget))
         :name name :id name
         :value (getf field :value)
         :maxlength (getf field :max-length))
       (ac-auth-errors :class "field-errors" :errors errors)))))

(ah:define-component ac-auth-form (&key changeset action submit-label children)
  (declare (ignore children))
  (ah:</>
   (<>
     (ac-auth-errors :class "errors" :errors (cs:non-field-errors changeset))
     (form :action action :method "POST"
       (ac-csrf-input)
       (loop :for field :in (cs:changeset-field-contexts changeset)
             :collect (ac-auth-field :field field))
       (button :type "submit" submit-label)))))
