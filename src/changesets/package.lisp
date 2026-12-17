(defpackage #:shiso/changesets
  (:use #:cl)
  (:import-from #:shiso/changesets/fields
                #:changeset-field
                #:make-changeset-field
                #:changeset-field-name
                #:changeset-field-type
                #:changeset-field-requiredp
                #:changeset-field-max-length
                #:changeset-field-choices
                #:changeset-field-validators
                #:changeset-field-widget
                #:changeset-field-label
                #:changeset-field-label-id
                #:changeset-field-help-text
                #:changeset-field-help-id
                #:changeset-field-default
                #:changeset-field-model-slot
                #:changeset-field-upload-to
                #:changeset-field-foreign-key
                #:cast-field-value
                #:invalid-value
                #:invalid-value-error
                #:invalid-value-message
                #:resolve-widget
                #:register-widget-type
                #:widget-type
                #:choice-value-string)
  (:import-from #:shiso/changesets/changeset
                #:changeset
                #:define-changeset
                #:changeset-defined-p
                #:cast
                #:make-model-changeset
                #:changeset-fields
                #:changeset-data
                #:changeset-submitted-p
                #:changeset-validated-p
                #:changeset-instance
                #:changeset-model-name
                #:find-changeset-field
                #:validate-changeset
                #:changeset-validp
                #:changeset-errors
                #:add-error
                #:field-errors
                #:non-field-errors
                #:cleaned-value)
  (:import-from #:shiso/changesets/persist
                #:save-changeset)
  (:import-from #:shiso/changesets/context
                #:field-context
                #:changeset-field-contexts
                #:changeset-multipart-p
                #:request-params)
  (:export
   ;; Definition and construction
   #:changeset
   #:define-changeset
   #:changeset-defined-p
   #:cast
   #:make-model-changeset
   ;; State
   #:changeset-fields
   #:changeset-data
   #:changeset-submitted-p
   #:changeset-validated-p
   #:changeset-instance
   #:changeset-model-name
   ;; Validation
   #:validate-changeset
   #:changeset-validp
   #:changeset-errors
   #:add-error
   #:field-errors
   #:non-field-errors
   #:cleaned-value
   ;; Persistence
   #:save-changeset
   ;; Render context (headless)
   #:field-context
   #:changeset-field-contexts
   #:changeset-multipart-p
   #:request-params
   #:resolve-widget
   #:choice-value-string
   ;; Fields
   #:changeset-field
   #:make-changeset-field
   #:find-changeset-field
   #:changeset-field-name
   #:changeset-field-type
   #:changeset-field-requiredp
   #:changeset-field-max-length
   #:changeset-field-choices
   #:changeset-field-validators
   #:changeset-field-widget
   #:changeset-field-label
   #:changeset-field-label-id
   #:changeset-field-help-text
   #:changeset-field-help-id
   #:changeset-field-default
   #:changeset-field-model-slot
   #:changeset-field-upload-to
   #:changeset-field-foreign-key
   ;; Custom field types
   #:cast-field-value
   #:invalid-value
   #:invalid-value-error
   #:invalid-value-message
   #:register-widget-type
   #:widget-type))
