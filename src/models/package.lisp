(defpackage #:shiso/models
  (:use #:cl)
  (:import-from #:shiso/models/metadata
                #:slot-metadata
                #:make-slot-metadata
                #:slot-metadata-name
                #:slot-metadata-col-type
                #:slot-metadata-verbose-name
                #:slot-metadata-help-text
                #:slot-metadata-validators
                #:slot-metadata-choices
                #:slot-metadata-blankp
                #:slot-metadata-editablep
                #:slot-metadata-widget
                #:slot-metadata-foreign-key
                #:slot-metadata-upload-to
                #:model-metadata
                #:make-model-metadata
                #:model-metadata-class
                #:model-metadata-fields)
  (:import-from #:shiso/models/registry
                #:*model-registry*
                #:register-model
                #:nullable-col-type-p
                #:unwrap-col-type
                #:column-value-type
                #:column-length
                #:get-model-name
                #:model-fields
                #:model-field
                #:model-class
                #:model-purges
                #:all-models
                #:field-name
                #:field-col-type
                #:field-verbose-name
                #:field-help-text
                #:field-validators
                #:field-choices
                #:field-blankp
                #:field-editablep
                #:field-widget
                #:field-foreign-key
                #:field-upload-to
                #:record-label)
  (:import-from #:shiso/models/field-types
                #:*field-types*
                #:define-field-type
                #:expand-field-type)
  (:import-from #:shiso/models/define-model
                #:define-model)
  (:import-from #:shiso/models/shortcuts
                #:get-or-404
                #:found-or-404)
  (:export
   ;; Shortcuts
   #:get-or-404
   #:found-or-404
   ;; Structs
   #:slot-metadata
   #:make-slot-metadata
   #:slot-metadata-name
   #:slot-metadata-col-type
   #:slot-metadata-verbose-name
   #:slot-metadata-help-text
   #:slot-metadata-validators
   #:slot-metadata-choices
   #:slot-metadata-blankp
   #:slot-metadata-editablep
   #:slot-metadata-widget
   #:slot-metadata-foreign-key
   #:slot-metadata-upload-to
   #:model-metadata
   #:make-model-metadata
   #:model-metadata-class
   #:model-metadata-fields
   ;; Registry
   #:*model-registry*
   #:register-model
   #:get-model-name
   ;; Column types
   #:nullable-col-type-p
   #:unwrap-col-type
   #:column-value-type
   #:column-length
   ;; Introspection
   #:model-fields
   #:model-field
   #:model-class
   #:model-purges
   #:all-models
   ;; Field readers
   #:field-name
   #:field-col-type
   #:field-verbose-name
   #:field-help-text
   #:field-validators
   #:field-choices
   #:field-blankp
   #:field-editablep
   #:field-widget
   #:field-foreign-key
   #:field-upload-to
   ;; Display
   #:record-label
   ;; Field types
   #:*field-types*
   #:define-field-type
   #:expand-field-type
   ;; Macro
   #:define-model))
