(defpackage #:shiso/models/metadata
  (:use #:cl)
  (:export
   ;; Slot metadata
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
   ;; Model metadata
   #:model-metadata
   #:make-model-metadata
   #:model-metadata-class
   #:model-metadata-fields
   #:model-metadata-purges))

(in-package #:shiso/models/metadata)

(defstruct slot-metadata
  "Metadata for a single model field, extracted from define-model slot options."
  name          ; symbol -- the slot name
  col-type      ; Mito column type, e.g. (:varchar 200), :text, :integer
  verbose-name  ; string -- human-readable label, or nil (auto-derived from name)
  help-text     ; string -- help text for forms, or nil
  validators    ; list of validator designators
  choices       ; alist of (keyword . "Display Label") pairs, or nil
  (blankp nil)  ; t = field may be blank; nil = required
  (editablep t) ; nil = excluded from forms entirely
  widget        ; keyword override for rendering (:textarea, :hidden, etc.)
  foreign-key   ; string -- target model name for FK columns, or nil
  upload-to)    ; string -- key prefix for a :file field, such as "avatars/", or nil

(defstruct model-metadata
  "Metadata for a model: its CLOS class and ordered field definitions."
  class         ; the CLOS class object
  fields        ; list of slot-metadata, in declaration order
  purges)       ; list of CDN cache tags to purge when a record is saved or deleted
