(defpackage #:shiso/uploads/validators
  (:use #:cl)
  (:local-nicknames (#:val #:shiso/validators)
                    (#:internal #:shiso/internal))
  (:import-from #:shiso/validators
                #:define-validator)
  (:import-from #:shiso/uploads/upload
                #:uploaded-file
                #:uploaded-file-size
                #:uploaded-file-extension
                #:uploaded-file-content-type
                #:uploaded-file-sniffed-type
                #:sniffable-type-p)
  (:export
   #:max-file-size
   #:min-file-size
   #:allowed-extensions
   #:allowed-content-types
   #:valid-image
   #:format-file-size))

(in-package #:shiso/uploads/validators)

;;;; Validators for uploaded files. Each checks only an UPLOADED-FILE, so a
;;;; field of another type that names one is an error in the code.

(defun format-file-size (bytes)
  "BYTES in words: \"10 MB\", \"1.5 KB\", \"100 bytes\"."
  (flet ((scaled (unit)
           ;; One decimal place, and none when it is a whole number.
           (internal:format-decimal (/ (round (* 10 bytes) unit) 10))))
    (cond ((>= bytes 1048576) (format nil "~A MB" (scaled 1048576)))
          ((>= bytes 1024) (format nil "~A KB" (scaled 1024)))
          (t (format nil "~D byte~:P" bytes)))))

(define-validator max-file-size (value bytes)
  "Return a validator that checks an uploaded file is at most BYTES long."
  :type uploaded-file
  :message-id "validators-max-file-size"
  :i18n-args (:size (format-file-size bytes))
  :message (format nil "The file must be ~A or smaller." (format-file-size bytes))
  (<= (uploaded-file-size value) bytes))

(define-validator min-file-size (value bytes)
  "Return a validator that checks an uploaded file is at least BYTES long."
  :type uploaded-file
  :message-id "validators-min-file-size"
  :i18n-args (:size (format-file-size bytes))
  :message (format nil "The file must be at least ~A." (format-file-size bytes))
  (>= (uploaded-file-size value) bytes))

(val:register-bounds '(min-file-size) '(max-file-size))

(defun normalize-extension (extension)
  (string-downcase (string-left-trim "." extension)))

(define-validator allowed-extensions (value extensions)
  "Return a validator that checks the extension of an uploaded file.
The extension must be one of EXTENSIONS, such as (\"pdf\" \"txt\"). The check
ignores case and a leading dot."
  :type uploaded-file
  :let ((allowed (mapcar #'normalize-extension extensions)))
  :message-id "validators-allowed-extensions"
  :i18n-args (:extensions (format nil "~{~A~^, ~}" allowed))
  :message (format nil "The file must be one of these types: ~{~A~^, ~}." allowed)
  (member (uploaded-file-extension value) allowed :test #'equal))

(defun type-matches-p (type patterns)
  "True when the MIME TYPE is one of PATTERNS, which may end in \"/*\"."
  (and type
       (some (lambda (pattern)
               (if (and (> (length pattern) 2)
                        (string= "/*" pattern :start2 (- (length pattern) 2)))
                   (let ((prefix (subseq pattern 0 (1- (length pattern)))))
                     (and (>= (length type) (length prefix))
                          (string= prefix type :end2 (length prefix))))
                   (string= pattern type)))
             patterns)
       t))

(defparameter *container-types* '("application/zip" "application/xml")
  "Types that the first bytes name for many formats: a .docx is a ZIP file.")

(defun checkable-by-sniffing-p (type)
  "True when the first bytes of a file of the declared TYPE would show it, so
that a file which does not show it can't be that type. A raster image is such
a file. SVG is not: it is text."
  (or (sniffable-type-p type)
      (and (> (length type) 6)
           (string= "image/" type :end2 6)
           (string/= type "image/svg+xml"))))

(defun content-type-allowed-p (upload patterns sniff)
  "True when UPLOAD's type is among PATTERNS. With SNIFF, that is the type its
first bytes show, so a header cannot claim another.

When the bytes show no type, or only a container such as ZIP or XML, the
declared type decides, unless it is a type that the bytes would show. A script
declared as a PDF, or a ZIP file declared as a JPEG, fails."
  (let ((declared (uploaded-file-content-type upload))
        (sniffed (and sniff (uploaded-file-sniffed-type upload))))
    (cond ((not sniff) (type-matches-p declared patterns))
          ((and sniffed (not (member sniffed *container-types* :test #'string=)))
           (type-matches-p sniffed patterns))
          (t (or (and sniffed (type-matches-p sniffed patterns))
                 (and declared
                      (not (checkable-by-sniffing-p declared))
                      (type-matches-p declared patterns)))))))

(define-validator allowed-content-types (value types &key (sniff t))
  "Return a validator that checks the MIME type of an uploaded file.
The type must be one of TYPES, such as (\"application/pdf\" \"image/*\"). With
SNIFF, true by default, the type that the first bytes show counts, when they
show one. A header then cannot claim a PDF for a script."
  :type uploaded-file
  :let ((patterns (mapcar #'string-downcase types)))
  :message-id "validators-allowed-content-types"
  :i18n-args (:types (format nil "~{~A~^, ~}" patterns))
  :message (format nil "The file must be one of these types: ~{~A~^, ~}." patterns)
  (content-type-allowed-p value patterns sniff))

(defparameter *image-formats*
  '((:jpeg . "image/jpeg") (:png . "image/png") (:gif . "image/gif")
    (:webp . "image/webp") (:avif . "image/avif") (:tiff . "image/tiff")
    (:heif . "image/heif") (:heic . "image/heif") (:svg . "image/svg+xml"))
  "The formats VALID-IMAGE knows, and the type each one's first bytes show.")

(defun image-types (formats)
  (mapcar (lambda (format)
            (or (cdr (assoc format *image-formats*))
                (error "VALID-IMAGE does not know the format ~S. It knows ~
~{~S~^, ~}." format (mapcar #'car *image-formats*))))
          formats))

(define-validator valid-image (value &key (formats '(:jpeg :png :gif :webp :avif)))
  "Return a validator that checks an uploaded file is an image.
It reads the first bytes, not the name or the declared type. FORMATS are
:jpeg, :png, :gif, :webp, :avif, :tiff, :heif and :svg. SVG can carry
scripts, so it is not among the defaults."
  :type uploaded-file
  :let ((types (image-types formats)))
  :message-id "validators-valid-image"
  :i18n-args (:formats (format nil "~{~(~A~)~^, ~}" formats))
  :message (format nil "Upload a valid image: ~{~(~A~)~^, ~}." formats)
  (member (uploaded-file-sniffed-type value) types :test #'equal))
