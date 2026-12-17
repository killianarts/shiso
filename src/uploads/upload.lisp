(defpackage #:shiso/uploads/upload
  (:use #:cl)
  (:local-nicknames (#:req #:lack/request)
                    (#:requests #:shiso/requests))
  (:export
   ;; The uploaded file
   #:uploaded-file
   #:uploaded-file-p
   #:uploaded-file-filename
   #:uploaded-file-original-filename
   #:uploaded-file-extension
   #:uploaded-file-content-type
   #:uploaded-file-sniffed-type
   #:uploaded-file-size
   #:uploaded-file-stream
   ;; Helpers
   #:empty-upload-p
   #:uploaded-file-octets
   #:copy-uploaded-file
   #:make-uploaded-file-from-octets
   #:make-uploaded-file-from-stream
   #:upload-from-parameter
   #:detect-content-type
   #:*sniffable-types*
   #:sniffable-type-p
   #:filename-extension
   #:read-octets
   ;; The request
   #:request-file
   #:request-files))

(in-package #:shiso/uploads/upload)

;;;; What a request uploads: an UPLOADED-FILE for each file part of a
;;;; multipart form, with the facts a validator needs and a stream to read it.

(defstruct (uploaded-file (:constructor %make-uploaded-file) (:copier nil))
  "A file that a request uploaded."
  ;; The name without directories or control characters.
  (filename "" :type string)
  ;; The name as the client sent it.
  (original-filename "" :type string)
  ;; Downcased and alphanumeric, without the dot; or NIL.
  (extension nil :type (or null string))
  ;; What the client said, lowercased and without parameters; or NIL.
  (content-type nil :type (or null string))
  ;; What the first bytes say; or NIL when they match no known format.
  (sniffed-type nil :type (or null string))
  (size 0 :type (integer 0))
  ;; A binary input stream, at byte 0 until someone reads it.
  (stream nil))

(defmethod print-object ((upload uploaded-file) stream)
  (print-unreadable-object (upload stream :type t)
    (format stream "~S ~D byte~:P" (uploaded-file-filename upload)
            (uploaded-file-size upload))))

;;; ----------------------------------------------------------------------
;;; Facts about the upload.

(defun sanitize-filename (name)
  "NAME without directories, control characters and surrounding spaces. A
browser sends the base name, but a client may send anything."
  (let* ((name (or name ""))
         (slash (position-if (lambda (char) (member char '(#\/ #\\))) name
                             :from-end t))
         (base (if slash (subseq name (1+ slash)) name)))
    (string-trim " " (remove-if (lambda (char)
                                  (or (< (char-code char) 32)
                                      (= (char-code char) 127)))
                                base))))

(defun filename-extension (filename)
  "The extension of FILENAME, downcased, when it is only letters and digits."
  (let ((dot (position #\. filename :from-end t)))
    (when (and dot (plusp dot) (< (1+ dot) (length filename)))
      (let ((extension (subseq filename (1+ dot))))
        (when (every (lambda (char)
                       (and (< (char-code char) 128) (alphanumericp char)))
                     extension)
          (string-downcase extension))))))

(defun normalize-content-type (type)
  "TYPE, a Content-Type, lowercased and without its parameters, or NIL."
  (when (stringp type)
    (let ((clean (string-downcase (string-trim " " (subseq type 0 (position #\; type))))))
      (and (plusp (length clean)) clean))))

(defun stream-octet-count (stream)
  "How many bytes STREAM holds. Leaves it at byte 0."
  (if (typep stream 'file-stream)
      (file-length stream)
      (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
            (count 0))
        (file-position stream 0)
        (loop for read = (read-sequence buffer stream)
              until (zerop read)
              do (incf count read))
        (file-position stream 0)
        count)))

(defun read-octets (stream)
  "The bytes of the binary input STREAM, from where it is to its end."
  (let ((out (flexi-streams:make-in-memory-output-stream))
        (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop for count = (read-sequence buffer stream)
          while (plusp count)
          do (write-sequence buffer out :end count))
    (flexi-streams:get-output-stream-sequence out)))

;;; ----------------------------------------------------------------------
;;; Magic bytes.

(defparameter *sniff-length* 256
  "How many leading bytes DETECT-CONTENT-TYPE reads. The signatures fit in
32. An SVG with an XML prolog needs more to show its <svg> element.")

(defun read-head (source)
  "The first *SNIFF-LENGTH* bytes of SOURCE, a stream or a byte vector."
  (etypecase source
    (vector (subseq source 0 (min *sniff-length* (length source))))
    (stream (file-position source 0)
            (let* ((buffer (make-array *sniff-length* :element-type '(unsigned-byte 8)))
                   (count (read-sequence buffer source)))
              (file-position source 0)
              (subseq buffer 0 count)))))

(defun bytes-at-p (head offset &rest parts)
  "True when HEAD has PARTS at OFFSET. A part is a byte or a string."
  (let ((position offset))
    (dolist (part parts t)
      (if (stringp part)
          (loop for char across part
                do (unless (and (< position (length head))
                                (= (aref head position) (char-code char)))
                     (return-from bytes-at-p nil))
                   (incf position))
          (progn (unless (and (< position (length head))
                              (= (aref head position) part))
                   (return-from bytes-at-p nil))
                 (incf position))))))

(defun ftyp-brands (head)
  "The brands of an ISO base media file's ftyp box in HEAD, as strings. The box
size, in the first four bytes, says where the brands end: the bytes after it
belong to other boxes."
  (let* ((size (if (>= (length head) 4)
                   (+ (ash (aref head 0) 24) (ash (aref head 1) 16)
                      (ash (aref head 2) 8) (aref head 3))
                   0))
         ;; A size of 0 or 1 says "to the end of the file" or "see the long size".
         (end (if (> size 1)
                  (min (length head) 64 size)
                  (min (length head) 64))))
    (loop for start = 8 then (if (= start 8) 16 (+ start 4))
          while (<= (+ start 4) end)
          collect (map 'string #'code-char (subseq head start (+ start 4))))))

(defun sniff-text (head)
  "\"text/html\", \"image/svg+xml\" or \"application/xml\" when HEAD, text,
starts like HTML or XML."
  (let* ((start (if (bytes-at-p head 0 #xEF #xBB #xBF) 3 0))
         (start (or (position-if-not (lambda (byte) (member byte '(9 10 12 13 32)))
                                     head :start start)
                    (length head)))
         (text (string-downcase (map 'string #'code-char (subseq head start)))))
    (cond ((or (eql 0 (search "<!doctype html" text))
               (eql 0 (search "<html" text)))
           "text/html")
          ((eql 0 (search "<svg" text)) "image/svg+xml")
          ((or (eql 0 (search "<?xml" text))
               (eql 0 (search "<!doctype svg" text)))
           (if (search "<svg" text) "image/svg+xml" "application/xml")))))

(defparameter *sniffable-types*
  '("image/jpeg" "image/png" "image/gif" "image/webp" "image/avif" "image/heif"
    "image/tiff" "application/pdf" "text/html")
  "The types that DETECT-CONTENT-TYPE shows for every file of that type. A
file that claims one of these but does not show it is not that type.")

(defun sniffable-type-p (type)
  "True when TYPE is one that the first bytes of a file always show."
  (and type (member type *sniffable-types* :test #'string=) t))

(defun detect-content-type (source)
  "The MIME type that the first bytes of SOURCE, a stream or a byte vector,
show, or NIL when they match no format Shiso knows: JPEG, PNG, GIF, WebP,
AVIF, HEIF, TIFF, PDF, ZIP and SVG or other XML. A stream is read from byte 0
and left there."
  (let ((head (read-head source)))
    (cond
      ((bytes-at-p head 0 #xFF #xD8 #xFF) "image/jpeg")
      ((bytes-at-p head 0 #x89 "PNG" #x0D #x0A #x1A #x0A) "image/png")
      ((or (bytes-at-p head 0 "GIF87a") (bytes-at-p head 0 "GIF89a")) "image/gif")
      ((and (bytes-at-p head 0 "RIFF") (bytes-at-p head 8 "WEBP")) "image/webp")
      ((bytes-at-p head 4 "ftyp")
       (let ((brands (ftyp-brands head)))
         (cond ((intersection brands '("avif" "avis") :test #'string=) "image/avif")
               ((intersection brands '("heic" "heix" "hevc" "heim" "heis" "mif1" "msf1")
                              :test #'string=)
                "image/heif"))))
      ((or (bytes-at-p head 0 "II" 42 0) (bytes-at-p head 0 "MM" 0 42)) "image/tiff")
      ((bytes-at-p head 0 "%PDF-") "application/pdf")
      ((bytes-at-p head 0 "PK" 3 4) "application/zip")
      ((bytes-at-p head 0 "PK" 5 6) "application/zip")
      (t (sniff-text head)))))

;;; ----------------------------------------------------------------------
;;; Making one.

(defun make-uploaded-file-from-stream (stream &key filename content-type)
  "An UPLOADED-FILE that reads STREAM, a binary input stream that can
FILE-POSITION. FILENAME is the name the client gave, and CONTENT-TYPE what it
said the file is."
  (let* ((original (or filename ""))
         (clean (sanitize-filename original)))
    (%make-uploaded-file :filename clean
                         :original-filename original
                         :extension (filename-extension clean)
                         :content-type (normalize-content-type content-type)
                         :sniffed-type (detect-content-type stream)
                         :size (stream-octet-count stream)
                         :stream stream)))

(defun make-uploaded-file-from-octets (octets &key filename content-type)
  "An UPLOADED-FILE holding OCTETS, for tests and the REPL."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (make-uploaded-file-from-stream
     (flexi-streams:make-in-memory-input-stream octets)
     :filename filename :content-type content-type)))

(defun upload-from-parameter (value)
  "The UPLOADED-FILE that VALUE, a request parameter, stands for, or NIL when
it is no file. Lack makes a file part (stream filename content-type)."
  (cond ((uploaded-file-p value) value)
        ((and (consp value) (streamp (first value)))
         (destructuring-bind (stream &optional filename content-type) value
           (make-uploaded-file-from-stream stream
                                           :filename filename
                                           :content-type content-type)))))

(defun empty-upload-p (upload)
  "True when UPLOAD is NIL, or has no bytes and no filename.
A browser sends such a part for a file control that no one used."
  (or (null upload)
      (and (uploaded-file-p upload)
           (zerop (uploaded-file-size upload))
           (string= "" (uploaded-file-original-filename upload)))))

;;; ----------------------------------------------------------------------
;;; Reading one.

(defun uploaded-file-octets (upload)
  "All the bytes of UPLOAD, as a vector. The stream is left at byte 0."
  (let ((stream (uploaded-file-stream upload))
        (octets (make-array (uploaded-file-size upload)
                            :element-type '(unsigned-byte 8))))
    (file-position stream 0)
    (read-sequence octets stream)
    (file-position stream 0)
    octets))

(defun copy-uploaded-file (upload destination)
  "Copy the bytes of UPLOAD to DESTINATION, a binary output stream or a
pathname, in 64 KiB pieces. The stream of UPLOAD is left at byte 0. Return
DESTINATION."
  (flet ((copy (out)
           (let ((in (uploaded-file-stream upload))
                 (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
             (file-position in 0)
             (loop for count = (read-sequence buffer in)
                   while (plusp count)
                   do (write-sequence buffer out :end count))
             (file-position in 0))))
    (if (streamp destination)
        (copy destination)
        (with-open-file (out destination :direction :output
                                         :element-type '(unsigned-byte 8)
                                         :if-exists :supersede)
          (copy out)))
    destination))

;;; ----------------------------------------------------------------------
;;; The request.

(defun request-uploads (name request)
  (unless request
    (error "REQUEST-FILE and REQUEST-FILES need a request: call them in a ~
controller, or pass one."))
  (let ((wanted (string name))
        (found '()))
    (dolist (pair (req:request-body-parameters request) (nreverse found))
      (when (and (stringp (car pair)) (string-equal (car pair) wanted))
        (let ((upload (upload-from-parameter (cdr pair))))
          (when (and upload (not (empty-upload-p upload)))
            (push upload found)))))))

(defun request-file (name &optional (request requests:*request*))
  "The first non-empty file that REQUEST uploaded under NAME, a string or a
symbol, without regard to case, as an UPLOADED-FILE. NIL when there is none:
a browser sends an empty part for a file control that no one used."
  (first (request-uploads name request)))

(defun request-files (name &optional (request requests:*request*))
  "Every non-empty file that REQUEST uploaded under NAME, in the order they
came, as UPLOADED-FILE objects."
  (request-uploads name request))
