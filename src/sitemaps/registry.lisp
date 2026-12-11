(in-package #:shiso/sitemaps)

;;;; Sections of the sitemap: what each lists, and the registry the
;;;; module reads on each request.

(define-condition sitemap-error (error)
  ((section :initarg :section :reader sitemap-error-section)
   (message :initarg :message :reader sitemap-error-message))
  (:report (lambda (condition stream)
             (format stream "The sitemap section ~A: ~A"
                     (sitemap-error-section condition)
                     (sitemap-error-message condition))))
  (:documentation "A section can't list its pages: a route name that names no
route, say, or a location that isn't a path."))

(defun section-error (sitemap format-control &rest format-arguments)
  (error 'sitemap-error
         :section (sitemap-name sitemap)
         :message (apply #'format nil format-control format-arguments)))

(defclass sitemap ()
  ((name :initarg :name :reader sitemap-name
         :documentation "The section's name, a lowercase string: its file is
/sitemap-NAME.xml.")
   (documentation :initarg :documentation :initform nil
                  :reader sitemap-documentation)
   (routes :initarg :routes :initform nil :reader sitemap-routes
           :documentation "Route names, each \"module:name\" or a list
(\"module:name\" . PARAMETERS).")
   (items :initarg :items :initform nil :reader sitemap-items
          :documentation "A function of no arguments returning the records
to list.")
   (location :initarg :location :initform nil :reader sitemap-location
             :documentation "A function from a record to its path.")
   (lastmod :initarg :lastmod :initform nil :reader sitemap-lastmod
            :documentation "A function from a record to the time it last
changed, or NIL.")
   (order :initform 0 :accessor sitemap-order
          :documentation "Its place in the index: the order sections were
first registered."))
  (:documentation "One section of the sitemap. Make one with DEFINE-SITEMAP, or
subclass it, specialize SITEMAP-ENTRIES and call REGISTER-SITEMAP."))

(defgeneric sitemap-entries (sitemap)
  (:documentation "A list of (PATH LASTMOD) for SITEMAP's pages. PATH is a path
on the site, as SHISO:URL returns it. LASTMOD is a LOCAL-TIME:TIMESTAMP, a
universal time or NIL."))

(defun route-path (sitemap spec)
  "The path of SPEC, a route name or (NAME . PARAMETERS), from SITEMAP."
  (destructuring-bind (name &rest parameters) (if (listp spec) spec (list spec))
    (let ((route (utils:find-named-route name)))
      (unless route
        (section-error sitemap "no route is named ~S." name))
      (let ((missing (loop for key in (utils:route-parameter-names route)
                           unless (getf parameters key) collect key)))
        (when missing
          (section-error sitemap "the route ~S needs ~{~S~^, ~}. Give it as (~S~{ ~S ...~})."
                         name missing name missing)))
      (apply #'utils:url name parameters))))

(defun record-path (sitemap record)
  (let ((path (funcall (sitemap-location sitemap) record)))
    (unless (and (stringp path) (plusp (length path)) (char= (char path 0) #\/))
      (section-error sitemap "its location function returned ~S for ~S, not a path starting with /."
                     path record))
    path))

(defmethod sitemap-entries ((sitemap sitemap))
  (if (sitemap-routes sitemap)
      (loop for spec in (sitemap-routes sitemap)
            collect (list (route-path sitemap spec) nil))
      (let ((lastmod (sitemap-lastmod sitemap)))
        (map 'list (lambda (record)
                     (list (record-path sitemap record)
                           (and lastmod (funcall lastmod record))))
             (funcall (sitemap-items sitemap))))))

;;; The registry

(defvar *sitemap-registry* (make-hash-table :test 'equal)
  "The sitemap's sections, keyed by name, a lowercase string.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun section-name (name)
    "NAME, a string or symbol, as a section's name: a lowercase string."
    (etypecase name
      (string (string-downcase name))
      (symbol (string-downcase (symbol-name name))))))

(defun all-sitemaps ()
  (loop for sitemap being the hash-values of *sitemap-registry* collect sitemap))

(defun register-sitemap (sitemap)
  "Add SITEMAP to the sitemap, replacing any section of the same name, which
keeps its place in the index. Returns SITEMAP."
  (let ((old (gethash (sitemap-name sitemap) *sitemap-registry*)))
    (setf (sitemap-order sitemap)
          (if old
              (sitemap-order old)
              (1+ (reduce #'max (all-sitemaps) :key #'sitemap-order :initial-value 0))))
    (setf (gethash (sitemap-name sitemap) *sitemap-registry*) sitemap)))

(defun find-sitemap (name)
  "The section named NAME, a string or symbol, or NIL."
  (values (gethash (section-name name) *sitemap-registry*)))

(defun remove-sitemap (name)
  "Take the section named NAME out of the sitemap."
  (remhash (section-name name) *sitemap-registry*))

(defun list-sitemaps ()
  "Every section, in the order they were first registered."
  (sort (all-sitemaps) #'< :key #'sitemap-order))

(defmacro define-sitemap (name &body options)
  "Define a section of the sitemap, served as /sitemap-NAME.xml and listed in
/sitemap.xml. NAME is an unquoted symbol. A docstring may come first.

For pages with fixed URLs, name their routes:

  (shiso:define-sitemap pages
    \"The site's fixed pages.\"
    :routes (\"pages:home\" \"pages:about\" (\"polls:detail\" :id 1)))

For pages backed by records, give three functions. :ITEMS returns the
records, :LOCATION a record's path, and :LASTMOD, optionally, the time it
last changed:

  (shiso:define-sitemap questions
    :items (lambda () (mito:select-dao 'question))
    :location (lambda (question)
                (shiso:url \"polls:detail\" :id (mito:object-id question)))
    :lastmod #'mito:object-updated-at)

ROUTES isn't evaluated; ITEMS, LOCATION and LASTMOD are. Re-evaluating the
form replaces the section; the next request sees it."
  (let ((documentation (when (stringp (first options)) (first options)))
        (options (if (stringp (first options)) (rest options) options)))
    (destructuring-bind (&key (routes nil routesp) items location lastmod) options
      (cond ((and routesp (or items location lastmod))
             (error "DEFINE-SITEMAP ~S: give either :ROUTES, or :ITEMS and :LOCATION, not both."
                    name))
            ((and routesp (not (listp routes)))
             (error "DEFINE-SITEMAP ~S: :ROUTES is a list of route names, not ~S."
                    name routes))
            ((and (not routesp) (not (and items location)))
             (error "DEFINE-SITEMAP ~S: give :ROUTES, or both :ITEMS and :LOCATION."
                    name)))
      `(progn
         (register-sitemap
          (make-instance 'sitemap
                         :name ,(section-name name)
                         :documentation ,documentation
                         :routes ',routes
                         :items ,items
                         :location ,location
                         :lastmod ,lastmod))
         ',name))))
