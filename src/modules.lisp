(defpackage #:shiso/modules
  (:use #:cl)
  (:export
   #:module
   #:module-routes
   #:module-prefix
   #:module-static-root
   #:module-locale-root
   #:module-guard
   #:*module-registry*
   #:register-module
   #:get-module
   #:registered-prefix
   #:*request-module-prefixes*
   #:effective-module-prefix))

(in-package #:shiso/modules)

(defclass module (lack/component::lack-component)
  ((routes :initarg :routes :accessor module-routes)
   (prefix :initarg :prefix :accessor module-prefix :initform "")
   (static-root :initarg :static-root :accessor module-static-root :initform nil)
   (locale-root :initarg :locale-root :accessor module-locale-root :initform nil)
   (guard :initarg :guard :accessor module-guard :initform nil)))

(defvar *module-registry* (make-hash-table :test 'eq)
  "Global registry of defined modules, keyed by module name (keyword).")

(defvar *request-module-prefixes* nil
  "Alist of (module-keyword . prefix) bound dynamically per request by mount
middleware so concurrent requests to a module mounted at multiple prefixes
never race on its shared MODULE-PREFIX slot.")

(defun register-module (name module)
  (setf (gethash name *module-registry*) module))

(defun get-module (name)
  (or (gethash name *module-registry*)
      (error "Module ~A is not registered." name)))

(defun registered-prefix (name)
  "The mount prefix of the module registered as NAME, or \"\" when none is.
DEFINE-MODULE gives a re-defined module the prefix of the one it replaces."
  (let ((module (gethash name *module-registry*)))
    (if module (module-prefix module) "")))

(defun effective-module-prefix (name module)
  "The mount prefix of MODULE (registered under NAME) for the current
request: the dynamic mount override if active, otherwise (MODULE-PREFIX MODULE)."
  (let ((override (assoc name *request-module-prefixes* :test #'eq)))
    (if override
        (cdr override)
        (module-prefix module))))
