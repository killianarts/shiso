(defpackage #:shiso/modules
  (:use #:cl)
  (:local-nicknames (#:internal #:shiso/internal))
  (:export
   #:module
   #:module-routes
   #:module-prefix
   #:module-static-root
   #:module-locale-root
   #:effective-module-static-root
   #:effective-module-locale-root
   #:module-guard
   #:module-cache
   #:module-rate-limit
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
   ;; The same directories relative to the project's root, for a program that
   ;; runs where the ones above don't exist.
   (static-relative :initarg :static-relative :reader module-static-relative :initform nil)
   (locale-relative :initarg :locale-relative :reader module-locale-relative :initform nil)
   (guard :initarg :guard :accessor module-guard :initform nil)
   ;; A cache policy spec, as for define-module's :cache option, or NIL.
   (cache :initarg :cache :accessor module-cache :initform nil)
   ;; A rate-limit spec, as for define-module's :rate-limit option, or NIL.
   (rate-limit :initarg :rate-limit :accessor module-rate-limit :initform nil)))

(defun effective-module-static-root (module)
  "MODULE's static/ directory on this machine, or NIL."
  (internal:resolve-existing-directory (module-static-root module)
                                       (module-static-relative module)))

(defun effective-module-locale-root (module)
  "MODULE's locale/ directory on this machine, or NIL."
  (internal:resolve-existing-directory (module-locale-root module)
                                       (module-locale-relative module)))

(internal:define-registry
  :var *module-registry*
  :documentation "Global registry of defined modules, keyed by module name (keyword)."
  :register-fn register-module
  :find-fn get-module
  :not-found-message "Module ~A is not registered.")

(defvar *request-module-prefixes* nil
  "Alist of (module-keyword . prefix) bound dynamically per request by mount
middleware so concurrent requests to a module mounted at multiple prefixes
never race on its shared MODULE-PREFIX slot.")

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
