(defpackage #:shiso/uploads/routes
  (:use #:cl)
  (:local-nicknames (#:routing #:shiso/routing)
                    (#:serve #:shiso/uploads/serve))
  (:export
   #:serve-upload))

(in-package #:shiso/uploads/routes)

;;;; The module that serves public uploads. An application mounts it
;;;; explicitly, so that private files are never served by default:
;;;;
;;;;   (:modules ("/media" shiso-uploads :sessions nil) ...)

(defun serve-upload (&optional splat)
  "GET /media/<key>: send the stored file. SPLAT is the part of the path after
the mount, which MyWay gives as a list."
  (serve:file-response (if (listp splat) (or (first splat) "") splat)))

(routing:define-module shiso-uploads
  (:urls
   (:GET "/*" 'serve-upload "serve")))
