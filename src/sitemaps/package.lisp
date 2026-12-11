(defpackage #:shiso/sitemaps
  (:use #:cl)
  (:local-nicknames (#:routing #:shiso/routing)
                    (#:utils #:shiso/utils)
                    (#:errors #:shiso/errors)
                    (#:requests #:shiso/requests)
                    (#:req #:lack/request)
                    (#:settei #:almighty-settei))
  (:export
   ;; Sections
   #:define-sitemap
   #:sitemap
   #:sitemap-name
   #:sitemap-entries
   #:register-sitemap
   #:find-sitemap
   #:remove-sitemap
   #:list-sitemaps
   #:*sitemap-registry*
   #:sitemap-error
   ;; Files
   #:*urls-per-file*
   #:sitemap-origin))

(in-package #:shiso/sitemaps)
