(in-package #:shiso/sitemaps)

;;; Mount at "": a sitemap lists only URLs at or below its own path.
(routing:define-module shiso-sitemaps
  (:urls
   (:GET "/sitemap.xml"          'sitemap-index   "index")
   (:GET "/sitemap-:section.xml" 'sitemap-section "section")))
