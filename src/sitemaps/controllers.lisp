(in-package #:shiso/sitemaps)

(defun sitemap-index ()
  "GET /sitemap.xml: the sitemap index, listing every section's files."
  (utils:xml-response (render-index (list-sitemaps))))

(defun requested-page ()
  "The ?p= of the current request as a positive integer: 1 without one, NIL
when it isn't one."
  (let ((raw (cdr (assoc "p" (req:request-query-parameters requests:*request*)
                         :test #'string=))))
    (if (null raw)
        1
        (let ((page (ignore-errors (parse-integer raw))))
          (and page (plusp page) page)))))

(defun sitemap-section (section)
  "GET /sitemap-SECTION.xml?p=PAGE: one page of a section's URLs."
  (let* ((sitemap (or (find-sitemap section)
                      (errors:abort-with 404 :message "No sitemap section has that name.")))
         (page (or (requested-page)
                   (errors:abort-with 404 :message "That isn't a page number.")))
         (entries (sitemap-entries sitemap))
         (on-page (page-entries entries page)))
    (when (and (null on-page) (> page 1))
      (errors:abort-with 404 :message "The section has fewer pages."))
    (utils:xml-response (render-urlset on-page))))
