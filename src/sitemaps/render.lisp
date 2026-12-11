(in-package #:shiso/sitemaps)

;;;; Writing the sitemap index and each section's urlset, as the protocol at
;;;; https://www.sitemaps.org/protocol.html describes them.

(defvar *urls-per-file* 50000
  "The most URLs one sitemap file lists. The protocol allows 50,000; a section
with more is served in pages, /sitemap-NAME.xml?p=2 and so on.")

(defun sitemap-origin ()
  "The scheme and host every URL in the sitemap starts with: the
:shiso/site-origin setting. It ignores the request's host, so the sitemap
names the canonical host. Without the setting, SHISO:SITE-ORIGIN."
  (or (settei:setting :shiso/site-origin)
      (utils:site-origin)))

(defun write-xml-escaped (string stream)
  "Write STRING to STREAM with XML's five special characters escaped."
  (loop for char across string
        do (case char
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\> (write-string "&gt;" stream))
             (#\' (write-string "&apos;" stream))
             (#\" (write-string "&quot;" stream))
             (t (write-char char stream)))))

(defun lastmod-timestamp (lastmod)
  "LASTMOD, a LOCAL-TIME:TIMESTAMP, a universal time or NIL, as a timestamp."
  (etypecase lastmod
    (null nil)
    (local-time:timestamp lastmod)
    (integer (local-time:universal-to-timestamp lastmod))))

(defun latest (lastmods)
  "The latest of LASTMODS as a timestamp, ignoring NILs; NIL if all are."
  (let ((latest nil))
    (dolist (lastmod lastmods latest)
      (let ((timestamp (lastmod-timestamp lastmod)))
        (when (and timestamp (or (null latest) (local-time:timestamp> timestamp latest)))
          (setf latest timestamp))))))

(defparameter +w3c-datetime+
  '((:year 4) #\- (:month 2) #\- (:day 2) #\T
    (:hour 2) #\: (:min 2) #\: (:sec 2) :gmt-offset-or-z)
  "A W3C datetime to the second, as 2026-12-10T03:04:05Z.")

(defun write-lastmod (lastmod stream)
  (let ((timestamp (lastmod-timestamp lastmod)))
    (when timestamp
      (write-string "<lastmod>" stream)
      (local-time:format-timestring stream timestamp
                                    :format +w3c-datetime+
                                    :timezone local-time:+utc-zone+)
      (write-string "</lastmod>" stream))))

(defun write-entry (element location lastmod stream)
  "Write one <url> or <sitemap> ELEMENT for LOCATION, an absolute URL."
  (format stream "<~A><loc>" element)
  (write-xml-escaped location stream)
  (write-string "</loc>" stream)
  (write-lastmod lastmod stream)
  (format stream "</~A>~%" element))

(defun page-count (entries)
  "How many files ENTRIES fill, at least one."
  (max 1 (ceiling (length entries) *urls-per-file*)))

(defun page-entries (entries page)
  "The entries on PAGE, counted from 1, or NIL past the last."
  (let ((start (* (1- page) *urls-per-file*)))
    (when (< start (length entries))
      (subseq entries start (min (length entries) (+ start *urls-per-file*))))))

(defun section-path (sitemap page)
  "The path of SITEMAP's PAGE: /sitemap-NAME.xml, then ?p=PAGE after the first."
  (let ((path (utils:url "shiso-sitemaps:section" :section (sitemap-name sitemap))))
    (if (= page 1)
        path
        (format nil "~A?p=~D" path page))))

(defun render-urlset (entries &optional (origin (sitemap-origin)))
  "The urlset XML for ENTRIES, a list of (PATH LASTMOD)."
  (with-output-to-string (stream)
    (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
    (format stream "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~%")
    (loop for (path lastmod) in entries
          do (write-entry "url" (concatenate 'string origin path) lastmod stream))
    (format stream "</urlset>~%")))

(defun render-index (sitemaps &optional (origin (sitemap-origin)))
  "The sitemap index XML listing every page of each of SITEMAPS that lists
at least one URL."
  (with-output-to-string (stream)
    (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
    (format stream "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~%")
    (dolist (sitemap sitemaps)
      (let ((entries (sitemap-entries sitemap)))
        (when entries
          (loop for page from 1 to (page-count entries)
                do (write-entry "sitemap"
                                (concatenate 'string origin (section-path sitemap page))
                                (latest (mapcar #'second (page-entries entries page)))
                                stream)))))
    (format stream "</sitemapindex>~%")))
