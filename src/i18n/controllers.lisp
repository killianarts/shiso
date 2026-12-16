(in-package #:shiso/i18n)

(defun add-set-cookie (response locale)
  (destructuring-bind (status headers body) response
    (list status
          (append (list :set-cookie (set-language-cookie-header locale))
                  headers)
          body)))

(defun set-language ()
  "POST /set-language — persist LANGUAGE in a cookie and redirect."
  (unless (utils:post-request-p)
    (errors:abort-with 405 :allowed '(:post)))
  (let* ((params (utils:parse-body-params))
         (raw (cdr (assoc :language params)))
         (available (available-locales))
         (locale (and raw (match-available (canonicalize-locale raw) available)))
         (next (utils:safe-next-url (cdr (assoc :next params)))))
    (unless locale
      (setf locale (current-locale)))
    (add-set-cookie (utils:redirect-response (or next "/")) locale)))
