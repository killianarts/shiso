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
  (let* ((params (lack/request:request-body-parameters shiso/requests:*request*))
         (raw (cdr (assoc "language" params :test #'string-equal)))
         (locale (and (stringp raw) (match-available raw (available-locales))))
         (next (utils:safe-next-url (cdr (assoc "next" params :test #'string-equal)))))
    (unless locale
      (setf locale (current-locale)))
    (add-set-cookie (utils:redirect-response (or next "/")) locale)))
