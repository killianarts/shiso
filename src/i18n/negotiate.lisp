(in-package #:shiso/i18n)

(defun parse-qvalue (string)
  "Parse an HTTP Accept-Language qvalue (0.0-1.0) without invoking the Lisp
reader. Returns 0.0 for malformed or out-of-range values."
  (let* ((s (string-trim '(#\Space #\Tab) string))
         (len (length s)))
    (when (zerop len)
      (return-from parse-qvalue 0.0))
    (let* ((dot (position #\. s))
           (int-str (if dot (subseq s 0 dot) s))
           (fraction (if dot (subseq s (1+ dot)) ""))
           ;; HTTP allows three digits. More could overflow a float.
           (frac-str (subseq fraction 0 (min 3 (length fraction)))))
      (if (and (or (plusp (length int-str)) (plusp (length frac-str)))
               (every (lambda (c) (char<= #\0 c #\9)) int-str)
               (<= (length int-str) 1)
               (every (lambda (c) (char<= #\0 c #\9)) fraction))
          (let* ((whole (if (plusp (length int-str))
                            (parse-integer int-str)
                            0))
                 (frac (if (plusp (length frac-str))
                           (/ (float (parse-integer frac-str) 1.0)
                              (expt 10.0 (length frac-str)))
                           0.0))
                 (val (+ whole frac)))
            (if (<= 0.0 val 1.0) val 0.0))
          0.0))))

(defun parse-accept-language (header)
  "Parse an Accept-Language header into a list of (tag . q) sorted by q
descending. A tag is a lowercase string, such as \"en-us\". HEADER may be NIL."
  (unless (and header (plusp (length header)))
    (return-from parse-accept-language nil))
  (let ((parts (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                       (uiop:split-string header :separator ",")))
        (result '()))
    (dolist (part parts)
      (when (plusp (length part))
        (let* ((semi (position #\; part))
               (tag (string-trim '(#\Space #\Tab)
                                 (if semi (subseq part 0 semi) part)))
               (q 1.0))
          (when (and semi (< (1+ semi) (length part)))
            (let ((rest (string-trim '(#\Space #\Tab) (subseq part (1+ semi)))))
              (when (and (> (length rest) 2)
                         (char-equal (char rest 0) #\q)
                         (char= (char rest 1) #\=))
                (setf q (parse-qvalue (subseq rest 2))))))
          (when (and (plusp (length tag)) (not (string= tag "*")))
            (push (cons (normalize-locale-tag tag) q) result)))))
    ;; Tags of equal q keep the header's order.
    (stable-sort (nreverse result) #'> :key #'cdr)))

(defun cookie-header-value (env name)
  "Return the raw cookie named NAME from a Clack ENV, or NIL."
  (let ((cookie (internal:env-header env "cookie")))
    (when cookie
      (dolist (part (uiop:split-string cookie :separator ";"))
        (let* ((piece (string-trim '(#\Space #\Tab) part))
               (eq-pos (position #\= piece)))
          (when (and eq-pos
                     (string-equal name (subseq piece 0 eq-pos)))
            (return (subseq piece (1+ eq-pos)))))))))

(defun env-accept-language (env)
  "The Accept-Language header from ENV, or NIL."
  (internal:env-header env "accept-language"))

(defun match-available (wanted available)
  "The locale in AVAILABLE that matches WANTED, a string or a symbol: the same
one, or else one of the same language. NIL when none does. WANTED may come from
a client, so it is compared as a string and never interned."
  (let* ((tag (normalize-locale-tag wanted))
         (language (tag-language tag)))
    (or (find tag available :key #'normalize-locale-tag :test #'string=)
        (find language available
              :key (lambda (locale) (tag-language (normalize-locale-tag locale)))
              :test #'string=))))

(defun best-locale (env &optional (available (available-locales)))
  "Pick a locale for ENV: cookie, then Accept-Language, then default."
  (let ((available (or available (list *default-locale*))))
    (or (let ((raw (cookie-header-value env *language-cookie-name*)))
          (and raw (match-available raw available)))
        (dolist (pair (parse-accept-language (env-accept-language env))
                      nil)
          (let ((matched (match-available (car pair) available)))
            (when matched (return matched))))
        (canonicalize-locale *default-locale*))))

(defun set-language-cookie-header (locale)
  "Value of a Set-Cookie header that persists LOCALE. It is Secure when the
session cookie is (see :session/cookie-secure)."
  (format nil "~A=~A; Path=/; Max-Age=31536000; SameSite=Lax~:[~;; Secure~]"
          *language-cookie-name*
          (locale-cookie-value locale)
          (internal:setting-value :session/cookie-secure nil)))
