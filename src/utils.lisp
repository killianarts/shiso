(defpackage #:shiso/utils
  (:use #:cl)
  (:local-nicknames (#:routing #:shiso/routing)
                    (#:cache #:shiso/cache)
                    (#:modules #:shiso/modules)
                    (#:requests #:shiso/requests)
                    (#:req #:lack/request)
                    (#:csrf #:lack/middleware/csrf)
                    (#:settei #:almighty-settei)
                    (#:settings #:shiso/settings)
                    (#:internal #:shiso/internal)
                    (#:rate-limit #:shiso/rate-limit))
  (:export
   #:url
   #:find-named-route
   #:route-parameter-names
   #:current-path
   #:static
   #:site-origin
   #:absolute-url
   #:http-response
   #:post-request-p
   #:parse-body-params
   #:redirect-response
   #:current-session-hash
   #:csrf-token-value
   #:*csrf-key*
   #:text-response
   #:json-response
   #:xml-response
   #:html-fragment-response
   #:ensure-session-table
   #:canonicalize-path
   #:canonicalize-redirect-url
   #:safe-next-url))

(in-package #:shiso/utils)

(defun http-response (body &key (code 200) (headers nil) (cache nil))
  "An HTML response: BODY, a string, with status CODE and the extra HEADERS, a
plist. CACHE, when given, is a cache policy for this response alone, and
replaces the route's and the module's: a name from `define-cache-policy', a
name with keys, :no-store, :private, :none, or a plist. See `define-module'.

  (shiso:http-response html :code 404 :cache :no-store)"
  (let ((headers (append `(:content-type "text/html; charset=utf-8")
                         headers
                         (and cache (cache:marker-for cache)))))
    `(,code ,headers (,body))))

(defun post-request-p ()
  "Return T if the current request method is POST."
  (eq :POST (req:request-method requests:*request*)))

(defun parse-body-params ()
  "Parse the current request body as URL-encoded form data and return an
alist of (keyword . string). A field name that no code uses as a keyword stays
a string, since a client could otherwise fill memory with new keywords."
  (mapcar (lambda (pair)
            (cons (or (find-symbol (string-upcase (car pair)) :keyword)
                      (car pair))
                  (cdr pair)))
          (req:request-body-parameters requests:*request*)))

(defun canonicalize-path (path)
  "Strip trailing slashes from PATH except bare \"/\". See routing."
  (routing:canonicalize-path path))

(defun canonicalize-redirect-url (url)
  "Normalize a redirect Location so it cannot re-add a trailing slash
   that the application trailing-slash middleware strips (redirect loop)."
  (routing:canonicalize-redirect-url url))

(defun safe-next-url (raw)
  "Return RAW canonicalized when it is a path on this site, or NIL. RAW must
start with one \"/\", and hold no backslash or control character, since a
browser would read \"/\\evil.com\" as another site. Prevents open redirects and
trailing-slash redirect loops."
  (when (internal:safe-local-path-p raw)
    (canonicalize-redirect-url raw)))

(defun redirect-response (url &key (code 302))
  "Return a Clack-style redirect response to URL.

   Local path Locations are canonicalized: trailing slashes are stripped
   (except bare \"/\") so a 302 cannot fight the 301 trailing-slash stripper
   installed by define-application."
  (list code
        (list :location (canonicalize-redirect-url url))
        '("")))

(defun current-session-hash ()
  (getf (req:request-env requests:*request*) :lack.session))

(defparameter *csrf-key* "_csrf_token"
  "The session key that holds the CSRF token, and the name of the form field
that carries it.")

(defun csrf-token-value ()
  "The current session's CSRF token, made and stored on first use. NIL
outside a request with a session."
  (let ((s (current-session-hash)))
    (when s
      (let ((csrf::*csrf-session-key* *csrf-key*))
        (csrf:csrf-token s)))))

(macrolet ((define-response-type (name content-type documentation)
             `(defun ,name (body &key (code 200) (headers nil))
                ,documentation
                (list code
                      (append (list :content-type ,content-type) headers)
                      (list body)))))
  (define-response-type text-response "text/plain; charset=utf-8"
    "A response of plain text: BODY, a string, in UTF-8. CODE is the status, and
HEADERS a plist of further headers.")
  (define-response-type json-response "application/json; charset=utf-8"
    "A response of JSON: BODY, a string that is already encoded. CODE is the
status, and HEADERS a plist of further headers.")
  (define-response-type xml-response "application/xml; charset=utf-8"
    "A response of XML: BODY, a string, as application/xml in UTF-8. CODE is the
status, and HEADERS a plist of further headers.")
  (define-response-type html-fragment-response "text/html; charset=utf-8"
    "A response of HTML that is part of a page: BODY, a string. CODE is the
status, and HEADERS a plist of further headers."))

(defun find-named-route (name)
  "The MyWay route NAME names, and the prefix to put before its path.

NAME is usually \"module:route\" (e.g. \"articles:index\"). The module
half selects the registered module's MyWay mapper; the route half is the
short name stored on that mapper (:INDEX). Falls back to the global
`*routes*' mapper for bare names (and for \"module:route\" strings when
no such module is registered — used by legacy `define-routes').
Returns NIL when no route has that name."
  (let ((name-str (etypecase name
                    (string name)
                    (symbol (string-downcase (symbol-name name))))))
    (flet ((global ()
             (values (myway:find-route-by-name (routing:routes-mapper routing:*routes*)
                                               (routing:coerce-route-name name-str))
                     "")))
      (let ((pos (position #\: name-str)))
        (if pos
            (let* ((mod-kw (intern (string-upcase (subseq name-str 0 pos)) :keyword))
                   (short-kw (intern (string-upcase (subseq name-str (1+ pos))) :keyword))
                   (mod (ignore-errors (modules:get-module mod-kw))))
              (if mod
                  (values (myway:find-route-by-name
                           (routing:routes-mapper (modules:module-routes mod))
                           short-kw)
                          (modules:effective-module-prefix mod-kw mod))
                  ;; No module — full "module:route" as a single global name.
                  (global)))
            (global))))))

(defun route-parameter-names (route)
  "The keywords naming ROUTE's path parameters, as :ID for \"/<int:id>\"."
  (routing:route-parameter-names route))

(defun url (name &rest params)
  "Return the URL for a named route, with module prefix prepended.

NAME is usually \"module:route\" (e.g. \"articles:index\"); see
`find-named-route'. Returns NIL when no route has that name."
  (multiple-value-bind (route prefix) (find-named-route name)
    (when route
      ;; Typed parameters (<int:id>) take values, e.g. 42.
      (let ((base (myway:url-for route (routing:route-url-params route params))))
        ;; join-url-path: "/staff" + "/" → "/staff" (not "/staff/")
        (routing:join-url-path (or prefix "") base)))))

(defun current-path ()
  "Full path of the current request, including the module mount prefix.

   After a mount at \"/staff\", :path-info alone may be \"/\" or \"/profile\";
   this returns \"/staff\" or \"/staff/profile\". Prefer this for nav active
   state and post-login redirects. Canonical form has no trailing slash."
  (if requests:*request*
      (routing:full-path-from-env (req:request-env requests:*request*))
      ""))

(defun static (path)
  "Return the URL path for a static file. Like Django's {% static %} tag.
   (shiso:static \"css/style.css\") → \"/static/css/style.css\""
  (concatenate 'string "/static/" path))

(defun request-scheme (env)
  "The scheme the client used for the request ENV, \"http\" or \"https\". A
proxy in :server/trusted-proxies reports it in X-Forwarded-Proto."
  (let ((forwarded (and (rate-limit:from-trusted-proxy-p env)
                        (internal:env-header env "x-forwarded-proto"))))
    (or (find forwarded '("http" "https") :test #'equalp)
        (find (string (or (getf env :url-scheme) "")) '("http" "https")
              :test #'string-equal)
        "http")))

(defun site-origin ()
  "The scheme and host absolute URLs start with: :shiso/site-origin, unless
the request being answered is for another of :shiso/allowed-hosts, such as this
machine in development. Then it is that host, with the request's scheme. A
client can write any Host header, so other hosts are ignored."
  (let* ((origin (settei:setting :shiso/site-origin))
         (env (and requests:*request* (req:request-env requests:*request*)))
         (host (and env (internal:env-header env "host"))))
    (if (and host
             (not (and origin
                       (string-equal host (settings:site-origin-host origin))))
             (if origin
                 (internal:host-allowed-p host (settei:setting :shiso/allowed-hosts))
                 (internal:valid-host-p host)))
        (format nil "~a://~a" (request-scheme env) (string-downcase host))
        (or origin ""))))

(defun absolute-url (path)
  "PATH, an address on the site, made absolute with SITE-ORIGIN.
   (shiso:absolute-url \"/static/img/preview.png\")
   → \"https://example.com/static/img/preview.png\""
  (concatenate 'string (site-origin) path))

(defun ensure-session-table (&key (table-name "shiso_session")
                               (id-column-name "id")
                               (data-column-name "session_data")
                               (connection nil))
  "Creates the session table (IF NOT EXISTS) used by Lack's DBI session store
(typically configured via shiso/auth/session or directly with
lack.middleware.session).

SHISO:SETUP-DATABASE, which SHISO:START calls, calls it: the lack dbi store
does not create its backing table itself.

Example:
  (shiso:ensure-session-table)  ; uses default \"shiso_session\"
  (shiso:ensure-session-table :table-name \"sessions\")

The table schema matches what lack/session/store/dbi expects:
  id TEXT PRIMARY KEY, session_data TEXT, created_at TEXT, updated_at TEXT
"
  (let ((conn (or connection mito:*connection*)))
    (unless conn
      (error "No active database connection. Call mito:connect-toplevel first, or pass :connection."))
    (dbi:do-sql conn
      (format nil "CREATE TABLE IF NOT EXISTS ~A (~A TEXT PRIMARY KEY, ~A TEXT, created_at TEXT, updated_at TEXT)"
              table-name
              id-column-name
              data-column-name))
    t))
