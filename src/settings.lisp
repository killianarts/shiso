(defpackage #:shiso/settings
  (:use #:cl)
  (:local-nicknames (#:settei #:almighty-settei)
                    (#:internal #:shiso/internal))
  ;; Shiso's own conditions, signalled in the place of the library's of the
  ;; same names, so that users and the debugger see Shiso's.
  (:shadow #:settings-invalid #:setting-invalid #:setting-unknown
           #:settings-not-loaded #:secret-configured #:unknown-setting-warning)
  (:export #:settings-invalid #:setting-invalid #:setting-unknown
           #:settings-not-loaded #:secret-configured #:unknown-setting-warning
           #:site-origin-host))

(in-package #:shiso/settings)

;;;; Settings: Shiso's, and every application's and module's, declared where
;;;; they are used, set in one place (CONFIGURE in the application's
;;;; settings file), read from the environment when the server starts. The
;;;; machinery is almighty-settei's; what a Shiso user sees is Shiso's: the
;;;; names in the SHISO package, SHISO_ENV, SHISO_ variables, and these
;;;; conditions.

;;; Conditions

(macrolet ((rebrand-settei-conditions (&rest names)
             "Define each of NAMES as a subclass of almighty-settei's condition
of the same name, and have the library signal it."
             `(progn
                ,@(loop for name in names
                        for library = (find-symbol (symbol-name name) :almighty-settei)
                        collect `(define-condition ,name (,library) ())
                        collect `(settei:use-condition-class ',library ',name)))))
  (rebrand-settei-conditions settings-invalid setting-invalid setting-unknown
                             settings-not-loaded secret-configured
                             unknown-setting-warning))

;;; The environment, and variables' names

(settei:define-environment-setting :shiso/environment
  "What kind of machine this is: development, test or production. Other
settings' defaults depend on it. In the REPL it is development, and in a
built program production, unless SHISO_ENV says otherwise, in the
environment or in the project's .env file."
  :environment "SHISO_ENV")

;; A setting without :environment is set by SHISO_<MODULE>_<NAME>.
(setf settei:*environment-variable-prefix* "SHISO_")

;;; The site

(defun site-origin-host (origin)
  "ORIGIN's host and port, without its scheme: \"almightylisp.com\" for
\"https://almightylisp.com\"."
  (internal:url-host origin))

(settei:define-setting :shiso/site-origin settei:string-setting
  "The scheme and host of the public site, like https://example.com, for
absolute URLs: links the social sites and emails carry, and pages written
without a request. In development, http://localhost and the server's port."
  :required-in :production
  :validator (lambda (origin configuration)
               (declare (ignore configuration))
               (cond ((not (or (eql 0 (search "http://" origin))
                               (eql 0 (search "https://" origin))))
                      "is not an origin starting with http:// or https://")
                     ((find #\/ origin :start (+ 3 (search "://" origin)))
                      "has a path; an origin is only a scheme and host")))
  :default (lambda (configuration)
             (when (settei:development-p configuration)
               (format nil "http://localhost:~d" (settei:setting :server/port configuration)))))

(settei:define-setting :shiso/allowed-hosts settei:list-setting
  "The hosts whose name an absolute URL may take from the request, such as
staging.example.com. A request for any other host gets URLs that start with
:shiso/site-origin, so a forged Host header can't put another site in your
links. An entry may have a port, and one that ends in :* allows any port. By
default, the host of :shiso/site-origin, and in development this machine too."
  :validator (lambda (hosts configuration)
               (declare (ignore configuration))
               (let ((bad (find-if-not (lambda (host)
                                         (internal:valid-host-p host :wildcard-port t))
                                       hosts)))
                 (when bad
                   (format nil "has ~S, which isn't a host such as example.com or localhost:*"
                           bad))))
  :default (lambda (configuration)
             (let ((origin (settei:setting :shiso/site-origin configuration)))
               (append (and origin (list (site-origin-host origin)))
                       (and (settei:development-p configuration)
                            (list "localhost:*" "127.0.0.1:*" "[::1]:*"))))))

;;; The server

(settei:define-setting :server/host settei:string-setting
  "The address the server listens on: 127.0.0.1 for this machine only,
0.0.0.0 for every interface."
  :environment '("SHISO_SERVER_HOST" "HOST")
  :default "127.0.0.1")

(settei:define-setting :server/port settei:integer-setting
  "The port the server listens on."
  :environment '("SHISO_SERVER_PORT" "PORT")
  :minimum 1 :maximum 65535
  :default 5000)

(settei:define-setting :server/debugp settei:boolean-setting
  "Whether the server runs in debug mode."
  :environment '("SHISO_SERVER_DEBUGP" "DEBUGP")
  :default (settei:per-environment :development t :otherwise nil))

(settei:define-setting :server/backend settei:choice-setting
  "The HTTP server Clack runs. In development, Hunchentoot, which serves
the live-reload stream on a thread of its own. Otherwise Woo."
  :options '(:woo :hunchentoot)
  :default (settei:per-environment :development :hunchentoot :otherwise :woo))

;;; The session cookie

(settei:define-setting :session/cookie-secure settei:boolean-setting
  "Whether the session cookie carries the Secure flag, so that a browser
sends it only over https. On when :shiso/site-origin starts with https://,
and off otherwise, so that signing in still works over http in development.
SHISO_SESSION_COOKIE_SECURE sets it."
  :default (lambda (configuration)
             (let ((origin (settei:setting :shiso/site-origin configuration)))
               (and origin (eql 0 (search "https://" origin))))))

;;; The database

(settei:define-setting :database/driver settei:choice-setting
  "The database: SQLite, PostgreSQL or MySQL."
  :options '(:sqlite3 :postgres :mysql)
  :default :sqlite3)

(settei:define-setting :database/name settei:string-setting
  "The database's name: for SQLite, its file, relative to the directory the
server runs in unless absolute. In development, db/development.db; in tests,
an SQLite database in memory."
  :environment '("SHISO_DATABASE_NAME" "DATABASE_PATH")
  :required-in :production
  :default (settei:per-environment :development "db/development.db" :test ":memory:"))

(settei:define-setting :database/host settei:string-setting
  "The database server's host, for PostgreSQL and MySQL.")

(settei:define-setting :database/port settei:integer-setting
  "The database server's port, for PostgreSQL and MySQL."
  :minimum 1 :maximum 65535)

(settei:define-setting :database/user settei:string-setting
  "The user to connect to the database server as.")

(settei:define-setting :database/password settei:string-setting
  "The password to connect to the database server with."
  :secret t)

(settei:define-setting :database/sqlite-pragmas settei:list-setting
  "PRAGMA statements run on each SQLite connection, as name=value. WAL lets
readers work while one request writes. synchronous=NORMAL is safe with WAL:
a power cut can lose the last commits, but never corrupts the database.
busy_timeout waits up to that many milliseconds for a lock instead of
failing. Setting this replaces all four."
  :validator (lambda (pragmas configuration)
               (declare (ignore configuration))
               (let ((bad (find-if-not (lambda (p) (cl-ppcre:scan "^[A-Za-z_]+=[A-Za-z0-9_-]+$" p))
                                       pragmas)))
                 (when bad
                   (format nil "has ~S, which isn't name=value" bad))))
  :default '("journal_mode=WAL" "synchronous=NORMAL" "busy_timeout=5000" "temp_store=MEMORY"))

;;; Static files

(settei:define-setting :static/manifest settei:pathname-setting
  "The staticfiles.json manifest COLLECT-STATIC writes and CACHED-STATIC
reads. Without one, static/staticfiles.json in the directory the server runs
in.")

;;; Uploads

(settei:define-setting :uploads/backend settei:choice-setting
  "Where uploaded files are kept. LOCAL writes them under :uploads/root.
MEMORY keeps them in the image, for tests. In tests MEMORY, otherwise LOCAL."
  :options '(:local :memory)
  :default (settei:per-environment :test :memory :otherwise :local))

(settei:define-setting :uploads/root settei:pathname-setting
  "The directory the LOCAL backend writes to, relative to the directory the
server runs in unless absolute."
  :environment '("SHISO_UPLOADS_ROOT" "MEDIA_ROOT")
  :default #p"media/")

(settei:define-setting :uploads/url-prefix settei:string-setting
  "What goes before a file's key in its URL, such as /media/ for a module
mounted at /media, or https://cdn.example.com/media/ for files that a CDN
serves."
  :validator (lambda (prefix configuration)
               (declare (ignore configuration))
               (unless (or (eql 0 (search "/" prefix))
                           (eql 0 (search "http://" prefix))
                           (eql 0 (search "https://" prefix)))
                 "doesn't start with /, http:// or https://"))
  :default "/media/")

(settei:define-setting :uploads/max-request-bytes settei:integer-setting
  "The most bytes a request may carry. Over it, the server answers 413
without reading the body. A multipart body that grows past it while it is
read gets 413 as well."
  :minimum 1
  :default 10485760)

;;; The CDN

(settei:define-setting :cdn/provider settei:choice-setting
  "The CDN to purge when content changes. NONE logs what would be purged and
touches no network. CLOUDFLARE purges the zone :cdn/zone-id, with the token
:cdn/api-token."
  :options '(:none :cloudflare)
  :validator (lambda (provider configuration)
               (when (eq provider :cloudflare)
                 (let ((missing (loop for name in '(:cdn/zone-id :cdn/api-token)
                                      for value = (settei:setting name configuration)
                                      unless (and (stringp value)
                                                  (string/= (string-trim '(#\Space #\Tab #\Newline #\Return) value)
                                                            ""))
                                        collect name)))
                   (when missing
                     (format nil "needs ~{~(~s~)~^ and ~}, which ~:[is~;are~] not set"
                             missing (rest missing))))))
  :default :none)

(settei:define-setting :cdn/zone-id settei:string-setting
  "The Cloudflare zone to purge: its Zone ID, from the zone's overview page.
Needed when :cdn/provider is CLOUDFLARE.")

(settei:define-setting :cdn/api-token settei:string-setting
  "A Cloudflare API token that may purge the cache of :cdn/zone-id. Create one
with the Cache Purge permission and no others. Needed when :cdn/provider is
CLOUDFLARE."
  :secret t)

;;; Server-sent events

(settei:define-setting :sse/ping-seconds settei:integer-setting
  "How many seconds pass between the comments that Shiso sends on every open
stream of events. A comment keeps proxies from closing a quiet stream. It
also finds a client that has gone, which frees what served it."
  :minimum 1
  :default 15)

(settei:define-setting :sse/max-queued-events settei:integer-setting
  "The most events that may wait to be written to one stream. A client that
reads too slowly to keep under it is disconnected, so that memory stays
bounded."
  :minimum 1
  :default 64)

(settei:define-setting :sse/compression settei:choice-setting
  "How streams of events are compressed. AUTO uses zstd or Brotli, whichever
the client accepts. ZSTD and BROTLI use only that one. OFF sends them as
they are. A stream can choose for itself with :compression."
  :options '(:auto :zstd :brotli :off)
  :default :off)

(settei:define-setting :sse/compression-window-bits settei:integer-setting
  "The size of each compressed stream's window, as a power of two: 15 is a
32 KiB window. A larger window compresses better, and costs that much memory
for each open stream."
  :minimum 10 :maximum 22
  :default 15)

(settei:define-setting :sse/compression-min-bytes settei:integer-setting
  "The smallest whole response of events that Shiso compresses, in bytes.
Below it, compressing saves too little to be worth the time."
  :minimum 0
  :default 256)
