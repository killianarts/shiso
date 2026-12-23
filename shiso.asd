(defsystem "shiso"
  :author "Micah Killian <micah@killianarts.online>"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :description "An Almighty web framework for Almighty Lisp web developers."
  :license "MIT"
  :version "1.1.0"
  :build-operation "program-op"
  :build-pathname "shiso"
  :entry-point "shiso/cli:main"
  :depends-on (:clack
               :clack-socket
               :woo
               ;; Development's server: the live-reload stream holds a
               ;; thread per open tab, which Hunchentoot's model suits.
               :clack-handler-hunchentoot
               :myway
               :lack
               :lack-component
               :lack-request
               :lack-response
               :lack-middleware-static
               :lack-middleware-session
               ;; Session data as text
               :marshal
               :cl-base64
               :lack-middleware-csrf
               :lack-app-file
               ;; JSON: Datastar signals, HTMX triggers
               :yason
               ;; Compressing streams of events: pure Common Lisp, no FFI.
               ;; Vendored with Shiso's streaming encoders added.
               :zstd-pure
               :brotli-pure
               ;; Almighty Components
               :almighty-html
               ;; ORM
               :mito
               ;; Validation
               :cl-ppcre
               ;; Pattern Matching
               :trivia
               ;; Session IDs, and content hashing for cached-static /
               ;; collect-static :hash
               :ironclad
               ;; Password hashes: Argon2id, and the PBKDF2 ones of Shiso 1.0
               :almighty-passwords
               ;; CLI
               :clingon
               ;; i18n (fosskers/fluent + parcom, plurals, filepaths)
               :fluent
               ;; Settings
               :almighty-settei
               ;; Request-body snapshots for the :repl debugger's retries
               :flexi-streams
               ;; Request timing: SQL hooks, response sizes
               :dbi
               ;; Migrations: statements shown as SQL
               :sxql
               :trivial-utf-8
               ;; Sitemaps: <lastmod> dates
               :local-time
               ;; Email: building messages, and sending them over SMTP
               :almighty-email
               :almighty-smtp
               :bordeaux-threads
               ;; Uploads: text decoding (off SBCL) and MIME types for
               ;; served files
               :babel
               :trivial-mimes
               :trivial-rfc-1123
               :quri
               ;; Request bodies: Woo's and Lack's, which Shiso limits
               :smart-buffer
               ;; Request bodies in chunks, as Hunchentoot reads them
               :chunga
               ;; The email queue's database. dbd-sqlite3 also needs it, and
               ;; cl-dbi loads that only when a program first connects.
               :sqlite
               :dbd-sqlite3
               )
  :components ((:module "src"
                :serial t
                :components
                (;; Internal helpers first: zero Shiso dependencies, used everywhere.
                 (:file "internal")
                 ;; Settings: everything after may define or read them.
                 (:file "settings")
                 ;; Who sent a request: before live reload and the errors,
                 ;; which show more to a request from this machine.
                 (:file "client-address")
                 ;; Server-sent events: streams and topics, for live reload,
                 ;; Datastar and HTMX. After settings, before live reload.
                 (:file "sse")
                 ;; zstd and Brotli for streams of events, in pure Lisp.
                 (:file "compression")
                 ;; Live reload in development: after settings, before
                 ;; the components, errors and server that use it.
                 (:file "live-reload")
                 (:file "modules")
                 (:file "static")
                 ;; Before routing: DEFINE-APPLICATION's expansion names
                 ;; shiso/errors symbols.
                 (:file "errors")
                 ;; Cache policies and CDN purging: after errors (debug mode,
                 ;; the log); before routing, whose routes name a policy, and
                 ;; before the changesets and admin that purge.
                 (:file "cache")
                 (:file "cdn")
                 ;; Rate limits: after errors (the 429 condition); before
                 ;; routing, whose routes name a limit, and before auth,
                 ;; which limits failed sign-in attempts.
                 (:file "rate-limit")
                 ;; Email: after errors, whose log it writes to; before auth,
                 ;; so password resets can send it.
                 (:file "mail")
                 (:file "mail-queue")
                 ;; Before routing: routes record their names for the log.
                 (:file "timing")
                 (:file "routing")
                 (:file "requests")
                 (:file "utils")
                 ;; i18n before validators so they can call TRANSLATE
                 (:module "i18n" :serial t
                  :components ((:file "package")
                               (:file "locale")
                               (:file "catalog")
                               (:file "translate")
                               (:file "negotiate")
                               (:file "middleware")
                               (:file "controllers")
                               (:file "routes")))
                 ;; Sitemaps: /sitemap.xml and each section's file
                 (:module "sitemaps" :serial t
                  :components ((:file "package")
                               (:file "registry")
                               (:file "render")
                               (:file "controllers")
                               (:file "routes")))
                 ;; Validators (no dependencies on models)
                 (:file "validators")
                 ;; File uploads: before models, whose :file field type and
                 ;; the changesets' :file fields use UPLOADED-FILE.
                 (:module "uploads" :serial t
                  :components ((:file "upload")
                               (:file "middleware")
                               (:file "validators")
                               (:file "storage")
                               (:file "serve")
                               (:file "routes")
                               (:file "package")))
                 ;; CLI / scaffolding
                 (:module "cli" :serial t
                  :components ((:file "render")
                               (:file "commands")
                               (:file "main")
                               (:file "package")))
                 ;; Models
                 (:module "models" :serial t
                  :components ((:file "metadata")
                               (:file "registry")
                               (:file "field-types")
                               (:file "define-model")
                               (:file "shortcuts")
                               (:file "package")))
                 ;; Shared HTML components, such as the CSRF input
                 (:file "components")
                 ;; Datastar and HTMX: after the components; on shiso/sse.
                 (:file "datastar")
                 (:file "htmx")
                 ;; Changesets: casting and validating input, without markup
                 (:module "changesets" :serial t
                  :components ((:file "fields")
                               (:file "inherit")
                               (:file "changeset")
                               (:file "persist")
                               (:file "context")
                               (:file "package")))
                 ;; Auth (defined before admin so admin can guard with :staff)
                 (:module "auth" :serial t
                  :components ((:file "password")
                               (:file "user")
                               (:file "session-store")
                               (:file "session")
                               (:file "guards")
                               (:file "changesets")
                               (:file "components")
                               (:file "controllers")
                               (:file "routes")
                               (:file "createsuperuser")
                               (:file "package")))
                 ;; The database: connecting, and the session and model tables.
                 (:file "database")
                 ;; Server — loaded after auth so it can install the
                 ;; session+CSRF middleware stack using shiso/auth/session.
                 (:file "server")
                 ;; Admin
                 (:module "admin" :serial t
                  :components ((:file "registry")
                               (:file "query")
                               (:file "components")
                               (:file "controllers")
                               (:file "routes")
                               (:file "package")))
                 ;; Management commands for app binaries (createsuperuser, …).
                 ;; After auth (uses shiso/auth) and clingon.
                 (:file "management")
                 (:file "package"))))
  :in-order-to ((test-op (test-op "shiso/tests"))))

(defsystem "shiso/tests"
  ;; almighty-smtp/tests: its fake SMTP server, for the email tests.
  ;; lack-middleware-accesslog: for the :middleware tests.
  :depends-on (:shiso :lisp-unit2 :alexandria :almighty-smtp/tests
               :lack-middleware-accesslog)
  :components ((:module "t"
                :serial t
                :components
                ((:file "helpers")
                 (:file "routes")
                 (:file "modules")
                 (:file "models")
                 (:file "i18n")
                 (:file "sitemaps")
                 (:file "validators")
                 (:file "uploads")
                 (:file "changesets")
                 (:file "admin")
                 (:file "auth")
                 (:file "sessions")
                 (:file "static")
                 (:file "cache")
                 (:file "cdn")
                 (:file "settings")
                 (:file "database")
                 (:file "errors")
                 (:file "timing")
                 (:file "mail")
                 (:file "mail-queue")
                 (:file "management")
                 (:file "live-reload")
                 (:file "sse")
                 (:file "datastar")
                 (:file "htmx")
                 (:file "compression")
                 (:file "rate-limit"))))
  :perform (test-op (o s)
                    (dolist (pkg '(:shiso/t/routes
                                   :shiso/t/modules
                                   :shiso/t/models
                                   :shiso/t/i18n
                                   :shiso/t/sitemaps
                                   :shiso/t/validators
                                   :shiso/t/uploads
                                   :shiso/t/changesets
                                   :shiso/t/admin
                                   :shiso/t/auth
                                   :shiso/t/sessions
                                   :shiso/t/static
                                   :shiso/t/cache
                                   :shiso/t/cdn
                                   :shiso/t/settings
                                   :shiso/t/database
                                   :shiso/t/errors
                                   :shiso/t/timing
                                   :shiso/t/mail
                                   :shiso/t/mail-queue
                                   :shiso/t/management
                                   :shiso/t/live-reload
                                   :shiso/t/sse
                                   :shiso/t/datastar
                                   :shiso/t/htmx
                                   :shiso/t/compression
                                   :shiso/t/rate-limit))
                      (uiop:symbol-call :lisp-unit2 :run-tests :package pkg))))

