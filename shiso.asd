(defsystem "shiso"
  :author "Micah Killian <micah@killianarts.online>"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :description "An Almighty web framework for Almighty Lisp web developers."
  :license "MIT"
  :version "0.3"
  :build-operation "program-op"
  :build-pathname "shiso"
  :entry-point "shiso/cli:main"
  :depends-on (:clack
               :woo
               :myway
               :lack
               :lack-component
               :lack-request
               :lack-response
               :lack-middleware-static
               :lack-middleware-session
               :lack-session-store-dbi
               :lack-middleware-csrf
               :lack-app-file
               ;; Almighty Components
               :almighty-html
               ;; ORM
               :mito
               ;; Validation
               :cl-ppcre
               ;; Pattern Matching
               :trivia
               ;; Auth
               :cl-pass
               ;; Content hashing for cached-static / collect-static :hash
               :ironclad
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
               ;; The email queue's database. dbd-sqlite3 also needs it, and
               ;; cl-dbi loads that only when a program first connects.
               :sqlite
               :dbd-sqlite3
               )
  :components ((:module "src"
                :serial t
                :components
                (;; Settings first: everything after may define or read them.
                 (:file "settings")
                 (:file "modules")
                 (:file "static")
                 ;; Before routing: DEFINE-APPLICATION's expansion names
                 ;; shiso/errors symbols.
                 (:file "errors")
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
                 ;; Forms
                 (:module "forms" :serial t
                  :components ((:file "fields")
                               (:file "form")
                               (:file "context")
                               (:file "model-form")
                               (:file "rendering")
                               (:file "package")))
                 ;; Auth (defined before admin so admin can guard with :staff)
                 (:module "auth" :serial t
                  :components ((:file "password")
                               (:file "user")
                               (:file "session")
                               (:file "guards")
                               (:file "forms")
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
                               (:file "components")
                               (:file "middleware")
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
  :depends-on (:shiso :lisp-unit2 :alexandria :almighty-smtp/tests)
  :components ((:module "t"
                :serial t
                :components
                ((:file "routes")
                 (:file "modules")
                 (:file "models")
                 (:file "i18n")
                 (:file "sitemaps")
                 (:file "validators")
                 (:file "forms")
                 (:file "admin")
                 (:file "auth")
                 (:file "static")
                 (:file "settings")
                 (:file "database")
                 (:file "errors")
                 (:file "timing")
                 (:file "mail")
                 (:file "mail-queue"))))
  :perform (test-op (o s)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/routes)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/modules)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/models)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/i18n)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/sitemaps)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/validators)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/forms)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/admin)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/auth)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/static)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/settings)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/database)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/errors)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/timing)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/mail)
                    (uiop:symbol-call :lisp-unit2 :run-tests
                                      :package :shiso/t/mail-queue)))

