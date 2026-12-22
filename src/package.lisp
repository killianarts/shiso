(defpackage #:shiso
  (:use #:cl)

  (:import-from #:shiso/requests
                #:*request*)

  (:import-from #:shiso/modules
                #:module
                #:module-routes
                #:module-prefix
                #:module-static-root
                #:*module-registry*
                #:register-module
                #:get-module)

  (:import-from #:shiso/errors
                #:http-error
                #:http-error-status
                #:http-error-message
                #:http-error-headers
                #:http-error-cause
                #:http-error-type
                #:http-client-error
                #:http-server-error
                #:bad-request
                #:unauthorized
                #:forbidden
                #:not-found
                #:method-not-allowed
                #:allowed-methods
                #:too-many-requests
                #:retry-after
                #:internal-server-error
                #:abort-with
                #:condition-http-status
                #:define-error-page
                #:remove-error-page
                #:find-error-page
                #:*error-pages*
                #:default-error-page
                #:reason-phrase
                #:*fragment-p*
                #:*debug-404*
                #:*log-client-errors*
                #:*static-error-root*
                #:*prefer-static-5xx*
                #:retry-request
                #:show-debug-page
                #:show-error-page)

  (:import-from #:shiso/routing
                #:routes
                #:routes-mapper
                #:*routes*
                #:coerce-route-name
                #:define-route
                #:define-routes
                #:define-module
                #:define-application
                #:define-path-converter
                #:*auto-options*)

  (:import-from #:shiso/server
                #:start
                #:stop
                #:*atomic-requests*)

  (:import-from #:shiso/timing
                #:with-timing)

  (:import-from #:shiso/static
                #:collect-static
                #:cached-static)

  (:import-from #:shiso/cache
                #:define-cache-policy)

  (:import-from #:shiso/rate-limit
                #:define-rate-limit
                #:find-rate-limit
                #:remove-rate-limit
                #:check-rate-limit
                #:enforce-rate-limit
                #:reset-rate-limit
                #:clear-rate-limits
                #:client-address
                #:rate-limit-store
                #:memory-rate-limit-store
                #:*rate-limit-store*
                #:*login-rate-limit-store*
                #:store-hit
                #:store-hit-all
                #:store-peek
                #:store-record
                #:store-release
                #:store-reset-prefix
                #:store-reset
                #:store-clear)

  (:import-from #:shiso/cdn
                #:purge-cdn
                #:cdn-error)

  (:import-from #:shiso/management
                #:run-cli
                #:register-command
                #:define-command)

  (:import-from #:shiso/admin
                #:define-admin)

  (:import-from #:shiso/auth
                #:hash-password
                #:verify-password
                #:password-needs-rehash-p
                #:make-unusable-password
                #:usable-password-p
                #:normalize-email
                #:user
                #:user-email
                #:user-is-active
                #:user-is-staff
                #:make-user
                #:find-user-by-email
                #:find-user-by-id
                #:set-password
                #:check-password
                #:ensure-tables
                #:ensure-session-table
                #:clear-expired-sessions
                #:update-session-auth-hash
                #:*session-keys-kept-at-login*
                #:current-user
                #:authenticatedp
                #:login-user
                #:logout-user
                #:session-value
                #:delete-session
                #:authenticate
                #:reset-login-attempts
                #:check-guard
                #:with-guard
                #:guard-controller
                #:require-login
                #:require-staff
                #:login-required
                #:staff-required
                #:*login-url*
                #:*logout-url*
                #:*post-login-redirect*)

  (:import-from #:shiso/i18n
                #:translate
                #:with-locale
                #:current-locale
                #:load-localisations
                #:ensure-localisations
                #:available-locales
                #:message-id
                #:locale-html-lang
                #:*locale*
                #:*default-locale*
                #:*fallback-locale*)

  ;; Sitemaps: /sitemap.xml
  (:import-from #:shiso/sitemaps
                #:define-sitemap
                #:sitemap
                #:sitemap-name
                #:sitemap-entries
                #:register-sitemap
                #:find-sitemap
                #:remove-sitemap
                #:list-sitemaps
                #:*sitemap-registry*
                #:sitemap-error
                #:*urls-per-file*)

  ;; Email
  (:import-from #:shiso/mail
                #:make-email
                #:send-email
                #:send-mail
                #:add-attachment
                #:add-inline
                #:mail-backend
                #:smtp-mail-backend
                #:console-mail-backend
                #:file-mail-backend
                #:memory-mail-backend
                #:send-messages
                #:*mail-backend*
                #:current-mail-backend
                #:outbox
                #:clear-outbox
                #:mail-error
                #:mail-error-cause
                #:mail-invalid
                #:mail-not-sent
                #:register-mail-backend)

  (:import-from #:shiso/mail-queue
                #:send-queued-mail
                #:mail-queue-counts
                #:failed-mail
                #:retry-failed-mail
                #:start-mail-queue
                #:stop-mail-queue
                #:mail-queue-running-p
                #:queued-mail-backend)

  ;; File uploads
  (:import-from #:shiso/uploads
                #:uploaded-file
                #:uploaded-file-p
                #:uploaded-file-filename
                #:uploaded-file-original-filename
                #:uploaded-file-extension
                #:uploaded-file-content-type
                #:uploaded-file-sniffed-type
                #:uploaded-file-size
                #:uploaded-file-stream
                #:empty-upload-p
                #:uploaded-file-octets
                #:copy-uploaded-file
                #:make-uploaded-file-from-octets
                #:make-uploaded-file-from-stream
                #:detect-content-type
                #:request-file
                #:request-files
                #:max-file-size
                #:min-file-size
                #:allowed-extensions
                #:allowed-content-types
                #:valid-image
                #:upload-error
                #:upload-error-cause
                #:upload-storage-error
                #:upload-invalid-key
                #:storage-backend
                #:local-storage-backend
                #:memory-storage-backend
                #:*storage-backend*
                #:current-storage-backend
                #:register-storage-backend
                #:storage-save
                #:storage-open
                #:storage-pathname
                #:storage-delete
                #:storage-exists-p
                #:storage-url
                #:storage-content-type
                #:store-upload
                #:open-upload
                #:upload-pathname
                #:delete-upload
                #:upload-exists-p
                #:upload-url
                #:clear-memory-storage
                #:memory-storage-keys
                #:file-response)

  ;; Settings. The machinery is almighty-settei's; the API is Shiso's.
  (:import-from #:almighty-settei
                #:define-setting
                #:setting
                #:boolean-setting
                #:integer-setting
                #:string-setting
                #:pathname-setting
                #:choice-setting
                #:list-setting
                #:setting-name
                #:setting-documentation
                #:setting-source
                #:setting-unset
                #:find-setting
                #:list-settings
                #:configure
                #:per-environment
                #:current-environment
                #:development-p
                #:test-p
                #:production-p
                #:load-settings
                #:reload-settings
                #:settings-loaded-p
                #:with-settings
                #:on-setting-change
                #:remove-setting-listener
                #:print-settings
                #:settings-report
                #:redact
                #:coerce-value
                #:check-value
                #:reject
                #:render-value
                #:settings-invalid-problems
                #:problem-name
                #:problem-message
                #:setting-invalid-name
                #:setting-invalid-value
                #:setting-invalid-source
                #:setting-unknown-name)

  (:import-from #:shiso/settings
                #:settings-invalid
                #:setting-invalid
                #:setting-unknown
                #:settings-not-loaded
                #:secret-configured
                #:unknown-setting-warning)

  (:import-from #:shiso/database
                #:setup-database
                #:connect-database
                #:migrate
                #:show-migrations)

  (:import-from #:shiso/utils
                #:http-response
                #:url
                #:current-path
                #:static
                #:site-origin
                #:absolute-url
                #:post-request-p
                #:parse-body-params
                #:redirect-response
                #:current-session-hash
                #:csrf-token-value
                #:text-response
                #:json-response
                #:xml-response
                #:html-fragment-response
                #:canonicalize-path
                #:canonicalize-redirect-url
                #:safe-next-url)
  ;; Changesets: casting and validating input. The field readers stay in
  ;; shiso/changesets.
  (:import-from #:shiso/changesets
                #:changeset
                #:define-changeset
                #:cast
                #:make-model-changeset
                #:changeset-fields
                #:changeset-data
                #:changeset-submitted-p
                #:changeset-validated-p
                #:changeset-instance
                #:changeset-model-name
                #:validate-changeset
                #:changeset-validp
                #:changeset-errors
                #:add-error
                #:field-errors
                #:non-field-errors
                #:cleaned-value
                #:save-changeset
                #:field-context
                #:changeset-field-contexts
                #:changeset-multipart-p
                #:request-params
                #:resolve-widget
                #:choice-value-string
                #:cast-field-value
                #:invalid-value
                #:register-widget-type)

  (:import-from #:shiso/validators
                #:define-validator
                #:validator-contradiction
                #:run-validators
                #:not-blank
                #:max-length
                #:min-length
                #:min-value
                #:max-value
                #:matches-pattern
                #:valid-email
                #:one-of)

  (:import-from #:shiso/components
                #:ac-csrf-input
                #:ac-csrf-meta
                #:ac-live-reload)

  ;; Live reload in development
  (:import-from #:shiso/live-reload
                #:notify-reload)

  (:import-from #:shiso/models
                ;; Structs
                #:slot-metadata
                #:make-slot-metadata
                #:slot-metadata-name
                #:slot-metadata-col-type
                #:slot-metadata-verbose-name
                #:slot-metadata-help-text
                #:slot-metadata-validators
                #:slot-metadata-choices
                #:slot-metadata-blankp
                #:slot-metadata-editablep
                #:slot-metadata-widget
                #:slot-metadata-upload-to
                #:model-metadata
                #:make-model-metadata
                #:model-metadata-class
                #:model-metadata-fields
                ;; Registry
                #:*model-registry*
                #:register-model
                ;; Introspection
                #:model-fields
                #:model-field
                #:model-class
                #:all-models
                ;; Field readers
                #:field-name
                #:field-col-type
                #:field-verbose-name
                #:field-help-text
                #:field-validators
                #:field-choices
                #:field-blankp
                #:field-editablep
                #:field-widget
                #:field-upload-to
                #:record-label
                ;; Field types
                #:*field-types*
                #:define-field-type
                #:expand-field-type
                ;; Macro
                #:define-model
                ;; Shortcuts
                #:get-or-404
                #:found-or-404)

  (:export
   ;; HTTP errors
   #:http-error
   #:http-error-status
   #:http-error-message
   #:http-error-headers
   #:http-error-cause
   #:http-error-type
   #:http-client-error
   #:http-server-error
   #:bad-request
   #:unauthorized
   #:forbidden
   #:not-found
   #:method-not-allowed
   #:allowed-methods
   #:too-many-requests
   #:retry-after
   #:internal-server-error
   #:abort-with
   #:condition-http-status
   #:define-error-page
   #:remove-error-page
   #:find-error-page
   #:*error-pages*
   #:default-error-page
   #:reason-phrase
   #:*fragment-p*
   #:*debug-404*
   #:*log-client-errors*
   #:*static-error-root*
   #:*prefer-static-5xx*
   #:retry-request
   #:show-debug-page
   #:show-error-page
   #:get-or-404
   #:found-or-404
   #:*atomic-requests*
   ;; Request timing
   #:with-timing
   ;; Typed route parameters
   #:define-path-converter
   #:*auto-options*
   ;; Settings
   #:define-setting
   #:setting
   #:boolean-setting
   #:integer-setting
   #:string-setting
   #:pathname-setting
   #:choice-setting
   #:list-setting
   #:setting-name
   #:setting-documentation
   #:setting-source
   #:setting-unset
   #:find-setting
   #:list-settings
   #:configure
   #:per-environment
   #:current-environment
   #:development-p
   #:test-p
   #:production-p
   #:load-settings
   #:reload-settings
   #:settings-loaded-p
   #:with-settings
   #:on-setting-change
   #:remove-setting-listener
   #:print-settings
   #:settings-report
   #:redact
   #:coerce-value
   #:check-value
   #:reject
   #:render-value
   #:settings-invalid-problems
   #:problem-name
   #:problem-message
   #:setting-invalid-name
   #:setting-invalid-value
   #:setting-invalid-source
   #:setting-unknown-name
   #:settings-invalid
   #:setting-invalid
   #:setting-unknown
   #:settings-not-loaded
   #:secret-configured
   #:unknown-setting-warning
   #:setup-database
   #:connect-database
   #:migrate
   #:show-migrations
   #:site-origin

   #:*request*

   #:routes
   #:routes-mapper
   #:module
   #:module-routes
   #:module-prefix
   #:module-static-root
   #:*routes*
   #:coerce-route-name
   #:define-route
   #:define-routes
   #:define-module
   #:define-application
   #:*module-registry*
   #:register-module
   #:get-module

   #:start
   #:stop

   #:translate
   #:with-locale
   #:current-locale
   #:load-localisations
   #:ensure-localisations
   #:available-locales
   #:message-id
   #:locale-html-lang
   #:*locale*
   #:*default-locale*
   #:*fallback-locale*

   #:define-sitemap
   #:sitemap
   #:sitemap-name
   #:sitemap-entries
   #:register-sitemap
   #:find-sitemap
   #:remove-sitemap
   #:list-sitemaps
   #:*sitemap-registry*
   #:sitemap-error
   #:*urls-per-file*

   ;; Email
   #:make-email
   #:send-email
   #:send-mail
   #:add-attachment
   #:add-inline
   #:mail-backend
   #:smtp-mail-backend
   #:console-mail-backend
   #:file-mail-backend
   #:memory-mail-backend
   #:send-messages
   #:*mail-backend*
   #:current-mail-backend
   #:outbox
   #:clear-outbox
   #:mail-error
   #:mail-error-cause
   #:mail-invalid
   #:mail-not-sent
   #:register-mail-backend
   #:send-queued-mail
   #:mail-queue-counts
   #:failed-mail
   #:retry-failed-mail
   #:start-mail-queue
   #:stop-mail-queue
   #:mail-queue-running-p
   #:queued-mail-backend

   #:http-response
   #:url
   #:current-path
   #:static
   #:cached-static
   #:define-cache-policy
   ;; Rate limits
   #:define-rate-limit
   #:find-rate-limit
   #:remove-rate-limit
   #:check-rate-limit
   #:enforce-rate-limit
   #:reset-rate-limit
   #:clear-rate-limits
   #:client-address
   #:rate-limit-store
   #:memory-rate-limit-store
   #:*rate-limit-store*
   #:*login-rate-limit-store*
   #:store-hit
   #:store-hit-all
   #:store-peek
   #:store-record
   #:store-release
   #:store-reset-prefix
   #:store-reset
   #:store-clear
   #:purge-cdn
   #:cdn-error
   #:absolute-url
   #:collect-static

   ;; Management commands (app-binary CLI)
   #:run-cli
   #:register-command
   #:define-command

   ;; Admin
   #:define-admin

   ;; Changesets
   #:changeset
   #:define-changeset
   #:cast
   #:make-model-changeset
   #:changeset-fields
   #:changeset-data
   #:changeset-submitted-p
   #:changeset-validated-p
   #:changeset-instance
   #:changeset-model-name
   #:validate-changeset
   #:changeset-validp
   #:changeset-errors
   #:add-error
   #:field-errors
   #:non-field-errors
   #:cleaned-value
   #:save-changeset
   #:field-context
   #:changeset-field-contexts
   #:changeset-multipart-p
   #:request-params
   #:resolve-widget
   #:choice-value-string
   #:cast-field-value
   #:invalid-value
   #:register-widget-type

   ;; Validators
   #:define-validator
   #:validator-contradiction
   #:run-validators
   #:not-blank
   #:max-length
   #:min-length
   #:min-value
   #:max-value
   #:matches-pattern
   #:valid-email
   #:one-of

   ;; File uploads
   #:uploaded-file
   #:uploaded-file-p
   #:uploaded-file-filename
   #:uploaded-file-original-filename
   #:uploaded-file-extension
   #:uploaded-file-content-type
   #:uploaded-file-sniffed-type
   #:uploaded-file-size
   #:uploaded-file-stream
   #:empty-upload-p
   #:uploaded-file-octets
   #:copy-uploaded-file
   #:make-uploaded-file-from-octets
   #:make-uploaded-file-from-stream
   #:detect-content-type
   #:request-file
   #:request-files
   #:max-file-size
   #:min-file-size
   #:allowed-extensions
   #:allowed-content-types
   #:valid-image
   #:upload-error
   #:upload-error-cause
   #:upload-storage-error
   #:upload-invalid-key
   #:storage-backend
   #:local-storage-backend
   #:memory-storage-backend
   #:*storage-backend*
   #:current-storage-backend
   #:register-storage-backend
   #:storage-save
   #:storage-open
   #:storage-pathname
   #:storage-delete
   #:storage-exists-p
   #:storage-url
   #:storage-content-type
   #:store-upload
   #:open-upload
   #:upload-pathname
   #:delete-upload
   #:upload-exists-p
   #:upload-url
   #:clear-memory-storage
   #:memory-storage-keys
   #:file-response

   ;; Components
   #:ac-csrf-input
   #:ac-csrf-meta
   #:ac-live-reload

   ;; Live reload in development
   #:notify-reload

   ;; Auth
   #:hash-password
   #:verify-password
   #:password-needs-rehash-p
   #:make-unusable-password
   #:usable-password-p
   #:normalize-email
   #:user
   #:user-email
   #:user-is-active
   #:user-is-staff
   #:make-user
   #:find-user-by-email
   #:find-user-by-id
   #:set-password
   #:check-password
   #:ensure-tables
   #:clear-expired-sessions
   #:update-session-auth-hash
   #:*session-keys-kept-at-login*
   #:current-user
   #:authenticatedp
   #:login-user
   #:logout-user
   #:session-value
   #:delete-session
   #:authenticate
   #:reset-login-attempts
   #:check-guard
   #:with-guard
   #:guard-controller
   #:require-login
   #:require-staff
   #:login-required
   #:staff-required
   #:*login-url*
   #:*logout-url*
   #:*post-login-redirect*

   ;; Models
   ;; Structs
   #:slot-metadata
   #:make-slot-metadata
   #:slot-metadata-name
   #:slot-metadata-col-type
   #:slot-metadata-verbose-name
   #:slot-metadata-help-text
   #:slot-metadata-validators
   #:slot-metadata-choices
   #:slot-metadata-blankp
   #:slot-metadata-editablep
   #:slot-metadata-widget
   #:slot-metadata-upload-to
   #:model-metadata
   #:make-model-metadata
   #:model-metadata-class
   #:model-metadata-fields
   ;; Registry
   #:*model-registry*
   #:register-model
   ;; Introspection
   #:model-fields
   #:model-field
   #:model-class
   #:all-models
   ;; Field readers
   #:field-name
   #:field-col-type
   #:field-verbose-name
   #:field-help-text
   #:field-validators
   #:field-choices
   #:field-blankp
   #:field-editablep
   #:field-widget
   #:field-upload-to
   #:record-label
   ;; Field types
   #:*field-types*
   #:define-field-type
   #:expand-field-type
   ;; Macro
   #:define-model
   ;; Utils
   #:post-request-p
   #:parse-body-params
   #:redirect-response
   #:canonicalize-path
   #:canonicalize-redirect-url
   #:safe-next-url
   #:current-session-hash
   #:csrf-token-value
   #:text-response
   #:json-response
   #:xml-response
   #:html-fragment-response
   #:ensure-session-table
   ))
