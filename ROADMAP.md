# Shiso Framework Roadmap

## Completed

- **Models** -- `define-model`, field-type constructors, metadata registry, introspection API
- **Validators** -- composable validators, `define-validator`, per-use
  messages, auto-derivation from model metadata
- **Changesets** -- `define-changeset`, strict casting, validation,
  model-backed saving, render data for your own markup
- **Admin** -- registry, CRUD views, components, routing, module wrapper;
  restricted to staff users
- **Simple Scaffolding** -- automates the creation of applications (the full
  project) and modules (parts of the application).
- **Settings** -- `shiso:configure` for Shiso and every module, with
  per-machine values from the environment and `:secret t` settings
- **Start-up** -- `shiso:start` sets up the server and the database
- **Sessions & CSRF** -- session and CSRF middleware in the standard stack;
  `session-value` and `delete-session`; mount a module with
  `:sessions nil` to serve it without sessions
- **Authentication & Authorization** -- `user` model with password hashing,
  `authenticate`, `login-user`, `logout-user`, `current-user`,
  `login-required` and `staff-required` guards, `createsuperuser`
- **Error Handling** -- `define-error-page`, the right status for every
  error, JSON and HTMX responses, `:debugp :repl` in development
- **Internationalization** -- `shiso:translate`, request locale, `.ftl`
  catalogs, Shiso's own text translated
- **Static Files** -- cached static files and their middleware
- **Request Timing** -- `Server-Timing` header, access log, slow-request and
  N+1 query logging, `shiso:with-timing`
- **Database Migrations** -- `shiso:migrate` and `shiso:show-migrations`,
  and the `migrate [--dry-run]` command, built on Mito's auto-migration
- **Sitemaps** -- `define-sitemap` sections served by the `shiso-sitemaps`
  module at `/sitemap.xml`, paged past 50,000 URLs
- **Email** -- `shiso:send-mail` with SMTP, console, file and memory
  backends; a queue in its own SQLite file sends in the background and
  retries; the `email-queue` command
- **Middleware** -- `:middleware` in `define-application` for your own Lack
  middleware

## Near-term

### Solidify Forms & Admin
- End-to-end form testing in a real app (submit, validate, save, edit, error display)
- Fix data pipeline issues (key formats, checkbox parsing, date handling)
- Admin template rework: responsive layout, sortable tables, row actions, flash messages
- Wire up unused admin config: filtering, search, pagination, ordering, fieldsets, readonly

## Medium-term

### Testing Utilities
- Public test client: send requests through a Lack app without a server
  (the test suite has private helpers to build on)
- `with-test-db` — temporary SQLite DB with auto-migration and cleanup

### CLI / Management Commands
- Built on clingon; `register-command` adds management commands
- `new-application`, `new-module`, `createsuperuser`, `settings`,
  `migrate` and `collect-static` exist
- Still to do: `new-deploy` (stubbed), `shell`

### File Uploads
- Request upload layer: `uploaded-file` type, `request-file` and
  `request-files`, request size limit (`413`) before multipart parsing,
  chunked parsing, and temp-file cleanup
- Upload validators (`define-validator` on `uploaded-file`):
  `max-file-size`, `allowed-extensions`, `allowed-content-types`, and
  magic-byte sniffing, usable in both changesets and standalone endpoints
- Storage backends (`:local` and `:memory` via `shiso:configure`): safe key
  generation, atomic writes, transaction-safe cleanup, and safe serving
  (`file-response` and an optional `shiso-uploads` module)
- Changeset, model, and admin support: `:type :file` and `:field-type :file`,
  keep-existing-on-edit and clear support, `multipart/form-data` in admin
  forms
- Design plan: `UPLOADS-PLAN.org`

## Long-term

### Caching
- Key-value cache with in-memory and Redis backends

### Internationalization
- Parked: locale-aware date display (`shiso:l`)
