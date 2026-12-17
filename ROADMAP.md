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
- **File Uploads** -- `uploaded-file`, `request-file` and a request size
  limit; upload validators (`max-file-size`, `allowed-extensions`,
  `allowed-content-types`); `:local` and `:memory` storage with safe
  keys and cleanup; `:type :file` in changesets and models, and file
  fields in the admin
- **Forms & Admin** -- foreign-key fields with `record-label`; an admin
  list with `:ordering`, `:per-page`, `:search-fields` and `:list-filter`;
  `:readonly` and `:fieldsets` on forms; a responsive layout, Edit and
  Delete actions, and `?notice=` messages
- **Live Reload** -- in development, `notify-reload` and
  `ac-live-reload` reload open browser tabs over server-sent events when
  you recompile; the debug 404 and 500 pages reload too
- **HTTP Caching & CDN** -- `define-cache-policy` and a `:cache` option
  on modules, routes and `http-response` set `Cache-Control`,
  `CDN-Cache-Control` and `Cache-Tag`; static files get cache headers;
  `purge-cdn` and the `purge-cache` command purge Cloudflare, and
  `(:purges "tag")` on a model purges when you save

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

## Long-term

### Caching
- Application key-value cache with in-memory and Redis backends (HTTP
  caching and CDN purging are done; see Completed)

### Internationalization
- Parked: locale-aware date display (`shiso:l`)
