# Shiso Framework Roadmap

This file lists what Shiso does today and what comes next. Planned items
within each section appear in rough priority order.

## Completed

- **Models** -- `define-model`, field-type constructors, a metadata
  registry and an introspection API
- **Validators** -- composable validators; `define-validator`; per-use
  messages; validators derived from model metadata
- **Changesets** -- `define-changeset` with strict casting, validation,
  model-backed saving and render data for your own markup
- **Admin** -- a registry, CRUD views, components, routing and a module
  wrapper, open to staff users only
- **Scaffolding** -- `shiso new-application` for a whole project and
  `shiso new-module` for one part of it
- **Settings** -- `shiso:configure` for Shiso and every module, with
  per-machine values from the environment and `:secret t` settings
- **Start-up** -- `shiso:start` to set up the server and the database
- **Management Commands** -- `define-command`, built on clingon, with
  `createsuperuser`, `settings`, `migrate`, `collect-static`,
  `purge-cache` and `email-queue` included
- **Sessions & CSRF** -- session and CSRF middleware in the standard
  stack; `session-value` and `delete-session`; `:sessions nil` to mount a
  module without sessions; idle and absolute time limits; the
  `clearsessions` command
- **Authentication & Authorization** -- a `user` model with Argon2id
  password hashes; `authenticate`, `login-user`, `logout-user` and
  `current-user`; the `login-required` and `staff-required` guards; a new
  password signs out every other device
- **Request Safety** -- `:shiso/allowed-hosts` for the links that Shiso
  builds; redirects that stay on your site; a size limit on every request
  body; static files and uploads that stay inside their directories
- **Error Handling** -- `define-error-page`; the right status for every
  error; JSON and HTMX responses; `:debugp :repl` in development
- **Internationalization** -- `shiso:translate`, the request locale,
  `.ftl` catalogs and translations of Shiso's own text
- **Static Files** -- cached static files and their middleware
- **Request Timing** -- the `Server-Timing` header; an access log;
  slow-request and N+1 query logging; `shiso:with-timing`
- **Database Migrations** -- `shiso:migrate`, `shiso:show-migrations` and
  the `migrate [--dry-run]` command, built on Mito's auto-migration
- **Sitemaps** -- `define-sitemap` sections, served at `/sitemap.xml` by
  the `shiso-sitemaps` module and paged past 50,000 URLs
- **Email** -- `shiso:send-mail` with SMTP, console, file and memory
  backends; a background queue with retries in its own SQLite file
- **Middleware** -- `:middleware` in `define-application` for your own
  Lack middleware
- **File Uploads** -- `uploaded-file`, `request-file` and a request size
  limit; the `max-file-size`, `allowed-extensions` and
  `allowed-content-types` validators; `:local` and `:memory` storage
  with safe keys and cleanup; `:type :file` in changesets, models and
  the admin
- **Forms & Admin** -- foreign-key fields with `record-label`; an admin
  list with `:ordering`, `:per-page`, `:search-fields` and
  `:list-filter`; `:readonly` and `:fieldsets` on forms; a responsive
  layout; Edit and Delete actions; `?notice=` messages
- **Live Reload** -- `notify-reload` and `ac-live-reload`, which reload
  open browser tabs over server-sent events when you compile in
  development, debug 404 and 500 pages included
- **HTTP Caching & CDN** -- `define-cache-policy` and a `:cache` option
  on modules, routes and `http-response`, for `Cache-Control`,
  `CDN-Cache-Control` and `Cache-Tag`; cache headers on static files;
  Cloudflare purging with `purge-cdn`, the `purge-cache` command and
  `(:purges "tag")` on models
- **Server-Sent Events, Datastar & HTMX** -- `shiso/sse` streams with
  `with-stream`, topics with `subscribe` and `publish`, and zstd or
  Brotli compression in pure Lisp; `shiso/datastar` signals and patches;
  `shiso/htmx` HX-* headers and htmx-ext-sse events; streams on
  Hunchentoot and Woo; CSRF tokens in the `X-CSRF-Token` header
- **Rate Limiting** -- `define-rate-limit` and a `:rate-limit` option on
  modules and routes, with exact `Retry-After` headers; limits on failed
  sign-in attempts per account, per client address and for both
  together; client addresses read safely behind trusted proxies

## Near-term

### Security Headers
- Middleware in the standard stack for `Strict-Transport-Security`,
  `X-Content-Type-Options`, `X-Frame-Options` and `Referrer-Policy`
- An optional Content Security Policy. Shiso's own pages first need to
  move their inline styles and event handlers into files

### Host and Origin Protection
- A 400 for a request whose `Host` isn't in `:shiso/allowed-hosts`
- A check of `Origin` and `Sec-Fetch-Site` on unsafe requests, beside the
  CSRF token
- Optional CORS headers for an API that other sites call

### Signed Tokens and URLs
- Sign and verify values with the secret key, with an expiry time
- Fallback keys, so you can change the secret key without breaking the
  links you have sent
- Signed URLs for links that must not be guessed or altered, such as
  downloads and unsubscribe links
- The base for password reset and email verification

### Account Recovery and Verification
- Password reset by email, built on `shiso:send-mail` and signed tokens
- Email verification at signup
- Both waited on a mailer, which Shiso now has

### Stronger Accounts
- A check of new passwords against a list of common ones
- Hooks for sign-in, sign-out and failed attempts, such as for an audit
  log or an email about a new device
- A list of a user's active sessions, and a way to end each one
- A guard that asks for the password again before a sensitive action

### Pagination
- A public pagination helper for your own list pages, drawn from the
  admin's paging in `src/admin/query.lisp`

## Medium-term

### Background Tasks
- A general task queue, grown from the email queue's SQLite store,
  background worker and retries
- Scheduled tasks, such as removing orphaned uploads, running
  `clearsessions` and rebuilding sitemaps
- A command to list and retry tasks, like `email-queue`

### Testing Utilities
- A public test client that sends requests through a Lack app without
  a server, built on the test suite's private helpers
- `with-test-db`: a temporary SQLite database with auto-migration and
  cleanup
- Record factories that build valid test records from model metadata

### Admin
- Bulk actions on selected rows
- CSV export of a list view
- A change history that records who changed a record, what changed and
  when

### Upload Storage
- An S3-compatible storage backend that works with Cloudflare R2

### Feeds, Health Check and robots.txt
- Atom feeds for your content, alongside sitemaps
- A health-check endpoint for deploys and uptime monitors
- A generated `robots.txt` that points to the sitemap

### Management Commands
- `check --deploy`: a report of settings that are unsafe in production
- `shell`: a REPL with your application loaded
- `new-deploy`: deploy scaffolding, such as a Caddyfile and a `.env`
  file (stubbed today)

## Long-term

### Caching
- An application key-value cache with in-memory and Redis backends

### Shared Rate Limits
- A store that keeps rate limits and failed sign-in attempts in a
  database, for several servers and across restarts

### Permissions
- Groups and permissions beyond `is-staff`, to give staff users limited
  rights in the admin

### More Ways to Sign In
- Remember-me logins with a persistent cookie
- Two-factor login with time-based one-time passwords (TOTP)
- Sign-in with OAuth providers

### Logging and Metrics
- Structured JSON logs
- A metrics endpoint built on the request-timing data

### Image Variants
- Thumbnails and resized images through libvips

### Internationalization
- Parked: locale-aware date display (`shiso:l`)

## Not Planned

- **Flash messages** -- Shiso passes one-time messages in the query
  string, as the admin's `?notice=` does.
- **A separate template language** -- almighty-html s-expressions are
  Shiso's templates.
- **Several sites in one program** -- each Shiso program serves one
  site.
