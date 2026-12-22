(defpackage #:shiso/routing
  (:use #:cl)
  (:local-nicknames (#:modules #:shiso/modules)
                    (#:errors #:shiso/errors)
                    (#:timing #:shiso/timing)
                    (#:cache #:shiso/cache)
                    (#:rate-limit #:shiso/rate-limit)
                    (#:internal #:shiso/internal))
  (:export
   ;; Typed route parameters
   #:define-path-converter
   #:find-path-converter
   #:*path-converters*
   #:route-url-params
   #:route-parameter-names
   #:not-handled
   #:allowed-methods-for
   #:describe-mount-routes
   #:*auto-options*
   #:*route-guard-checker*
   #:routes
   #:routes-mapper
   #:*routes*
   #:define-route
   #:define-routes
   #:define-module
   #:define-application
   #:to-symbol
   #:to-symbol-form
   #:coerce-route-name
   ;; Path canonicalization (no trailing slash except bare "/")
   #:canonicalize-path
   #:canonicalize-redirect-url
   #:join-url-path
   #:full-path-from-env
   #:strip-trailing-slash-middleware
   #:make-module-mount-middleware
   #:application-sessionless-prefixes
   #:application-mounts
   #:atomic-request-p
   #:set-mount-prefixes
))

(in-package #:shiso/routing)

;;; ----------------------------------------------------------------------
;;; Path helpers
;;;
;;; Canonical app URLs never end with "/" except for the site root "/".
;;; define-application installs middleware that 301-strips trailing
;;; slashes before dispatch. redirect-response, url reverse, and login
;;; ?next= all go through these helpers so app code cannot re-introduce
;;; a trailing slash that fights the stripper (infinite redirect loop).

(defun canonicalize-path (path)
  "Return PATH without a trailing slash, except bare \"/\".
   NIL or empty becomes \"/\"."
  (cond
    ((or (null path) (zerop (length path))) "/")
    ((string= path "/") "/")
    (t
     (let ((clean (string-right-trim '(#\/) path)))
       (if (zerop (length clean)) "/" clean)))))

(defun canonicalize-redirect-url (url)
  "Normalize a Location URL so its path has no trailing slash (except \"/\").
   Preserves query string and fragment. Leaves non-path URLs (e.g. absolute
   http(s) targets) unchanged so open-redirect-style absolute URLs are not
   rewritten here — callers that only allow local paths should validate first."
  (cond
    ((or (null url) (not (stringp url)) (zerop (length url))) url)
    ;; Local absolute path: /staff/ or /login?next=/x/
    ((char= (char url 0) #\/)
     (let* ((split (or (position #\? url) (position #\# url)))
            (path (if split (subseq url 0 split) url))
            (rest (if split (subseq url split) "")))
       (concatenate 'string (canonicalize-path path) rest)))
    (t url)))

(defun join-url-path (prefix path)
  "Join a module mount PREFIX with a route PATH without a trailing slash.

   \"/staff\" + \"/\"     → \"/staff\"
   \"/staff\" + \"/crm\"  → \"/staff/crm\"
   \"\"       + \"/login\" → \"/login\""
  (let* ((prefix (or prefix ""))
         (path (or path "/"))
         (joined
          (cond
            ((zerop (length prefix)) path)
            ((or (string= path "/") (zerop (length path))) prefix)
            ((char= (char path 0) #\/)
             (concatenate 'string prefix path))
            (t
             (concatenate 'string prefix "/" path)))))
    (canonicalize-path joined)))

(defun full-path-from-env (env)
  "Reconstruct the original request path from ENV.

   Module mounts move the mount prefix into :script-name and leave the
   remainder in :path-info (Lack convention). Guards and redirects must
   use this full path so login ?next= is /staff not / after a /staff mount."
  (let* ((script (or (getf env :script-name) ""))
         (path (or (getf env :path-info) "/"))
         (full (cond
                 ((zerop (length script)) path)
                 ((or (string= path "/") (zerop (length path))) script)
                 (t (concatenate 'string script path)))))
    (canonicalize-path full)))

(defclass routes ()
  ((mapper :initarg :mapper :reader routes-mapper :initform nil)
   ;; The module these routes belong to, or NIL, as for *ROUTES*. Its guard
   ;; is the one a route inherits.
   (module :accessor routes-module :initform nil)))

(defmethod initialize-instance :after ((module modules:module)
                                       &key ((:routes table)))
  (when (typep table 'routes)
    (setf (routes-module table) module)))

(defvar *route-guard-checker* nil
  "Function of a guard spec that returns :ALLOW, or the response that rejects
the current request. shiso/auth, which loads after this file, sets it.")

(defparameter *routes* (make-instance 'routes :mapper (myway:make-mapper)))

(defun get-function-name (fn)
  (when (functionp fn)
    (multiple-value-bind (expression closure-p function-name)
        (function-lambda-expression fn)
      (if (symbolp function-name)
          function-name
          fn))))

;;; ----------------------------------------------------------------------
;;; Typed route parameters (Django's path converters)
;;;
;;; "/books/<int:id>" matches like "/books/:id", then converts ID with the
;;; INT converter: the controller gets 42, not "42". A value the converter
;;; rejects ("/books/abc") makes the route not match (MYWAY:NEXT-ROUTE), so
;;; a request no other route takes ends at the 404 fallback, not a 500.

(defstruct (path-converter (:constructor make-path-converter (name parse to-url)))
  name
  parse    ; string → (values value t), or (values nil nil) to reject
  to-url)  ; value → string, for SHISO:URL

(internal:define-registry
  :var *path-converters*
  :test equal
  :documentation "Converters by lowercase name. Looked up per request, so redefining one
takes effect at once.")

(defun find-path-converter (name &optional (errorp t))
  (or (gethash (string-downcase name) *path-converters*)
      (and errorp (error "Unknown path converter ~S in a route. Known: ~{~A~^, ~}."
                         name (sort (loop for key being the hash-keys of *path-converters*
                                          collect key)
                                    #'string<)))))

(defmacro define-path-converter (name (string &key (to-url '#'princ-to-string)) &body body)
  "Define the converter NAME for \"<name:param>\" in route paths. BODY sees
the matched text as STRING and returns (values converted-value t), or
(values nil nil) to reject it. TO-URL turns a value back into URL text for
SHISO:URL.
  (s:define-path-converter year (string)
    (if (= 4 (length string)) (values (parse-integer string) t) (values nil nil)))"
  `(progn
     (setf (gethash ,(string-downcase name) *path-converters*)
           (make-path-converter ,(string-downcase name)
                                (lambda (,string) ,@body)
                                ,to-url))
     ',name))

(defun ascii-char-in-p (char ranges extra)
  (or (find char extra)
      (loop for (low high) in ranges
            thereis (char<= low char high))))

(define-path-converter int (string)
  ;; Non-negative, digits only, like Django's int.
  (if (and (plusp (length string)) (every (lambda (c) (char<= #\0 c #\9)) string))
      (values (parse-integer string) t)
      (values nil nil)))

(define-path-converter slug (string)
  (if (and (plusp (length string))
           (every (lambda (c) (ascii-char-in-p c '((#\a #\z) (#\A #\Z) (#\0 #\9)) "-_"))
                  string))
      (values string t)
      (values nil nil)))

(define-path-converter uuid (string)
  (if (and (= (length string) 36)
           (loop for c across string
                 for i from 0
                 always (if (member i '(8 13 18 23))
                            (char= c #\-)
                            (digit-char-p c 16))))
      (values (string-downcase string) t)
      (values nil nil)))

(define-path-converter str (string)
  (if (plusp (length string)) (values string t) (values nil nil)))

(defun parse-typed-path (path)
  "Rewrite \"<type:name>\" segments of PATH to MyWay's \":name\". Returns the
rewritten path and an alist ((:NAME . \"type\") ...)."
  (let ((converters '()))
    (values (ppcre:regex-replace-all
             "<([A-Za-z][\\w-]*):([A-Za-z][\\w-]*)>" path
             (lambda (match type name)
               (declare (ignore match))
               (find-path-converter type)
               (push (cons (intern (string-upcase name) :keyword) (string-downcase type))
                     converters)
               (concatenate 'string ":" name))
             :simple-calls t)
            (nreverse converters))))

(defun convert-params (param-keys params converters)
  "The controller's arguments from MyWay's PARAMS, converted. Second value
NIL when a converter rejects its value."
  (let ((args '()))
    (dolist (key param-keys (values (nreverse args) t))
      (let ((raw (getf params key))
            (type (cdr (assoc key converters))))
        (if type
            (multiple-value-bind (value ok)
                (funcall (path-converter-parse (find-path-converter type)) raw)
              (unless ok
                (return (values nil nil)))
              (push value args))
            (push raw args))))))

;;; What a route was defined with, which MyWay's route doesn't keep: the
;;; typed pattern (for the debug 404 page), its converters (for the 405 probe and
;;; SHISO:URL), and whether its requests run in a transaction. Weak keys: a redefined route's entry goes with it.

(defstruct route-info pattern converters (atomic t))

(defvar *route-info* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key))

(defun route-url-params (route params)
  "PARAMS for MYWAY:URL-FOR on ROUTE, typed values turned into URL text."
  (let ((converters (let ((info (gethash route *route-info*)))
                      (and info (route-info-converters info)))))
    (if converters
        (loop for (key value) on params by #'cddr
              for type = (cdr (assoc key converters))
              append (list key (if (and type value (not (stringp value)))
                                   (funcall (path-converter-to-url (find-path-converter type))
                                            value)
                                   value)))
        params)))

(defun route-parameter-names (route)
  "The keywords naming ROUTE's path parameters, as :ID for \"/<int:id>\"."
  (remove :splat (myway.rule::rule-param-keys (myway:route-rule route))))

(defun call-guarded (spec controller arguments)
  "Apply CONTROLLER to ARGUMENTS if the guard SPEC allows the current request.
Otherwise return the guard's response."
  (if (null spec)
      (apply controller arguments)
      (let ((result
              (if *route-guard-checker*
                  (funcall *route-guard-checker* spec)
                  (error "A route has the guard ~S, but nothing can check it. ~
Load shiso/auth." spec))))
        (if (eq result :allow)
            (apply controller arguments)
            result))))

(defun call-cached (spec label controller arguments)
  "Apply CONTROLLER to ARGUMENTS, and mark its response to get the cache
policy SPEC names, for SHISO/CACHE:WRAP-CACHE-HEADERS. Only a controller that
ran is marked: a guard's rejection never is."
  (cache:mark-response (apply controller arguments) label
                       (if spec (cache:resolve-cache-policy spec) :none)))

(defun make-endpoint (fn param-keys &key converters regexp label routes
                                      (guard :inherit) (cache :inherit)
                                      (rate-limit :inherit) rate-limit-scope)
  "The MyWay handler for controller FN: calls it with the route's parameters,
converted when typed, or with a regex route's captures. LABEL,
\"module:name\", goes in the request's access-log line. GUARD protects the
route; :INHERIT, the default, means the guard of the module that owns ROUTES,
read on each request. CACHE is the route's cache policy, in the same way:
:INHERIT means the module's, NIL none. RATE-LIMIT is the route's rate limit,
in the same way, counted under RATE-LIMIT-SCOPE. It is checked before the
guard and the controller. A request over the limit gets a 429, which is never
marked cacheable."
  (let ((fn (if (functionp fn)
                (let ((name (nth-value 2 (function-lambda-expression fn))))
                  (if (symbolp name) name fn))
                fn)))
    (labels ((inherit (spec reader)
               ;; SPEC, or with :INHERIT, the owning module's, read now.
               (if (eq spec :inherit)
                   (let ((module (and routes (routes-module routes))))
                     (and module (funcall reader module)))
                   spec))
             (run (arguments)
               (timing:note-route label)
               (or
                (rate-limit:check-route-rate-limit
                 (inherit rate-limit #'modules:module-rate-limit) rate-limit-scope)
                (call-guarded
                 (inherit guard #'modules:module-guard)
                 (let ((spec (inherit cache #'modules:module-cache)))
                   ;; Even with no policy, a controller's own :cache needs the
                   ;; route's label.
                   (lambda (&rest arguments)
                     (call-cached spec label fn arguments)))
                 arguments))))
      (cond
        (regexp
         (lambda (params)
           (run (getf params :captures))))
        (converters
         (lambda (params)
           (multiple-value-bind (args ok) (convert-params param-keys params converters)
             (cond (ok (run args))
                   ;; Not a match after all: let later routes try. NIL when
                   ;; none does; the module treats that as a miss.
                   (t (values (myway:next-route)))))))
        (param-keys
         (lambda (params)
           (run (mapcar (lambda (key) (getf params key)) param-keys))))
        (t
         (lambda (params)
           (declare (ignore params))
           (run '())))))))

(defun to-symbol-form (fn-form)
  "Function version of to-symbol for use inside macro bodies at expansion time.
   Converts a controller designator form to a quoted symbol form.
   #'foo, 'foo, and bare foo all become (quote foo). Lambdas pass through."
  (cond
    ;; #'foo  ->  (function foo)
    ((and (consp fn-form)
          (eq (first fn-form) 'function))
     `',(second fn-form))
    ;; 'foo   ->  (quote foo)
    ((and (consp fn-form)
          (eq (first fn-form) 'quote)
          (symbolp (second fn-form)))
     `',(second fn-form))
    ;; bare symbol foo
    ((symbolp fn-form)
     `',fn-form)
    ;; lambda or other compound form — pass through
    (t fn-form)))

(defmacro to-symbol (fn-form)
  "Turn a function designator form (foo, #'foo, or 'foo) into the quoted symbol 'foo.
   All three calls expand to the same thing: 'FOO"
  (to-symbol-form fn-form))

(defun coerce-route-name (name)
  "Turn a route name designator into a keyword for vanilla MyWay.
Strings are uppercased and interned in the KEYWORD package (so
\"index\" → :INDEX and \"admin:users\" → a single keyword whose
name is \"ADMIN:USERS\")."
  (etypecase name
    (null nil)
    (keyword name)
    (symbol (intern (symbol-name name) :keyword))
    (string (intern (string-upcase name) :keyword))))

(defun define-route (method routing-rule &key controller name (regexp nil) (routes *routes*)
                                              module (guard :inherit) (cache :inherit)
                                              (rate-limit :inherit) (atomic t))
  "Register ROUTING-RULE on ROUTES (default `*routes*').
NAME is stored as a MyWay route name keyword (see `coerce-route-name').
MODULE, a string, names the route \"module:name\" in the access log.
GUARD is a guard spec such as (:require :login), or NIL for none. :INHERIT,
the default, means the guard of the module that owns ROUTES. CACHE is the
route's cache policy (see `define-module'), and :INHERIT the module's.
RATE-LIMIT is the route's rate limit (see `define-module'), and :INHERIT the
module's. With ATOMIC NIL, a request to the route doesn't run in a transaction
(see SHISO:*ATOMIC-REQUESTS*).
Module routes should use a short name unique within that module's
mapper (e.g. \"index\"); reverse URLs with `shiso:url' as
\"module:index\". Global `define-routes' may use a unique dotted name
on the shared mapper."
  (rate-limit:validate-rate-limit-spec rate-limit)
  (multiple-value-bind (rule converters)
      (if regexp (values routing-rule nil) (parse-typed-path routing-rule))
    (let* ((label (cond ((and module name)
                         (format nil "~A:~(~A~)" module name))
                        (name (format nil "~(~A~)" name))))
           (param-keys (unless regexp
                        (myway.rule::rule-param-keys (myway.rule::make-rule rule))))
          (name-kw (coerce-route-name name))
          (mapper (routes-mapper routes)))
      (prog1 (myway:connect mapper
                            rule
                            (make-endpoint controller param-keys
                                           :converters converters :regexp regexp
                                           :routes routes :guard guard
                                           :cache cache
                                           :rate-limit rate-limit
                                           ;; An unnamed route counts under
                                           ;; its pattern.
                                           :rate-limit-scope
                                           (or label (format nil "~@[~A:~]~A"
                                                             module routing-rule))
                                           :label label)
                            :method method
                            :name name-kw
                            :regexp regexp)
        (let ((route (myway:find-route mapper rule :method method :name name-kw
                                                   :regexp regexp)))
          (when route
            (setf (gethash route *route-info*)
                  (make-route-info :pattern routing-rule :converters converters
                                   :atomic atomic))))))))

(defmacro define-routes (module &rest args)
  "Register routes on the global `*routes*' mapper.
Prepends :root to paths and prefixes each name with \"MODULE:\" so
names stay unique on the shared mapper (vanilla MyWay has no
namespaces). Prefer `define-module' for normal apps."
  (let ((root (getf args :root ""))
        (routes (member-if #'listp args))
        (module-name (string-downcase (symbol-name module))))
    `(progn
       ,@(loop for (method path controller name) in routes
               for controller-symbol = (to-symbol-form controller)
               for full-path = (concatenate 'string root path)
               for full-name = (concatenate 'string module-name ":" name)
               append (let ((methods (if (listp method) method (list method))))
                        (loop for m in methods
                              collect `(define-route ,m ,full-path
                                         :controller ,controller-symbol
                                         :name ,full-name)))))))

(defun project-root-of (directory)
  "The root of the project that DIRECTORY, a module's, belongs to. It is the
nearest directory above DIRECTORY with a .asd file; a module's own .asd doesn't
count. Without one, it is DIRECTORY if that has a .asd file, or else the
nearest directory above it with static/ or locale/. NIL when there is none."
  (let* ((above (loop for dir = directory then parent
                      for parent = (uiop:pathname-parent-directory-pathname dir)
                      until (equal dir parent)
                      collect parent))
         (system-p (lambda (dir) (uiop:directory-files dir "*.asd"))))
    (or (find-if system-p above)
        (and (funcall system-p directory) directory)
        (find-if (lambda (dir)
                   (or (uiop:directory-exists-p (merge-pathnames "static/" dir))
                       (uiop:directory-exists-p (merge-pathnames "locale/" dir))))
                 above))))

(defun module-relative-directory (module-directory module-name subdirectory)
  "SUBDIRECTORY, such as \"static/\", of the module MODULE-NAME in
MODULE-DIRECTORY, relative to its project's root. A program looks there when
the directory it was compiled from doesn't exist."
  (let ((root (project-root-of module-directory)))
    (if root
        (namestring (uiop:enough-pathname
                     (merge-pathnames subdirectory module-directory) root))
        (format nil "src/modules/~(~A~)/~A" module-name subdirectory))))

(defmacro define-module (name &body options)
  "Define a module with routes on a per-module mapper (un-prefixed).

Usage:
  (define-module articles
    (:urls (:GET         \"/\"       'controllers:index  \"index\")
           ((:GET :POST) \"/create\" 'controllers:create \"create\")))

Each URL spec is (METHOD PATH CONTROLLER NAME &key GUARD CACHE RATE-LIMIT
ATOMIC).
METHOD can be a keyword or a list of keywords.
Routes are registered with their original paths on the module's own
mapper under the short NAME (e.g. :INDEX). Reverse with
(shiso:url \"articles:index\") — the module half selects the mapper;
MyWay only sees the short name.
The module instance is stored in the registry for url generation and mounting.

A :guard option attaches an authentication/authorization guard that runs
before the controller of each route in this module. A URL spec's own :guard
replaces it for that route: :GUARD (:require :login) names another guard, and
:GUARD NIL removes it. A request that no route matches runs no guard, so it
reaches the next module. See `shiso/auth/guards' for the recognized specs
(e.g. (:require :staff)).

A :cache option names the cache policy of each route in the module, and a URL
spec's own :CACHE replaces it for that route. A policy is a name from
`define-cache-policy', such as :page; a name with keys that replace its own,
such as (:page :tags (\"magazine\")); :no-store, :private or :none; or a plist
such as (:public :max-age 60). :CACHE NIL or :NONE gives a route no policy.
Without the option, a route sends no cache headers. See `shiso/cache'.

:atomic nil on a URL spec keeps its requests out of the transaction that a
POST, PUT, PATCH or DELETE request runs in (see SHISO:*ATOMIC-REQUESTS*). Use it
for a controller that does something slow, such as hashing a password, and open
a transaction there with DBI:WITH-TRANSACTION if it needs one.

A :rate-limit option limits how often one client may call each route in the
module, and a URL spec's own :RATE-LIMIT replaces it for that route. A limit
is a name from `define-rate-limit', such as :contact-form; a name with keys
that replace its own, such as (:contact-form :limit 3); a rule such as
(:limit 5 :per :minute :methods :post); or a list of rules. :RATE-LIMIT NIL or
:NONE gives a route no limit. Routes in the module share no count unless a
rule gives the same :SCOPE. See `shiso/rate-limit'.

  (define-module contact
    (:urls ((:GET :POST) \"/\" 'contact \"contact\"
            :rate-limit (:limit 5 :per :hour :methods :post))))

  (define-module magazine
    (:cache (:page :tags (\"magazine\")))
    (:urls (:GET \"/\" 'index \"index\")
           (:GET \"/search\" 'search \"search\" :cache :no-store)))

The module's static/ and locale/ directories are those beside the file that
defines it. A program that runs where they don't exist looks for the same
paths, relative to the project's root, under the current directory.

  (define-module staff
    (:guard (:require :staff))
    (:urls (:GET \"/\" 'index \"index\")
           (:GET \"/help\" 'help \"help\" :guard nil)))"
  (let* ((module-keyword (intern (string-upcase (symbol-name name)) :keyword))
         (urls (cdr (assoc :urls options)))
         (guard (cadr (assoc :guard options)))
         (cache (cadr (assoc :cache options)))
         (rate-limit (rate-limit:validate-rate-limit-spec
                      (cadr (assoc :rate-limit options))))
         (module-routes-var (gensym "MODULE-ROUTES"))
         ;; Detect static directory at compile time
         (source-path (or *compile-file-pathname* *load-pathname*))
         (module-dir (when source-path
                       (uiop:pathname-directory-pathname source-path)))
         (static-dir (when module-dir
                       (merge-pathnames "static/" module-dir)))
         (static-root (when (and static-dir (uiop:directory-exists-p static-dir))
                        (namestring static-dir)))
         (locale-dir (when module-dir
                       (merge-pathnames "locale/" module-dir)))
         (locale-root (when (and locale-dir (uiop:directory-exists-p locale-dir))
                        (namestring locale-dir)))
         (static-relative (when static-root
                            (module-relative-directory module-dir name "static/")))
         (locale-relative (when locale-root
                            (module-relative-directory module-dir name "locale/"))))
    `(progn
       (let ((,module-routes-var (make-instance 'routes :mapper (myway:make-mapper))))
         ,@(loop for url-spec in urls
                 append
                 (destructuring-bind (method path controller route-name
                                      &key (guard :inherit) (cache :inherit)
                                        (rate-limit :inherit) (atomic t))
                     url-spec
                   (let* ((controller-symbol (to-symbol-form controller))
                          (methods (if (listp method) method (list method))))
                     (loop for m in methods
                           collect `(define-route ,m ,path
                                      :controller ,controller-symbol
                                      :name ,route-name
                                      :routes ,module-routes-var
                                      :module ,(string-downcase (symbol-name name))
                                      ,@(unless (eq guard :inherit)
                                          `(:guard ',guard))
                                      ,@(unless (eq cache :inherit)
                                          `(:cache ',cache))
                                      ,@(unless (eq rate-limit :inherit)
                                          `(:rate-limit ',rate-limit))
                                      ,@(unless atomic
                                          `(:atomic nil)))))))
         (modules:register-module ,module-keyword
                          (make-instance 'modules:module
                                         :routes ,module-routes-var
                                         ;; Re-evaluated in a REPL, the
                                         ;; module stays where it's mounted.
                                         :prefix (modules:registered-prefix ,module-keyword)
                                         :static-root ,static-root
                                         :locale-root ,locale-root
                                         :static-relative ,static-relative
                                         :locale-relative ,locale-relative
                                         :guard ',guard
                                         :cache ',cache
                                         :rate-limit ',rate-limit)))
       ',name)))

(defmacro define-application (name () &body options)
  "Define an application that mounts each module at an explicit prefix.

Usage:
  (define-application my-app ()
    (:modules
      (\"\" pages)
      (\"/books\" books)
      (\"/articles\" articles)))

  (:after-database #'seed-data) is called once SHISO:START has connected to
the database and made its tables.

  (:middleware #'add-headers (:accesslog :logger #'record-line))
adds your own Lack middleware. Each entry is anything LACK:BUILDER takes. It
can be a function of the next app, or a variable or form that returns one. It
can also be a keyword such as :ACCESSLOG, alone or with arguments. An entry
that returns NIL is skipped. The first entry is outermost. Your middleware runs
inside SHISO:START's session, locale and CSRF middleware. It runs before static
files, the trailing-slash redirect and the modules. The entries are evaluated
once, when this form is, not on each request.

An unknown option, or an option that appears twice, is an error.

Each entry in :modules is (PREFIX MODULE-NAME &key (SESSIONS T)). The
prefix string is used directly — \"\" means mount at root, \"/books\" means
mount at /books. With :SESSIONS NIL, requests under the prefix get no
session: no session row is read or written, and there is no login and no
CSRF check there. For modules that serve files, such as images.
Modules must be loaded (and their define-module forms evaluated) before
this macro runs so that their routes are in the registry.
Modules are late-bound: the registry is consulted at dispatch time, so
re-evaluating define-module takes effect immediately.
Static files are served by a global middleware under /static/ that searches
the project's static/ directory and per-module static/ directories."
  (let ((seen '()))
    (dolist (option options)
      (unless (and (consp option)
                   (member (car option) '(:modules :middleware :after-database)))
        (error "Unknown option ~S in DEFINE-APPLICATION ~A. The options are ~
:modules, :middleware and :after-database." option name))
      (when (member (car option) seen)
        (error "The option ~S appears more than once in DEFINE-APPLICATION ~A."
               (car option) name))
      (push (car option) seen)))
  (let* ((app-var (intern (string-upcase (symbol-name name))))
         (middleware (cdr (assoc :middleware options)))
         (modules (mapcar #'parse-mount (cdr (assoc :modules options))))
         (sessionless (loop for (prefix nil sessions) in modules
                            unless sessions collect prefix))
         ;; Detect project-wide static/ directory at compile time
         ;; Walk up from the source file's directory to find static/
         (source-path (or *compile-file-pathname* *load-pathname*))
         (static-root (when source-path
                        (loop for dir = (uiop:pathname-directory-pathname source-path)
                                then (uiop:pathname-parent-directory-pathname dir)
                              for static-dir = (merge-pathnames "static/" dir)
                              when (uiop:directory-exists-p static-dir)
                                return (namestring static-dir)
                              until (equal dir (uiop:pathname-parent-directory-pathname dir))))))
    `(progn
      ;; CACHED-STATIC versions URLs from the files the middleware below serves.
      ,@(when static-root
          `((setf shiso/static:*project-static-root* ,(pathname static-root))))
      ;; Run once the database is connected (see shiso/database).
      ,@(let ((after (second (assoc :after-database options))))
          (when after
            `((setf (symbol-value (uiop:find-symbol* '#:*after-database* '#:shiso/database))
                    ,after))))
      (defparameter ,app-var
       (let ((app
       (lack:builder
        ;; The application's own middleware, outermost first: outside
        ;; everything below, so it also sees static files and redirects.
        ,@middleware
        ;; Multi-root static middleware: project static/ + module static/ dirs,
        ;; both found when a request arrives.
        (lambda (app)
          (shiso/static:make-static-middleware
           app
           :path "/static/"
           :project-root ,(and static-root (pathname static-root))))
        ;; Canonical paths have no trailing slash (except "/"). 301 first
        ;; so mounts and routes never see slash-terminated path-info.
        #'shiso/routing:strip-trailing-slash-middleware
        ;; Module mounts. Each mount is a hand-rolled middleware (rather
        ;; than lack's :mount) so that a module which doesn't match the
        ;; request can fall through to the next mounted module instead of
        ;; returning its own 404. The module's lack/component:call returns
        ;; a second value indicating whether it handled the request.
        ,@(loop for (prefix mod-name) in modules
                for mod-kw = (intern (string-upcase (symbol-name mod-name)) :keyword)
                collect `(shiso/routing:make-module-mount-middleware
                          ,prefix ,mod-kw))
        ;; No module took the request: 405 when some route accepts the path
        ;; with another method (modules collect those on a miss), else 404.
        ;; Signalled for shiso/errors' middleware to render.
        (lambda (env)
          (shiso/routing:not-handled
           env
           ',(loop for (prefix mod-name) in modules
                   collect (cons prefix
                                 (intern (string-upcase (symbol-name mod-name)) :keyword))))))))
         ;; Per request: the methods modules collect for the 405.
         (lambda (env)
           (let ((shiso/errors:*allowed-methods* nil))
             (funcall app env)))))
      ;; Read by SHISO:START, which wraps the app in the session middleware.
      (setf (shiso/routing:application-sessionless-prefixes ,app-var) ',sessionless)
      ;; SHISO:URL knows each module's prefix before its first request.
      (let ((mounts ',(loop for (prefix mod-name) in modules
                            collect (cons prefix (intern (string-upcase (symbol-name mod-name))
                                                         :keyword)))))
        (shiso/routing:set-mount-prefixes mounts)
        ;; For the routes with :ATOMIC NIL.
        (setf (shiso/routing:application-mounts ,app-var) mounts))
      ',app-var)))

(defun parse-mount (entry)
  "(PREFIX MODULE-NAME SESSIONS) from a :modules entry of DEFINE-APPLICATION."
  (destructuring-bind (prefix module-name &key (sessions t)) entry
    (when (and (not sessions) (equal prefix ""))
      (error "The module ~A is mounted at \"\" with :sessions nil, but every ~
path starts with \"\". Mount it at a prefix of its own." module-name))
    (list prefix module-name sessions)))

(defun set-mount-prefixes (mounts)
  "Give each registered module in MOUNTS its mount prefix. MOUNTS is a list
of (PREFIX . MODULE-KEYWORD). SHISO:URL then builds the right path before any
request reaches the module, as in a sitemap or an email. A module mounted
twice gets its first prefix, the one dispatch tries first. A request through
the other mount binds its prefix dynamically for that request."
  (let ((done '()))
    (loop for (prefix . module-keyword) in mounts
          for module = (gethash module-keyword modules:*module-registry*)
          when (and module (not (member module-keyword done)))
            do (setf (modules:module-prefix module) prefix)
               (push module-keyword done))))

(defvar *sessionless-prefixes* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key)
  "Application function → the mount prefixes DEFINE-APPLICATION gave
:sessions nil.")

(defun application-sessionless-prefixes (app)
  "The mount prefixes under which APP's requests get no session."
  (values (gethash app *sessionless-prefixes*)))

(defun (setf application-sessionless-prefixes) (prefixes app)
  (setf (gethash app *sessionless-prefixes*) prefixes))

(defvar *application-mounts* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key)
  "Application function → its mounts, a list of (PREFIX . MODULE-KEYWORD).")

(defun application-mounts (app)
  (values (gethash app *application-mounts*)))

(defun (setf application-mounts) (mounts app)
  (setf (gethash app *application-mounts*) mounts))

(defun path-under-prefix (path prefix)
  "PATH as the module mounted at PREFIX sees it, or NIL when it isn't there."
  (let ((length (length prefix)))
    (and (<= length (length path))
         (string= prefix path :end2 length)
         (or (zerop length)
             (= length (length path))
             (char= (char path length) #\/))
         (canonicalize-path (subseq path length)))))

(defun atomic-request-p (app env)
  "False when the route of the application APP that answers ENV was defined with
:ATOMIC NIL. The transaction opens before the request is dispatched, so this
looks for the route itself. As in dispatch, the first route that matches counts:
first by the order of the mounts, then by the order in the module."
  (let ((method (getf env :request-method))
        (path (getf env :path-info)))
    (loop for (prefix . module-name) in (application-mounts app)
          for module = (gethash module-name modules:*module-registry*)
          for local-path = (and module path (path-under-prefix path prefix))
          for route = (and local-path
                           (find-if (lambda (route)
                                      (route-accepts-path-p route method local-path))
                                    (myway:mapper-routes
                                     (routes-mapper (modules:module-routes module)))))
          when route
            do (let ((info (gethash route *route-info*)))
                 (return (or (null info) (route-info-atomic info))))
          finally (return t))))

(defvar *auto-options* t
  "When true, an OPTIONS request for a path some route serves, but not with
OPTIONS, gets 204 with an Allow header instead of 405.")

(defun sort-methods (methods)
  "METHODS without duplicates, in the usual order: GET, HEAD, POST, …"
  (let ((order '(:get :head :post :put :patch :delete :options)))
    (sort (remove-duplicates methods)
          #'< :key (lambda (m) (or (position m order) (length order))))))

(defun not-handled (env mounts)
  "DEFINE-APPLICATION's fallback, when no mounted module took ENV."
  (let ((allowed errors:*allowed-methods*))
    (cond
      ((and allowed *auto-options* (eq (getf env :request-method) :options))
       (list 204
             (list :allow (format nil "~{~A~^, ~}" (sort-methods (cons :options allowed))))
             '()))
      (allowed
       (errors:signal-or-render
        (make-condition 'errors:method-not-allowed :allowed (sort-methods allowed)) env))
      (t
       (errors:signal-or-render
        (make-condition 'errors:not-found :mounts mounts) env)))))

(defparameter +probe-methods+ '(:get :post :put :patch :delete :options))

(defun route-accepts-path-p (route method path)
  "Whether ROUTE matches PATH for METHOD, converters included. Uses MyWay's
rule matcher directly: MYWAY:DISPATCH would call the controller."
  (multiple-value-bind (matchp params)
      (myway.rule:match-rule (myway:route-rule route) method path :allow-head nil)
    (and matchp
         (let* ((info (gethash route *route-info*))
                (converters (and info (route-info-converters info))))
           (or (null converters)
               (nth-value 1 (convert-params
                             (myway.rule::rule-param-keys (myway:route-rule route))
                             params converters)))))))

(defun allowed-methods-for (mapper path)
  "Methods for which some route in MAPPER serves PATH; HEAD with GET."
  (let ((methods (loop for method in +probe-methods+
                       when (some (lambda (route) (route-accepts-path-p route method path))
                                  (myway:mapper-routes mapper))
                         collect method)))
    (if (member :get methods) (append methods '(:head)) methods)))

(defun describe-mount-routes (mounts)
  "Rows (:pattern :methods :name) for the debug 404 page, in the order a
request meets them: static files, the trailing-slash redirect, then each
mounted module's routes."
  (append
   (list (list :pattern "/static/…" :methods '(:get :head)
               :name (format nil "static files: ~A and module static/ dirs"
                             (shiso/static:project-static-root))))
   (list (list :pattern "…/ → 301 without the slash" :methods '(:any)
               :name "trailing slash"))
   (loop for (prefix . module-name) in mounts
         for module = (ignore-errors (modules:get-module module-name))
         when module
           append (loop for route in (myway:mapper-routes
                                      (routes-mapper (modules:module-routes module)))
                        for rule = (myway:route-rule route)
                        for info = (gethash route *route-info*)
                        collect (list :pattern (join-url-path
                                                prefix
                                                (if info
                                                    (route-info-pattern info)
                                                    (myway.rule::rule-url rule)))
                                      :methods (coerce (map-set::map-set-index
                                                        (myway.rule::rule-methods rule))
                                                       'list)
                                      :name (let ((name (myway:route-name route)))
                                              (and name (format nil "~(~A:~A~)"
                                                                module-name name))))))))

(setf errors:*route-describer* 'describe-mount-routes)

(defun strip-trailing-slash-middleware (app)
  "Lack middleware: 301-redirect PATH/ → PATH for any path longer than \"/\".
   Preserves the query string on the Location header.
   A path such as \"//evil.com/\", which a browser would follow to another site,
   isn't redirected, and APP answers it.
   Runs before module mounts so dispatch always sees the canonical form."
  (lambda (env)
    (let* ((path (getf env :path-info))
           (clean (and path
                       (> (length path) 1)
                       (char= (char path (1- (length path))) #\/)
                       (canonicalize-path path))))
      ;; The server has decoded PATH, so "/%2fevil.com/" is "//evil.com/" here.
      (if (internal:safe-local-path-p clean)
          (let* ((qs (getf env :query-string))
                 (location (if (and qs (plusp (length qs)))
                               (concatenate 'string clean "?" qs)
                               clean)))
            (list 301
                  (list :location location)
                  (list "")))
          (funcall app env)))))

(defun make-module-mount-middleware (prefix mod-kw)
  "Return Lack middleware that mounts module MOD-KW at PREFIX.

   On match, moves PREFIX from :path-info into :script-name (Lack convention)
   so guards and helpers can rebuild the original URL via full-path-from-env.
   Unhandled requests restore both keys and fall through to the next mount."
  (let ((prefix (or prefix ""))
        (prefix-len (length (or prefix ""))))
    (lambda (app)
      (lambda (env)
        (let ((path-info (getf env :path-info)))
          (if (and path-info
                   (>= (length path-info) prefix-len)
                   (string= path-info prefix :end1 prefix-len)
                   (or (zerop prefix-len)
                       (= (length path-info) prefix-len)
                       (char= (aref path-info prefix-len) #\/)))
              (let ((mod (modules:get-module mod-kw))
                    (saved-path-info path-info)
                    (saved-script-name (getf env :script-name)))
                (when (plusp prefix-len)
                  (setf (getf env :script-name)
                        (concatenate 'string
                                     (or saved-script-name "")
                                     prefix))
                  (setf (getf env :path-info)
                        (if (= (length path-info) prefix-len)
                            "/"
                            (subseq path-info prefix-len))))
                (multiple-value-bind (response handledp)
                    (let ((modules:*request-module-prefixes*
                            (acons mod-kw prefix modules:*request-module-prefixes*)))
                      (lack/component:call mod env))
                  (cond
                    (handledp response)
                    (t
                     (setf (getf env :path-info) saved-path-info)
                     (if saved-script-name
                         (setf (getf env :script-name) saved-script-name)
                         (remf env :script-name))
                     (funcall app env)))))
              (funcall app env)))))))
