(defpackage #:shiso/t/static
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:th #:shiso/t/helpers)))

(in-package #:shiso/t/static)

(defun write-text (path text)
  (th:write-text-file path text))

(defmacro with-temp-dir ((var) &body body)
  `(th:with-temp-dir (,var :prefix "shiso-static-test")
     ,@body))

(defmacro with-clean-static-state (&body body)
  "Isolate manifest specials and the module registry."
  `(th:with-isolated-registries (:static :modules)
     ,@body))

(defun register-test-module (name static-root)
  (let ((mod (make-instance 'shiso:module
                            :routes (make-instance 'shiso:routes
                                                   :mapper (myway:make-mapper))
                            :static-root (namestring
                                          (uiop:ensure-directory-pathname static-root)))))
    (shiso:register-module name mod)
    mod))

(define-test hashed-filename-inserts-before-last-extension ()
  (assert-equal "bar.a3f19c2b4d5e.css"
                (shiso/static::hashed-filename "bar.css" "a3f19c2b4d5e"))
  (assert-equal "foo.min.deadbeef0123.js"
                (shiso/static::hashed-filename "foo.min.js" "deadbeef0123"))
  (assert-equal "README.aabbccddeeff"
                (shiso/static::hashed-filename "README" "aabbccddeeff")))

(define-test strip-content-hash-roundtrip ()
  (assert-equal "home/bar.css"
                (shiso/static::strip-content-hash "home/bar.a3f19c2b4d5e.css"))
  (assert-equal "x/foo.min.js"
                (shiso/static::strip-content-hash "x/foo.min.deadbeef0123.js"))
  (assert-false (shiso/static::strip-content-hash "home/bar.css"))
  (assert-false (shiso/static::strip-content-hash "home/bar.notahex.css"))
  ;; Too short / too long hex segment
  (assert-false (shiso/static::strip-content-hash "home/bar.abc.css"))
  (assert-false (shiso/static::strip-content-hash
                 "home/bar.0123456789abcdef.css")))

(define-test file-content-hash-is-stable ()
  (with-temp-dir (dir)
    (let ((f (merge-pathnames "x.css" dir)))
      (write-text f "body{color:red}")
      (let ((h1 (shiso/static::file-content-hash f))
            (h2 (shiso/static::file-content-hash f)))
        (assert-equal h1 h2)
        (assert-equal 12 (length h1))
        (assert-true (every (lambda (c)
                              (or (char<= #\0 c #\9)
                                  (char<= #\a c #\f)))
                            h1))))))

(define-test manifest-json-roundtrip ()
  (let ((table (make-hash-table :test #'equal)))
    (setf (gethash "home/bar.css" table) "home/bar.aabbccddeeff.css"
          (gethash "a/b.js" table) "a/b.0123456789ab.js")
    (let* ((json (shiso/static::encode-manifest-json table))
           (back (shiso/static::decode-manifest-json json)))
      (assert-equal "home/bar.aabbccddeeff.css"
                    (gethash "home/bar.css" back))
      (assert-equal "a/b.0123456789ab.js"
                    (gethash "a/b.js" back))
      (assert-equal 2 (hash-table-count back)))))

(define-test static-unchanged ()
  (assert-equal "/static/home/bar.css"
                (shiso:static "home/bar.css")))

(define-test collect-static-without-hash-no-manifest ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((mod-static (merge-pathnames "modstatic/" dir))
             (target (merge-pathnames "out/" dir)))
        (write-text (merge-pathnames "bar.css" mod-static) "a{}")
        (register-test-module :home mod-static)
        (shiso:collect-static :target target)
        (assert-true (uiop:file-exists-p
                      (merge-pathnames "home/bar.css" target)))
        (assert-false (uiop:file-exists-p
                       (merge-pathnames "staticfiles.json" target)))
        ;; No hashed sibling
        (assert-equal 1
                      (length (uiop:directory-files
                               (merge-pathnames "home/" target))))))))

(define-test collect-static-skips-ds-store-files ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((mod-static (merge-pathnames "modstatic/" dir))
             (target (merge-pathnames "out/" dir)))
        (write-text (merge-pathnames "bar.css" mod-static) "a{}")
        (write-text (merge-pathnames ".DS_Store" mod-static) "junk")
        (write-text (merge-pathnames "img/.DS_Store" mod-static) "junk")
        (write-text (merge-pathnames "img/logo.png" mod-static) "PNGDATA")
        (register-test-module :home mod-static)
        (shiso:collect-static :target target :hash t)
        (assert-true (uiop:file-exists-p (merge-pathnames "home/bar.css" target)))
        (assert-true (uiop:file-exists-p (merge-pathnames "home/img/logo.png" target)))
        (assert-false (uiop:file-exists-p (merge-pathnames "home/.DS_Store" target)))
        (assert-false (uiop:file-exists-p (merge-pathnames "home/img/.DS_Store" target)))
        (let ((m (shiso/static::decode-manifest-json
                  (uiop:read-file-string (merge-pathnames "staticfiles.json" target)))))
          (assert-equal 2 (hash-table-count m))
          (assert-false (gethash "home/.DS_Store" m)))))))

(define-test collect-static-with-hash-writes-manifest ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((mod-static (merge-pathnames "modstatic/" dir))
             (target (merge-pathnames "out/" dir))
             (src (merge-pathnames "bar.css" mod-static)))
        (write-text src "body{color:blue}")
        (write-text (merge-pathnames "img/logo.png" mod-static) "PNGDATA")
        (register-test-module :home mod-static)
        (shiso:collect-static :target target :hash t)
        (let* ((hash (shiso/static::file-content-hash src))
               (hashed-name (shiso/static::hashed-filename "bar.css" hash))
               (hashed-path (merge-pathnames
                             (concatenate 'string "home/" hashed-name)
                             target))
               (manifest-path (merge-pathnames "staticfiles.json" target)))
          (assert-true (uiop:file-exists-p
                        (merge-pathnames "home/bar.css" target)))
          (assert-true (uiop:file-exists-p hashed-path))
          (assert-true (uiop:file-exists-p
                        (merge-pathnames "home/img/logo.png" target)))
          (assert-true (uiop:file-exists-p manifest-path))
          (let ((m (shiso/static::decode-manifest-json
                    (uiop:read-file-string manifest-path))))
            (assert-equal (concatenate 'string "home/" hashed-name)
                          (gethash "home/bar.css" m))
            (assert-true (gethash "home/img/logo.png" m))))))))

(define-test collect-static-hash-changes-with-content ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((mod-static (merge-pathnames "modstatic/" dir))
             (target (merge-pathnames "out/" dir))
             (src (merge-pathnames "bar.css" mod-static)))
        (write-text src "v1")
        (register-test-module :home mod-static)
        (shiso:collect-static :target target :hash t)
        (let ((h1 (gethash "home/bar.css" shiso/static::*static-manifest*)))
          (write-text src "v2-changed")
          (shiso:collect-static :target target :hash t)
          (let ((h2 (gethash "home/bar.css" shiso/static::*static-manifest*)))
            (assert-false (equal h1 h2))
            ;; Old hashed file still present (no prune)
            (assert-true (uiop:file-exists-p
                          (merge-pathnames h1 target)))
            (assert-true (uiop:file-exists-p
                          (merge-pathnames h2 target)))))))))

(define-test cached-static-with-manifest ()
  (with-clean-static-state
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash "home/bar.css" table) "home/bar.aabbccddeeff.css")
      (setf shiso/static::*static-manifest* table)
      (assert-equal "/static/home/bar.aabbccddeeff.css"
                    (shiso:cached-static "home/bar.css")))))

(define-test cached-static-unknown-path-falls-back ()
  (with-clean-static-state
    (let ((table (make-hash-table :test #'equal)))
      (setf shiso/static::*static-manifest* table)
      (handler-bind ((warning #'muffle-warning))
        (assert-equal "/static/missing/x.css"
                      (shiso:cached-static "missing/x.css"))))))

(define-test cached-static-dev-mtime-query ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((mod-static (merge-pathnames "modstatic/" dir))
             (src (merge-pathnames "bar.css" mod-static)))
        (write-text src "body{}")
        (register-test-module :home mod-static)
        ;; Point project root lookup away from cwd static/ by using module roots only;
        ;; locate-static-file still searches default project static first — ensure
        ;; module registration is enough (path home/bar.css → module home).
        (let ((url (shiso:cached-static "home/bar.css")))
          (assert-true (search "/static/home/bar.css?v=" url)
                       url)
          (let ((mtime1 (parse-integer (subseq url (+ (search "?v=" url) 3)))))
            (sleep 1.1)
            (write-text src "body{color:red}")
            ;; Bump mtime: rewrite is enough on most FS after sleep.
            (let ((url2 (shiso:cached-static "home/bar.css")))
              (let ((mtime2 (parse-integer
                             (subseq url2 (+ (search "?v=" url2) 3)))))
                (assert-true (>= mtime2 mtime1))))))))))

(define-test cached-static-uses-project-static-root ()
  ;; A deployed binary runs outside the project, so the current directory
  ;; has no static/; the root DEFINE-APPLICATION found still versions URLs.
  (with-clean-static-state
    (with-temp-dir (dir)
      (write-text (merge-pathnames "static/assets/icon.png" dir) "png")
      (let ((shiso/static:*project-static-root* (merge-pathnames "static/" dir)))
        (let ((url (shiso:cached-static "assets/icon.png")))
          (assert-true (search "/static/assets/icon.png?v=" url) url))))))

(define-test locate-static-file-strips-hash ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let* ((project (merge-pathnames "static/" dir))
             (file (merge-pathnames "home/bar.css" project)))
        (write-text file "css")
        (let ((found (shiso/static::locate-static-file
                      "home/bar.a3f19c2b4d5e.css"
                      :project-root project
                      :module-roots nil)))
          (assert-true found)
          (assert-true (uiop:file-exists-p found))
          (assert-equal "bar.css" (file-namestring found)))))))

;;; Paths that lead out of the static directories -----------------------------

(defun static-status (path &rest options)
  "The status of PATH from the static middleware made with OPTIONS, or
:PASSED-ON when it serves no file."
  (let* ((app (apply #'shiso/static:make-static-middleware
                     (lambda (env) (declare (ignore env)) :passed-on)
                     options))
         (response (funcall app (th:make-test-env path))))
    (if (consp response) (first response) response)))

(define-test static-middleware-stays-inside-its-roots ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let ((project (merge-pathnames "static/" dir))
            (module (merge-pathnames "modstatic/" dir))
            (secret (merge-pathnames "secret.txt" dir)))
        (write-text (merge-pathnames "a.txt" project) "a")
        (write-text (merge-pathnames "b.txt" module) "b")
        (write-text secret "secret")
        ;; A logical host, such as SBCL's SYS, that leads to SECRET.
        (setf (logical-pathname-translations "SHISOTEST")
              `(("**;*.*.*" ,(merge-pathnames "**/*.*" dir))))
        (flet ((status (path)
                 (static-status path :project-root project
                                     :module-roots `(("mod" . ,module)))))
          (assert-eql 200 (status "/static/a.txt"))
          (assert-eql 200 (status "/static/mod/b.txt"))
          (dolist (path (list "/static/../secret.txt"
                              "/static/mod/../secret.txt"
                              (format nil "/static/~A" (namestring secret))
                              (format nil "/static/mod/~A" (namestring secret))
                              "/static/\\.\\./secret.txt"
                              "/static/~/.profile"
                              "/static/mod/~/.profile"
                              "/static/SHISOTEST:SECRET.TXT"
                              "/static/mod/SHISOTEST:SECRET.TXT"))
            (assert-eq :passed-on (status path) path)))))))

(defun link (target path)
  (ensure-directories-exist (string-right-trim "/" (namestring path)))
  (sb-posix:symlink (string-right-trim "/" (namestring target))
                    (string-right-trim "/" (namestring path))))

(define-test static-middleware-follows-links-only-inside-its-roots ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let ((project (merge-pathnames "static/" dir))
            (module (merge-pathnames "modstatic/" dir))
            (outside (merge-pathnames "outside/" dir)))
        (write-text (merge-pathnames "a.txt" project) "a")
        (write-text (merge-pathnames "b.txt" module) "b")
        (write-text (merge-pathnames "secret.txt" outside) "secret")
        (link (merge-pathnames "secret.txt" outside) (merge-pathnames "file.txt" project))
        (link outside (merge-pathnames "folder/" project))
        (link outside (merge-pathnames "folder/" module))
        (link (merge-pathnames "a.txt" project) (merge-pathnames "alias.txt" project))
        ;; A root may be a link itself.
        (link project (merge-pathnames "current/" dir))
        (dolist (root (list project (merge-pathnames "current/" dir)))
          (flet ((status (path)
                   (static-status path :project-root root :module-roots `(("mod" . ,module)))))
            (assert-eql 200 (status "/static/a.txt") root)
            (assert-eql 200 (status "/static/alias.txt") root)
            (assert-eql 200 (status "/static/mod/b.txt") root)
            (dolist (path '("/static/file.txt" "/static/folder/secret.txt"
                            "/static/mod/folder/secret.txt"))
              (assert-eq :passed-on (status path) path))))))))

(define-test static-files-survive-a-bad-if-modified-since ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (write-text (merge-pathnames "a.txt" dir) "a")
      (let ((app (shiso/static:make-static-middleware
                  (lambda (env) (declare (ignore env)) :passed-on)
                  :project-root dir)))
        (flet ((status (date)
                 (let ((env (th:make-test-env "/static/a.txt"
                                              :headers (list "if-modified-since" date))))
                   (prog1 (first (funcall app env))
                     ;; The request itself isn't changed.
                     (assert-equal date (gethash "if-modified-since" (getf env :headers)))))))
          (dolist (date '("" "yesterday" "Tue, 99 Foo 2026 99:99:99 GMT" "0"))
            (assert-eql 200 (status date) date))
          (assert-eql 200 (status "Tue, 01 Jan 2019 00:00:00 GMT"))
          (assert-eql 304 (status "Fri, 01 Jan 2055 00:00:00 GMT")))))))

;;; A program that runs where it wasn't built ----------------------------------

(define-test static-files-fall-back-to-the-current-directory ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (write-text (merge-pathnames "static/a.txt" dir) "a")
      (let* ((gone (merge-pathnames "built-here/static/" dir))
             (shiso/static:*project-static-root* gone))
        (uiop:with-current-directory (dir)
          (assert-true (uiop:file-exists-p
                        (merge-pathnames "a.txt" (shiso/static:project-static-root))))
          (assert-eql 200 (static-status "/static/a.txt" :project-root gone))
          (assert-eql 200 (static-status "/static/a.txt")))))))

(define-test applications-serve-static-files-without-a-compiled-root ()
  (with-clean-static-state
    (th:with-isolated-registries (:modules)
      (with-temp-dir (dir)
        (write-text (merge-pathnames "static/a.txt" dir) "a")
        ;; Evaluated, not loaded, so there is no source directory to search.
        ;; The expansion names the application in *PACKAGE*.
        (let ((*package* (find-package :shiso/t/static)))
          (eval '(shiso:define-application static-fallback-app () (:modules))))
        (uiop:with-current-directory (dir)
          (assert-eql 200 (first (funcall (symbol-value 'static-fallback-app)
                                          (th:make-test-env "/static/a.txt")))))))))

(define-test collect-static-does-not-copy-a-directory-into-itself ()
  (with-clean-static-state
    (with-temp-dir (dir)
      (let ((static (merge-pathnames "static/" dir)))
        (write-text (merge-pathnames "a.css" static) "a")
        (register-test-module :whole static)
        (let ((*standard-output* (make-broadcast-stream)))
          (shiso:collect-static :target static))
        (assert-false (uiop:directory-exists-p
                       (merge-pathnames "whole/" static)))))))

(define-test module-static-files-follow-the-program ()
  (with-clean-static-state
    (th:with-isolated-registries (:modules)
      (with-temp-dir (dir)
        (let ((built (merge-pathnames "built/" dir))
              (deployed (merge-pathnames "deployed/" dir))
              (source "src/modules/books/routes.lisp"))
          (write-text (merge-pathnames "app.asd" built) "")
          ;; A scaffolded module has a system of its own.
          (write-text (merge-pathnames "src/modules/books/books.asd" built) "")
          (write-text (merge-pathnames "src/modules/books/static/a.css" built) "a")
          (write-text (merge-pathnames source built)
                      "(shiso:define-module books (:urls))")
          (load (merge-pathnames source built))
          (write-text (merge-pathnames "src/modules/books/static/a.css" deployed) "a")
          (uiop:delete-directory-tree built :validate t)
          (uiop:with-current-directory (deployed)
            (assert-eql 200 (static-status "/static/books/a.css"))
            (let ((target (merge-pathnames "collected/" deployed)))
              (let ((*standard-output* (make-broadcast-stream)))
                (shiso:collect-static :target target))
              (assert-true (uiop:file-exists-p
                            (merge-pathnames "books/a.css" target))))))))))

