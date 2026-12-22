(defpackage #:shiso/auth/routes
  (:use #:cl)
  (:local-nicknames (#:routing #:shiso/routing)
                    (#:controllers #:shiso/auth/controllers)
                    (#:rate-limit #:shiso/rate-limit)))

(in-package #:shiso/auth/routes)

;; Sign-ups from one client address. An application changes it by defining
;; :auth-signup again, after Shiso loads.
(rate-limit:define-rate-limit :auth-signup
  (:limit 10 :per :hour :methods :post))

(routing:define-module shiso-auth
  ;; The forms hold a CSRF token, and what someone typed.
  (:cache :no-store)
  (:urls
   ;; :atomic nil: hashing a password is slow, and no transaction should wait
   ;; for it.
   ((:GET :POST) "/login"  'controllers:login-view  "login" :atomic nil)
   (:POST        "/logout" 'controllers:logout-view "logout")
   ((:GET :POST) "/signup" 'controllers:signup-view "signup"
    :rate-limit :auth-signup :atomic nil)))
