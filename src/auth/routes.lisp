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
  (:urls
   ((:GET :POST) "/login"  'controllers:login-view  "login")
   (:POST        "/logout" 'controllers:logout-view "logout")
   ((:GET :POST) "/signup" 'controllers:signup-view "signup"
    :rate-limit :auth-signup)))
