(defpackage #:shiso/components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:utils #:shiso/utils))
  (:export
   #:ac-csrf-input))

(in-package #:shiso/components)

;;;; The few components every Shiso page needs.

(ah:define-component ac-csrf-input (&key children)
  "The hidden `_csrf_token' input. Put it in every form that changes state;
the CSRF middleware rejects a submission without it. It renders nothing
outside a request or without a session."
  (declare (ignore children))
  (let ((token (and shiso/requests:*request* (utils:csrf-token-value))))
    (when token
      (ah:</> (input :type "hidden" :name "_csrf_token" :value token)))))
