(defpackage #:shiso/components
  (:use #:cl)
  (:local-nicknames (#:ah #:almighty-html)
                    (#:settei #:almighty-settei)
                    (#:live-reload #:shiso/live-reload)
                    (#:utils #:shiso/utils))
  (:export
   #:ac-csrf-input
   #:ac-live-reload))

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

(ah:define-component ac-live-reload (&key children)
  "A hidden element that reloads the page when you recompile code. Put it in
the page's <body>. It needs Datastar on the page. It renders nothing unless
:server/debugp is true, so it is safe to leave in production templates."
  (declare (ignore children))
  (when (ignore-errors (settei:setting :server/debugp))
    (ah:</> (div :data-init (format nil "@get('~A?mode=datastar', {openWhenHidden: true})" live-reload:*path*)
                 :hidden t))))
