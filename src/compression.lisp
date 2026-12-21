(defpackage #:shiso/compression
  (:use #:cl)
  (:local-nicknames (#:sse #:shiso/sse)
                    (#:settei #:almighty-settei))
  (:export
   #:compress-octets))

(in-package #:shiso/compression)

;;;; zstd and Brotli for streams of events, in pure Common Lisp: the vendored
;;;; zstd-pure and brotli-pure, with the streaming encoders Shiso added to
;;;; them. A streamed event is compressed and flushed at once, so the browser
;;;; shows it without waiting for the next. Matches reach back into earlier
;;;; events, so a stream of similar patches compresses well.

(sse:register-encoder
 :zstd "zstd"
 (lambda (window-bits)
   (let ((encoder (zstd-pure:make-stream-encoder :window-log window-bits)))
     (values (lambda (octets) (zstd-pure:compress-flush encoder octets))
             (lambda () (zstd-pure:compress-finish encoder))))))

(sse:register-encoder
 :brotli "br"
 (lambda (window-bits)
   (let ((encoder (brotli-pure:make-stream-encoder :wbits window-bits)))
     (values (lambda (octets) (brotli-pure:compress-flush encoder octets))
             (lambda () (brotli-pure:compress-finish encoder))))))

(defun compress-octets (octets encoding)
  "OCTETS compressed whole with ENCODING, :ZSTD or :BROTLI."
  (ecase encoding
    (:zstd (zstd-pure:compress octets))
    (:brotli (brotli-pure:compress octets))))

(defun min-bytes ()
  (handler-case (or (settei:setting :sse/compression-min-bytes) 256)
    (error () 256)))

(defun compress-one-shot (env body compression)
  "SSE-RESPONSE's compressor: BODY, a string, compressed for ENV when the
client accepts an encoding that COMPRESSION allows and BODY is at least
:sse/compression-min-bytes long."
  (let ((encoding (sse:negotiate-encoding env compression)))
    (if encoding
        (let ((octets (trivial-utf-8:string-to-utf-8-bytes body)))
          (if (>= (length octets) (min-bytes))
              (values (compress-octets octets encoding) encoding)
              (values body nil)))
        (values body nil))))

(setf sse::*one-shot-compressor* 'compress-one-shot)
