(in-package #:cache-protocol)

(define-condition cache-error (error)
  ((message :initarg :message :reader cache-error-message :initform nil)
   (key :initarg :key :reader cache-error-key :initform nil))
  (:report (lambda (c s)
             (format s "cache error~@[ (~s)~]~@[: ~a~]"
                     (cache-error-key c)
                     (cache-error-message c)))))

(define-condition cache-connection-error (cache-error)
  ((cause :initarg :cause :reader cache-connection-error-cause :initform nil))
  (:report (lambda (c s)
             (format s "cache connection error~@[: ~a~]~@[ (~a)~]"
                     (cache-error-message c)
                     (cache-connection-error-cause c))))
  (:documentation
   "A backend could not reach its server, or lost the connection. CAUSE is
the transport condition (usocket, stream or TLS error), when there is one."))

(define-condition cache-cas-mismatch (cache-error)
  ((expected :initarg :expected :reader cache-cas-mismatch-expected :initform nil)
   (actual :initarg :actual :reader cache-cas-mismatch-actual :initform nil))
  (:report (lambda (c s)
             (format s "cache CAS mismatch for ~s (expected ~s, actual ~s)~@[: ~a~]"
                     (cache-error-key c)
                     (cache-cas-mismatch-expected c)
                     (cache-cas-mismatch-actual c)
                     (cache-error-message c)))))

(define-condition cache-entry-too-large (cache-error)
  ((weight :initarg :weight :reader cache-entry-too-large-weight :initform nil)
   (max-entries :initarg :max-entries :reader cache-entry-too-large-max-entries
                :initform nil)
   (max-weight :initarg :max-weight :reader cache-entry-too-large-max-weight
               :initform nil))
  (:report (lambda (c s)
             (format s "cache entry ~s does not fit: weight ~s, max-weight ~s, max-entries ~s"
                     (cache-error-key c)
                     (cache-entry-too-large-weight c)
                     (cache-entry-too-large-max-weight c)
                     (cache-entry-too-large-max-entries c))))
  (:documentation
   "One entry alone passes the cache's bound (cachetools' \"value too
large\"). Nothing was stored or evicted. Restart CONTINUE skips the store."))
