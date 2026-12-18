(defpackage #:cache-protocol
  (:use #:cl)
  (:nicknames #:stack-cache)
  (:export #:cache-error
           #:cache-error-message
           #:cache-error-key
           #:cache-cas-mismatch
           #:cache-cas-mismatch-expected
           #:cache-cas-mismatch-actual

           #:cache-backend
           #:*cache-backend*

           #:cache-preserves-values-p
           #:cache-get
           #:cache-put
           #:cache-delete
           #:cache-incr
           #:cache-cas

           #:in-memory-ttl-cache
           #:make-in-memory-ttl-cache
           #:use-in-memory-ttl-cache
           #:cache-clock
           #:cache-connection-error
           #:cache-connection-error-cause
           #:monotonic-seconds
           #:+monotonic-tick+

           #:cache-max-entries
           #:cache-max-weight
           #:cache-weigher
           #:cache-on-evict
           #:cache-stats
           #:cache-reset-stats
           #:cache-entry-too-large
           #:cache-entry-too-large-weight
           #:cache-entry-too-large-max-entries
           #:cache-entry-too-large-max-weight

           #:memoize
           #:defmemo
           #:memo-cache))

(in-package #:cache-protocol)
