(defpackage #:cache-protocol/telemetry
  (:use #:cl)
  (:nicknames #:stack-cache-telemetry)
  (:export #:cache-collector
           #:make-cache-collector
           #:watch-cache
           #:unwatch-cache))
