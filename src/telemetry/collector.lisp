(in-package #:cache-protocol/telemetry)

;;; CACHE-STATS as metrics (#6). The numbers are read when the metrics are
;;; collected, so a cache pays nothing per operation.
;;;
;;; What leaves the process: the numbers, and the names the application gave.
;;; Never a key or a value of a cache: they can be private.

(defclass cache-collector ()
  ((caches :initform '() :accessor collector-caches
           :documentation "((name . cache) ...), in the order they were watched.
Replaced as a whole, never changed in place.")
   (lock :initform (stack-concurrency:make-lock :name "cache collector")
         :reader collector-lock))
  (:documentation "A telemetry-protocol collector for the statistics of named caches.
One collector holds all of them: a metric may be exposed only once."))

(defun make-cache-collector ()
  "A CACHE-COLLECTOR that watches nothing yet. Give it to
TELEMETRY-PROTOCOL:REGISTER-COLLECTOR."
  (make-instance 'cache-collector))

(defun watch-cache (collector name cache)
  "Report the statistics of CACHE under NAME, a string: the label `cache` of its
metrics, visible to whoever reads them. A cache already watched under NAME is
replaced. The collector keeps CACHE alive until UNWATCH-CACHE. → CACHE"
  (check-type collector cache-collector)
  (check-type name string)
  (stack-concurrency:with-lock ((collector-lock collector))
    (setf (collector-caches collector)
          (append (remove name (collector-caches collector) :key #'car :test #'string=)
                  (list (cons (copy-seq name) cache)))))
  cache)

(defun unwatch-cache (collector name)
  "Stop reporting the cache watched under NAME. → true when there was one"
  (check-type collector cache-collector)
  (check-type name string)
  (stack-concurrency:with-lock ((collector-lock collector))
    (let ((caches (collector-caches collector)))
      (setf (collector-caches collector)
            (remove name caches :key #'car :test #'string=))
      (and (find name caches :key #'car :test #'string=) t))))

(defparameter *families*
  '((:hits :counter "cache_hits" "Look-ups that found an entry.")
    (:misses :counter "cache_misses" "Look-ups that found none.")
    (:evictions :counter "cache_evictions" "Entries dropped to stay within a bound.")
    (:expirations :counter "cache_expirations" "Entries dropped because their time was over.")
    (:entries :gauge "cache_entries" "Entries in the cache.")
    (:weight :gauge "cache_weight" "Total weight of the entries, in the unit of the cache's weigher."))
  "(indicator-in-CACHE-STATS type family help) for every metric.")

(defmethod telemetry-protocol:collect-metrics ((collector cache-collector))
  "One family per number of CACHE-STATS, one sample per watched cache. A cache
without statistics (NIL) is left out; a family without samples too."
  (let ((statistics (loop for (name . cache)
                            in (stack-concurrency:with-lock ((collector-lock collector))
                                 (collector-caches collector))
                          collect (cons name (cache-protocol:cache-stats cache)))))
    (loop for (indicator type family help) in *families*
          for sample-name = (if (eq type :counter)
                                (concatenate 'string family "_total")
                                family)
          for samples = (loop for (name . plist) in statistics
                              for value = (getf plist indicator)
                              when value
                                collect (telemetry-protocol:make-metric-sample
                                         :name sample-name
                                         :labels (list (cons "cache" name))
                                         :value value))
          when samples
            collect (telemetry-protocol:make-metric-family
                     :name family :type type :help help :samples samples))))
