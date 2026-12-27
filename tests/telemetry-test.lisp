(in-package #:cache-protocol/tests)

;;; #6: CACHE-STATS on a Prometheus page, through telemetry-protocol.

(defun page-with (collector)
  "What a scrape of an application with COLLECTOR reads."
  (let ((backend (telemetry-protocol:make-aggregating-telemetry-backend)))
    (telemetry-protocol:register-collector backend collector)
    (telemetry-protocol:render-prometheus backend)))

(defun page-lines (page)
  (uiop:split-string page :separator '(#\Newline)))

(defun page-has-p (line page)
  (and (member line (page-lines page) :test #'string=) t))

(defclass store-without-statistics () ())

(deftest metrics-of-named-caches
  (let* ((now 1000)
         (users (cache-protocol:make-in-memory-ttl-cache :max-entries 2 :clock (lambda () now)))
         (pages (cache-protocol:make-in-memory-ttl-cache :weigher (lambda (k v)
                                                                    (declare (ignore k))
                                                                    (length v))))
         (collector (cache-protocol/telemetry:make-cache-collector)))
    (ok (string= (page-with collector) "") "no caches, no metrics")
    (ok (eq users (cache-protocol/telemetry:watch-cache collector "users" users)))
    (cache-protocol/telemetry:watch-cache collector "pages" pages)
    (cache-protocol/telemetry:watch-cache collector "remote"
                                          (make-instance 'store-without-statistics))
    (cache-protocol:cache-put users "a" 1 :ttl 5)
    (cache-protocol:cache-put users "b" 2)
    (cache-protocol:cache-put users "c" 3)  ; drops a
    (cache-protocol:cache-get users "b")
    (cache-protocol:cache-get users "c")
    (cache-protocol:cache-get users "nobody")
    (cache-protocol:cache-put users "d" 4 :ttl 5) ; drops b
    (cache-protocol:cache-put pages "/" "twelve chars")
    (incf now 10)                       ; d is over
    (let ((page (page-with collector)))
      (dolist (line '("# TYPE cache_hits_total counter"
                      "cache_hits_total{cache=\"users\"} 2.0"
                      "cache_misses_total{cache=\"users\"} 1.0"
                      "cache_evictions_total{cache=\"users\"} 2.0"
                      "cache_expirations_total{cache=\"users\"} 1.0"
                      "# TYPE cache_entries gauge"
                      "cache_entries{cache=\"users\"} 1.0"
                      "cache_hits_total{cache=\"pages\"} 0.0"
                      "cache_weight{cache=\"pages\"} 12.0"))
        (ok (page-has-p line page) line))
      (ok (= 1 (count "# TYPE cache_hits_total counter" (page-lines page) :test #'string=))
          "each family once")
      (ok (not (search "remote" page)) "a store without statistics is left out"))
    (ok (cache-protocol/telemetry:unwatch-cache collector "users"))
    (ok (not (cache-protocol/telemetry:unwatch-cache collector "users")))
    (ok (not (search "users" (page-with collector))))
    (cache-protocol/telemetry:watch-cache collector "pages" users)
    (ok (page-has-p "cache_hits_total{cache=\"pages\"} 2.0" (page-with collector))
        "a name watched again: the new cache")))

(deftest metrics-hold-no-key-and-no-value
  (let ((cache (cache-protocol:make-in-memory-ttl-cache :max-entries 1))
        (collector (cache-protocol/telemetry:make-cache-collector)))
    (cache-protocol/telemetry:watch-cache collector "sessions" cache)
    (cache-protocol:cache-put cache "anna@example.org" "token-of-anna")
    (cache-protocol:cache-put cache "bert@example.org" "token-of-bert")
    (cache-protocol:cache-get cache "bert@example.org")
    (cache-protocol:cache-get cache "carl@example.org")
    (let ((page (page-with collector)))
      (ok (search "cache=\"sessions\"" page))
      (dolist (private '("example.org" "anna" "bert" "carl" "token"))
        (ok (not (search private page)) private)))))
