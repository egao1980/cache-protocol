(in-package #:cache-protocol/tests)

;;; #8: every put (and CACHE-STATS) drops all expired entries, as
;;; cachetools TTLCache does on set and len.

(defun %ticking-cache (&rest args)
  "→ (values cache tick), tick advancing a clock that starts at 1000."
  (let ((now 1000))
    (values (apply #'cache-protocol:make-in-memory-ttl-cache
                   :clock (lambda () now) args)
            (lambda (dt) (incf now dt)))))

(defvar *purge-now* 1000)
(defvar *purge-expired* '())
(defvar *purge-calls* 0)

(cache-protocol:defmemo (%purge-memo
                         :ttl 2
                         :cache (cache-protocol:make-in-memory-ttl-cache
                                 :clock (lambda () *purge-now*) :max-entries 3
                                 :on-evict (lambda (k v reason)
                                             (declare (ignore v))
                                             (push (list k reason) *purge-expired*))))
    (x)
  (incf *purge-calls*)
  (* x 10))

(deftest defmemo-purges-all-expired-on-put
  ;; The cache-ttl demo case: cachetools TTLCache(3, 2) ends at len 1,
  ;; all three keys expired.
  (let ((*purge-now* 1000) (*purge-expired* '()) (*purge-calls* 0))
    (mapc #'%purge-memo '(1 2 3))
    (incf *purge-now* 3)
    (ok (= 10 (%purge-memo 1)))
    (ok (= 4 *purge-calls*))
    (let ((s (cache-protocol:cache-stats (cache-protocol:memo-cache '%purge-memo))))
      (ok (= 1 (getf s :entries)))
      (ok (= 3 (getf s :expirations))))
    (ok (equal '(((1) :expired) ((2) :expired) ((3) :expired))
               (sort (copy-list *purge-expired*) #'< :key #'caar))
        "on-evict :expired once per purged entry")))

(deftest stats-count-only-live-entries
  (multiple-value-bind (c tick)
      (%ticking-cache :max-entries 3)
    (cache-protocol:cache-put c :a 1 :ttl 2)
    (cache-protocol:cache-put c :b 2 :ttl 2)
    (cache-protocol:cache-put c :c 3 :ttl 2)
    (funcall tick 3)
    (cache-protocol:cache-get c :a)          ; drops :a only
    (let ((s (cache-protocol:cache-stats c)))   ; drops :b :c
      (ok (= 0 (getf s :entries)))
      (ok (= 0 (getf s :weight)))
      (ok (= 3 (getf s :expirations))))
    (cache-protocol:cache-put c :a 1 :ttl 2)
    (let ((s (cache-protocol:cache-stats c)))
      (ok (= 1 (getf s :entries)))
      (ok (= 3 (getf s :expirations))))))

(deftest put-purges-before-storing
  (multiple-value-bind (c tick)
      (%ticking-cache :max-entries 3)
    (cache-protocol:cache-put c :a 1 :ttl 2)
    (cache-protocol:cache-put c :b 2 :ttl 5)
    (cache-protocol:cache-put c :c 3)
    (funcall tick 3)
    (cache-protocol:cache-put c :d 4 :ttl 2)  ; drops :a, no size eviction
    (let ((s (cache-protocol:cache-stats c)))
      (ok (= 3 (getf s :entries)))
      (ok (= 1 (getf s :expirations)))
      (ok (= 0 (getf s :evictions))))
    (ok (equal '(:b :c :d) (%keys c)))))

(deftest expiry-heap-matches-a-scan
  ;; Random puts with mixed TTLs, overwrites, incr, deletes: the entries
  ;; left after each purge are exactly those a full scan would keep.
  (let ((seed 8)
        (live (make-hash-table)))          ; key -> expiry or :never
    (flet ((rnd (n)                        ; portable seeded LCG
             (setf seed (mod (+ (* seed 6364136223846793005) 1442695040888963407)
                             (expt 2 64)))
             (mod (ash seed -33) n)))
    (multiple-value-bind (c tick) (%ticking-cache)
      (let ((now 1000))
        (dotimes (i 3000)
          (let ((k (rnd 40))
                (r (rnd 10)))
            (cond
              ((< r 5)
               (let ((ttl (and (plusp (rnd 4)) (1+ (rnd 20)))))
                 (cache-protocol:cache-put c k i :ttl ttl)
                 (setf (gethash k live) (if ttl (+ now ttl) :never))))
              ((< r 6)
               (cache-protocol:cache-incr c k)
               (multiple-value-bind (e found) (gethash k live)
                 (unless (and found (or (eq e :never) (> e now)))
                   (setf (gethash k live) :never))))
              ((< r 7)
               (cache-protocol:cache-delete c k)
               (remhash k live))
              (t (let ((dt (rnd 4)))
                   (funcall tick dt)
                   (incf now dt))))
            (maphash (lambda (k e)
                       (unless (or (eq e :never) (> e now)) (remhash k live)))
                     live)))
        (ok (= (hash-table-count live)
               (getf (cache-protocol:cache-stats c) :entries)))
        (ok (null (set-exclusive-or
                   (loop for k being the hash-keys of live collect k)
                   (%keys c))))
        (let ((heap (cache-protocol::%heap c)))
          (ok (loop for i from 1 below (fill-pointer heap)
                    always (<= (cache-protocol::%entry-expiry
                                (aref heap (floor (1- i) 2)))
                               (cache-protocol::%entry-expiry (aref heap i))))
              "heap order holds")))))))
