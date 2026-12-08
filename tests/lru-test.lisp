(in-package #:cache-protocol/tests)

;;; #5: LRU bounds, eviction callback, counters.

(defun %keys (c) (mapcar #'first (cache-protocol::%lru-contents c)))

(deftest max-entries-evicts-least-recently-used
  (let* ((evicted '())
         (c (cache-protocol:make-in-memory-ttl-cache
             :max-entries 2
             :on-evict (lambda (k v reason) (push (list k v reason) evicted)))))
    (cache-protocol:cache-put c :a 1)
    (cache-protocol:cache-put c :b 2)
    (cache-protocol:cache-get c :a)          ; :a is now most recent
    (cache-protocol:cache-put c :c 3)        ; evicts :b
    (ok (equal '(:a :c) (%keys c)))
    (ok (equal '((:b 2 :size)) evicted))
    (cache-protocol:cache-put c :a 10)       ; overwrite: no eviction
    (ok (equal '(:c :a) (%keys c)))
    (ok (= 1 (length evicted)))
    (let ((s (cache-protocol:cache-stats c)))
      (ok (= 1 (getf s :hits)))
      (ok (= 0 (getf s :misses)))
      (ok (= 1 (getf s :evictions)))
      (ok (= 2 (getf s :entries))))))

(deftest max-weight-uses-the-weigher
  (let ((c (cache-protocol:make-in-memory-ttl-cache
            :max-weight 10 :weigher (lambda (k v) (declare (ignore k)) (length v)))))
    (cache-protocol:cache-put c 1 "aaaa")
    (cache-protocol:cache-put c 2 "bbbb")
    (cache-protocol:cache-put c 3 "cccc")   ; 12 > 10: evicts 1
    (ok (equal '(2 3) (%keys c)))
    (ok (= 8 (getf (cache-protocol:cache-stats c) :weight)))
    (ok (signals (cache-protocol:cache-put c 4 "xxxxxxxxxxx")
                 'cache-protocol:cache-entry-too-large))
    (ok (equal '(2 3) (%keys c)) "a too-large put changes nothing")
    (ok (equal "y" (handler-bind ((cache-protocol:cache-entry-too-large
                                    (lambda (e) (declare (ignore e)) (continue))))
                     (progn (cache-protocol:cache-put c 4 (make-string 11 :initial-element #\y))
                            "y")))
        "CONTINUE skips the store")
    (ok (null (cache-protocol:cache-get c 4)))))

(deftest expired-entries-go-before-live-ones
  (let* ((now 0)
         (evicted '())
         (c (cache-protocol:make-in-memory-ttl-cache
             :clock (lambda () now) :max-entries 2
             :on-evict (lambda (k v reason) (declare (ignore v)) (push (list k reason) evicted)))))
    (cache-protocol:cache-put c :old 1 :ttl 5)
    (cache-protocol:cache-put c :keep 2)
    (cache-protocol:cache-get c :old)        ; :keep is LRU now
    (setf now 10)
    (cache-protocol:cache-put c :new 3)      ; drops expired :old, keeps :keep
    (ok (equal '(:keep :new) (%keys c)))
    (ok (equal '((:old :expired)) evicted))
    (let ((s (cache-protocol:cache-stats c)))
      (ok (= 0 (getf s :evictions)))
      (ok (= 1 (getf s :expirations))))))

(deftest a-dead-ttl-put-evicts-nothing
  (let ((c (cache-protocol:make-in-memory-ttl-cache :max-entries 1)))
    (cache-protocol:cache-put c :a 1)
    (cache-protocol:cache-put c :b 2 :ttl 0)
    (ok (equal '(:a) (%keys c)))
    (cache-protocol:cache-put c :a 3 :ttl -1)
    (ok (null (%keys c)) "it removes the old value of its own key")))

(deftest cache-get-tells-a-stored-nil-from-a-miss
  (let ((c (cache-protocol:make-in-memory-ttl-cache)))
    (cache-protocol:cache-put c :k nil)
    (ok (equal '(nil t) (multiple-value-list (cache-protocol:cache-get c :k))))
    (ok (equal '(nil nil) (multiple-value-list (cache-protocol:cache-get c :z))))
    (cache-protocol:cache-reset-stats c)
    (ok (= 0 (getf (cache-protocol:cache-stats c) :hits)))))

(deftest on-evict-runs-without-the-lock
  (let* ((c nil)
         (seen '()))
    (setf c (cache-protocol:make-in-memory-ttl-cache
             :max-entries 1
             :on-evict (lambda (k v reason)
                         (declare (ignore v reason))
                         ;; Another thread could not take the lock if we held it.
                         (let ((th (bt2:make-thread
                                    (lambda () (cache-protocol:cache-get c :probe)))))
                           (bt2:join-thread th))
                         (push k seen))))
    (cache-protocol:cache-put c :a 1)
    (cache-protocol:cache-put c :b 2)
    (ok (equal '(:a) seen))))

(deftest bounded-cache-is-thread-safe
  (let* ((c (cache-protocol:make-in-memory-ttl-cache
             :max-entries 50 :max-weight 120
             :weigher (lambda (k v) (declare (ignore k)) (1+ (mod v 4)))))
         (threads (loop for tid below 8
                        collect (let ((tid tid))
                                  (bt2:make-thread
                                   (lambda ()
                                     (loop for i below 5000
                                           for k = (mod (+ (* tid 31) (* i 7)) 200)
                                           do (case (mod i 4)
                                                (0 (cache-protocol:cache-get c k))
                                                (1 (cache-protocol:cache-delete c k))
                                                (t (cache-protocol:cache-put c k i))))))))))
    (mapc #'bt2:join-thread threads)
    (let* ((s (cache-protocol:cache-stats c))
           (contents (cache-protocol::%lru-contents c)))
      (ok (<= (getf s :entries) 50))
      (ok (<= (getf s :weight) 120))
      (ok (= (getf s :entries) (length contents)) "the LRU list matches the table")
      (ok (= (getf s :weight) (reduce #'+ contents :key (lambda (e) (1+ (mod (second e) 4)))))
          "the weight total matches the entries")
      (ok (= (* 8 1250) (+ (getf s :hits) (getf s :misses)))))))
