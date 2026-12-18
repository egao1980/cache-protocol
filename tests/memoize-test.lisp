(in-package #:cache-protocol/tests)

;;; #5: MEMOIZE / DEFMEMO over any store.

(defvar *fib-calls* 0)

(cache-protocol:defmemo (memo-fib :max-entries 100) (n)
  "Fibonacci, memoized."
  (incf *fib-calls*)
  (if (< n 2) n (+ (memo-fib (- n 1)) (memo-fib (- n 2)))))

(deftest defmemo-caches-recursive-calls
  (setf *fib-calls* 0)
  (ok (= 12586269025 (memo-fib 50)))
  (ok (= 51 *fib-calls*) "each n computed once")
  (ok (= 12586269025 (memo-fib 50)))
  (ok (= 51 *fib-calls*))
  (ok (typep (cache-protocol:memo-cache 'memo-fib) 'cache-protocol:in-memory-ttl-cache))
  (ok (equal "Fibonacci, memoized." (documentation 'memo-fib 'function))))

(deftest memoize-key-function-and-ttl
  (let* ((now 0)
         (calls 0)
         (c (cache-protocol:make-in-memory-ttl-cache :clock (lambda () now)))
         (f (cache-protocol:memoize (lambda (a b) (incf calls) (+ a b))
                                    :cache c :ttl 10
                                    :key (lambda (a b) (declare (ignore b)) a))))
    (ok (= 3 (funcall f 1 2)))
    (ok (= 3 (funcall f 1 99)) "the key ignores B")
    (ok (= 1 calls))
    (setf now 10)
    (ok (= 100 (funcall f 1 99)) "recomputed after the TTL")
    (ok (= 2 calls))))

(deftest memoize-caches-nil-and-skips-too-large
  (let* ((calls 0)
         (f (cache-protocol:memoize (lambda (x) (incf calls) (and (> x 0) (make-list x)))
                                    :cache (cache-protocol:make-in-memory-ttl-cache
                                            :max-weight 3
                                            :weigher (lambda (k v) (declare (ignore k)) (length v))))))
    (funcall f 0)
    (funcall f 0)
    (ok (= 1 calls) "a NIL result is a hit the second time")
    (ok (= 5 (length (funcall f 5))) "too large: returned, not stored")
    (funcall f 5)
    (ok (= 3 calls))))

(defclass one-value-store (cache-protocol:cache-backend)
  ((table :initform (make-hash-table :test #'equal) :reader store-table)))

(defmethod cache-protocol:cache-get ((s one-value-store) key &key)
  (gethash key (store-table s)))         ; primary value only, like a network store

(defmethod cache-protocol:cache-put ((s one-value-store) key value &key ttl)
  (declare (ignore ttl))
  (setf (gethash key (store-table s)) value))

(defclass text-store (one-value-store) ())

(defmethod cache-protocol:cache-preserves-values-p ((store text-store))
  nil)

(deftest memoize-requires-value-preservation
  (ok (cache-protocol:cache-preserves-values-p
       (cache-protocol:make-in-memory-ttl-cache)))
  (ok (signals (cache-protocol:memoize #'identity :cache (make-instance 'text-store))
               'cache-protocol:cache-error)))

(deftest memoize-over-another-store
  (let* ((calls 0)
         (f (cache-protocol:memoize (lambda (x) (incf calls) (* x x))
                                    :cache (make-instance 'one-value-store)
                                    :key #'princ-to-string)))
    (ok (= 49 (funcall f 7)))
    (ok (= 49 (funcall f 7)))
    (ok (= 1 calls))))

(deftest memoize-is-thread-safe
  (let* ((f (cache-protocol:memoize (lambda (x) (* x 3))
                                    :cache (cache-protocol:make-in-memory-ttl-cache
                                            :max-entries 16)))
         (bad 0)
         (lock (bt2:make-lock))
         (threads (loop repeat 8
                        collect (bt2:make-thread
                                 (lambda ()
                                   (loop for i below 4000
                                         for x = (mod (* i 13) 40)
                                         unless (= (funcall f x) (* x 3))
                                           do (bt2:with-lock-held (lock) (incf bad))))))))
    (mapc #'bt2:join-thread threads)
    (ok (= 0 bad))))
