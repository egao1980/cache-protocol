(in-package #:cache-protocol/tests)

;;; Parity with cachetools 8.0.5 LRUCache / TTLCache and functools.lru_cache
;;; / cachetools.cached on seeded access sequences. Fixture and generator:
;;; tests/parity/. Each case replays the ops on IN-MEMORY-TTL-CACHE (or
;;; MEMOIZE over it) and compares per-op results, hits, misses, evictions
;;; and final contents in LRU order. :TTL-LEN / :MEMO-TTL-LEN cases (#8)
;;; also compare, after each put (call), CACHE-STATS :ENTRIES with len(cache)
;;; and :EXPIRATIONS with the entries TTLCache.expire() purged so far.

(defparameter *parity-cases*
  (with-open-file (s (asdf:system-relative-pathname
                      "cache-protocol" "tests/parity/cachetools.sexp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:cache-protocol/tests)))
      (loop for c = (read s nil s)
            until (eq c s)
            collect c))))

(defun %clocked (case &rest args)
  "A cache bounded as CASE says, on a settable clock starting at 1000.
→ (values cache set-clock)."
  (let ((now 1000))
    (values (apply #'cache-protocol:make-in-memory-ttl-cache
                   :clock (lambda () now)
                   :max-entries (getf case :max-entries)
                   :max-weight (getf case :max-weight)
                   :weigher (and (getf case :max-weight)
                                 (lambda (k v) (declare (ignore k)) v))
                   args)
            (lambda (dt) (incf now dt)))))

(defun %check-len (check what cache len purged)
  (let ((stats (cache-protocol:cache-stats cache)))
    (funcall check (list :len what) len (getf stats :entries))
    (funcall check (list :expirations what) purged (getf stats :expirations))))

(defun %replay-store (case)
  "Mismatches (descriptions) between CASE and the in-memory cache."
  (let ((size-evictions 0)
        (expired 0)
        (ttl (getf case :ttl))
        (diffs '()))
    (multiple-value-bind (c tick)
        (%clocked case :on-evict (lambda (k v reason)
                                   (declare (ignore k v))
                                   (case reason
                                     (:size (incf size-evictions))
                                     (:expired (incf expired)))))
      (flet ((check (what want got)
               (unless (equal want got)
                 (push (list what :want want :got got) diffs))))
        (loop for op in (getf case :ops)
              for i from 0
              do (ecase (first op)
                   (:get (destructuring-bind (k want) (rest op)
                           (check (list i op) want (cache-protocol:cache-get c k))))
                   (:put (destructuring-bind (k v want &optional len purged) (rest op)
                           (check (list i op) want
                                  (handler-case (progn (cache-protocol:cache-put c k v :ttl ttl)
                                                       :ok)
                                    (cache-protocol:cache-entry-too-large () :too-large)))
                           (when len
                             (%check-len #'check (list i op) c len purged))))
                   (:del (destructuring-bind (k want) (rest op)
                           (check (list i op) want (cache-protocol:cache-delete c k))))
                   (:tick (funcall tick (second op)))))
        (let ((stats (cache-protocol:cache-stats c)))
          (check :hits (getf case :hits) (getf stats :hits))
          (check :misses (getf case :misses) (getf stats :misses))
          (check :evictions (getf case :evictions) (getf stats :evictions))
          (check :on-evict-size (getf case :evictions) size-evictions)
          (check :contents (getf case :contents) (cache-protocol::%lru-contents c))
          (when (eq (getf case :kind) :ttl-len)
            (%check-len #'check :final c (getf case :size) (getf case :expirations))
            (check :on-evict-expired (getf case :expirations) expired)))))
    (nreverse diffs)))

(defun %replay-memo (case)
  (let ((computed nil)
        (diffs '()))
    (multiple-value-bind (c tick) (%clocked case)
      (let ((f (cache-protocol:memoize (lambda (x) (setf computed t) (1+ (* x 7)))
                                       :cache c :ttl (getf case :ttl))))
        (flet ((check (what want got)
                 (unless (equal want got)
                   (push (list what :want want :got got) diffs))))
          (loop for op in (getf case :ops)
                for i from 0
                do (ecase (first op)
                     (:tick (funcall tick (second op)))
                     (:call (destructuring-bind (x y want-computed &optional len purged)
                                (rest op)
                              (setf computed nil)
                              (check (list i op) (list y want-computed)
                                     (list (funcall f x) computed))
                              (when len
                                (%check-len #'check (list i op) c len purged))))))
          (let ((stats (cache-protocol:cache-stats c)))
            (check :hits (getf case :hits) (getf stats :hits))
            (check :misses (getf case :misses) (getf stats :misses))
            (check :size (getf case :size)
                   (length (cache-protocol::%lru-contents c)))
            (when (getf case :expirations)
              (check :expirations (getf case :expirations) (getf stats :expirations)))))))
    (nreverse diffs)))

(defun %replay (case)
  (if (member (getf case :kind) '(:memo-lru :memo-ttl :memo-ttl-len))
      (%replay-memo case)
      (%replay-store case)))

(deftest-parametrize cachetools-parity
    ((case) :ids (mapcar (lambda (c) (getf c :name)) *parity-cases*)
     :rows (mapcar #'list *parity-cases*))
  (let ((diffs (%replay case)))
    (ok (null diffs)
        (format nil "~a agrees with cachetools~@[; first diffs ~s~]"
                (getf case :name) (subseq diffs 0 (min 3 (length diffs)))))))

(deftest cachetools-parity-summary
  (let* ((n (length *parity-cases*))
         (agree (count-if (lambda (c) (null (%replay c))) *parity-cases*)))
    (ok (= agree n) (format nil "~d of ~d cachetools cases agree" agree n))))
