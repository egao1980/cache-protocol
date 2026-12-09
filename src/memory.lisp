(in-package #:cache-protocol)

(defconstant +monotonic-tick+
  #+(and sbcl (or linux darwin)) 1/1000000000
  #-(and sbcl (or linux darwin)) (/ 1 internal-time-units-per-second)
  "The step of MONOTONIC-SECONDS in seconds. A reading is the start of the
tick it falls in, so the in-memory cache counts a TTL from the end of the
put's tick: an entry is never gone before its TTL has elapsed.")

(defun monotonic-seconds ()
  "Seconds since an arbitrary fixed point, as a rational. The default cache
clock. On SBCL for Linux it reads CLOCK_MONOTONIC and on SBCL for macOS
CLOCK_MONOTONIC_RAW, both to the nanosecond and neither following
wall-clock steps. (SBCL's GET-INTERNAL-REAL-TIME reads
CLOCK_MONOTONIC_COARSE on Linux, which moves in 1-4 ms kernel ticks.)
Elsewhere it is GET-INTERNAL-REAL-TIME. +MONOTONIC-TICK+ is its step."
  #+(and sbcl (or linux darwin))
  (multiple-value-bind (sec nsec)
      (sb-unix:clock-gettime #+linux 1 #+darwin 4)
    (+ sec (/ nsec 1000000000)))
  #-(and sbcl (or linux darwin))
  (/ (get-internal-real-time) internal-time-units-per-second))

;;; An entry is one node of a circular doubly linked list in LRU order:
;;; the sentinel's NEXT is the least recently used entry, its PREV the
;;; most recently used one. An entry with an expiry is also in the
;;; cache's expiry heap, at HEAP-INDEX.
(defstruct (%entry (:constructor %make-entry (key value expiry weight)))
  key value expiry (weight 1) prev next (heap-index nil))

(defun %make-sentinel ()
  (let ((s (%make-entry nil nil nil 0)))
    (setf (%entry-prev s) s (%entry-next s) s)
    s))

(defclass in-memory-ttl-cache (cache-backend)
  ((table :initform (make-hash-table :test #'equal)
          :accessor in-memory-ttl-cache-table)
   (lock :initform (bt2:make-recursive-lock :name "in-memory-ttl-cache")
         :reader in-memory-ttl-cache-lock)
   (clock :initarg :clock :accessor cache-clock
          :initform #'monotonic-seconds)
   (max-entries :initarg :max-entries :initform nil :reader cache-max-entries)
   (max-weight :initarg :max-weight :initform nil :reader cache-max-weight)
   (weigher :initarg :weigher :initform nil :reader cache-weigher)
   (on-evict :initarg :on-evict :initform nil :reader cache-on-evict)
   (lru :initform (%make-sentinel) :reader %lru)
   (total-weight :initform 0 :accessor %total-weight)
   (heap :initform (make-array 16 :adjustable t :fill-pointer 0)
         :reader %heap)
   (hits :initform 0 :accessor %hits)
   (misses :initform 0 :accessor %misses)
   (evictions :initform 0 :accessor %evictions)
   (expirations :initform 0 :accessor %expirations))
  (:documentation
   "Process-local cache with per-entry TTL and optional LRU bounds. Every
operation runs under one lock, so CACHE-INCR and CACHE-CAS are atomic
across threads, as on Redis. CLOCK is a function of no arguments
returning seconds as a real; the default, MONOTONIC-SECONDS, steps by
+MONOTONIC-TICK+ (1 ns on SBCL for Linux and macOS) and does not follow
wall-clock steps.
Every put (and CACHE-STATS) first drops all expired entries, as
cachetools TTLCache does on set and len; an expiry-ordered heap makes that
O(log n) per expired entry and O(1) when none has expired.
MAX-ENTRIES and MAX-WEIGHT (NIL: no bound) bound the cache; a put that
would pass a bound then drops the least recently used entries. WEIGHER, a function of (key value) returning a non-negative
real, weighs an entry (default 1). ON-EVICT, a function of (key value
reason), is called with reason :SIZE or :EXPIRED for each entry the cache
drops, after the lock is released."))

(defun make-in-memory-ttl-cache (&key clock max-entries max-weight weigher on-evict)
  (check-type max-entries (or null (integer 0)))
  (check-type max-weight (or null (real 0)))
  (check-type weigher (or null function symbol))
  (check-type on-evict (or null function symbol))
  (apply #'make-instance 'in-memory-ttl-cache
         :max-entries max-entries :max-weight max-weight
         :weigher weigher :on-evict on-evict
         (and clock (list :clock clock))))

(defun use-in-memory-ttl-cache (&rest args &key clock max-entries max-weight weigher on-evict)
  (declare (ignore clock max-entries max-weight weigher on-evict))
  (setf *cache-backend* (apply #'make-in-memory-ttl-cache args)))

(defun %now (cache)
  "The clock reading as a rational. A float reading is taken exactly
(CL:RATIONAL), so no float reaches the expiry arithmetic."
  (let ((now (funcall (cache-clock cache))))
    (if (floatp now) (rational now) now)))

(defvar *removed*)
(setf (documentation '*removed* 'variable)
      "(key value reason) lists dropped during the current operation, for ON-EVICT.")

(defmacro with-cache-lock ((cache) &body body)
  "Run BODY under CACHE's lock. Entries dropped meanwhile are passed to the
cache's ON-EVICT after the lock is released."
  (let ((c (gensym "CACHE")))
    `(let ((,c ,cache)
           (*removed* '()))
       (unwind-protect
            (bt2:with-recursive-lock-held ((in-memory-ttl-cache-lock ,c))
              ,@body)
         (%notify-removed ,c)))))

(defun %notify-removed (cache)
  (let ((fn (cache-on-evict cache)))
    (when fn
      (loop for (key value reason) in (nreverse *removed*)
            do (funcall fn key value reason)))))

(defun %ttl-seconds (key ttl)
  "TTL as an exact rational, or NIL for no expiry. Called before the lock
is taken, so a bad TTL is reported with no lock held. A float TTL is
RATIONALIZEd (0.1 -> 1/10): added to the clock as a float, a single-float
:ttl would make the expiry a single-float, 24 bits of mantissa, and past
2^24 s (194 days of uptime, or any Unix-time clock) the expiry would be
rounded to whole seconds or minutes. A float infinity is no expiry when
positive and expires at once when negative, as in Python's cachetools; a
NaN signals CACHE-ERROR."
  (cond
   ((null ttl) nil)
   ((not (floatp ttl)) ttl)
   #+sbcl
   ((sb-ext:float-nan-p ttl)
    (error 'cache-error :key key :message (format nil "TTL is not a number: ~s" ttl)))
   #+sbcl
   ((sb-ext:float-infinity-p ttl) (if (plusp ttl) nil 0))
   (t (rationalize ttl))))

(defun %clock-tick (cache)
  "The step of CACHE's clock: +MONOTONIC-TICK+ for the default clock, 0 for
a clock the caller supplied (its readings are taken as exact)."
  (let ((clock (cache-clock cache)))
    (if (or (eq clock #'monotonic-seconds) (eq clock 'monotonic-seconds))
        +monotonic-tick+
        0)))

(defun %expires-at (cache seconds)
  "Absolute expiry SECONDS (a rational from %TTL-SECONDS, or NIL) from now,
or NIL. A clock reading is the start of the tick it falls in, so a positive
TTL counts from the end of that tick: the entry is never gone before
SECONDS have elapsed (and outlives them by at most two ticks). A TTL of 0
or less is gone at once."
  (and seconds
       (+ (%now cache)
          seconds
          (if (plusp seconds) (%clock-tick cache) 0))))


(defun %expired-p (cache entry &optional (now (%now cache)))
  "An entry is gone once its TTL has fully elapsed: expiry <= now."
  (let ((exp (%entry-expiry entry)))
    (and exp (<= exp now))))

;;; LRU list. The caller holds the cache lock.

(defun %unlink (entry)
  (let ((prev (%entry-prev entry))
        (next (%entry-next entry)))
    (setf (%entry-next prev) next
          (%entry-prev next) prev
          (%entry-prev entry) nil
          (%entry-next entry) nil)))

(defun %link-mru (cache entry)
  (let* ((s (%lru cache))
         (last (%entry-prev s)))
    (setf (%entry-prev entry) last
          (%entry-next entry) s
          (%entry-next last) entry
          (%entry-prev s) entry)))

(defun %touch (cache entry)
  (%unlink entry)
  (%link-mru cache entry))

;;; Expiry heap: a binary min-heap on expiry of the entries that have
;;; one. Each entry keeps its index, so removal and re-keying are
;;; O(log n). The caller holds the cache lock.

(defun %heap-set (heap i entry)
  (setf (aref heap i) entry
        (%entry-heap-index entry) i))

(defun %heap-up (heap i)
  (let ((entry (aref heap i)))
    (loop while (plusp i)
          do (let* ((parent (floor (1- i) 2))
                    (p (aref heap parent)))
               (if (< (%entry-expiry entry) (%entry-expiry p))
                   (progn (%heap-set heap i p) (setf i parent))
                   (loop-finish))))
    (%heap-set heap i entry)))

(defun %heap-down (heap i)
  (let ((entry (aref heap i))
        (n (fill-pointer heap)))
    (loop
      (let* ((l (1+ (* 2 i)))
             (r (1+ l))
             (c (cond ((>= l n) (return))
                      ((and (< r n)
                            (< (%entry-expiry (aref heap r))
                               (%entry-expiry (aref heap l))))
                       r)
                      (t l))))
        (unless (< (%entry-expiry (aref heap c)) (%entry-expiry entry))
          (return))
        (%heap-set heap i (aref heap c))
        (setf i c)))
    (%heap-set heap i entry)))

(defun %heap-remove (cache entry)
  (let ((heap (%heap cache))
        (i (%entry-heap-index entry)))
    (when i
      (let ((last (vector-pop heap)))
        (setf (%entry-heap-index entry) nil)
        (unless (eq last entry)
          (%heap-set heap i last)
          (%heap-up heap i)
          (%heap-down heap (%entry-heap-index last)))))))

(defun %set-expiry (cache entry expiry)
  "Set ENTRY's EXPIRY (or NIL) and its place in the expiry heap."
  (setf (%entry-expiry entry) expiry)
  (let ((heap (%heap cache))
        (i (%entry-heap-index entry)))
    (cond ((null expiry) (%heap-remove cache entry))
          (i (%heap-up heap i)
             (%heap-down heap (%entry-heap-index entry)))
          (t (vector-push-extend entry heap)
             (%heap-up heap (1- (fill-pointer heap)))))))

(defun %drop (cache entry reason)
  "Remove ENTRY. REASON :SIZE or :EXPIRED counts it and queues it for
ON-EVICT; NIL (delete, overwrite with a dead TTL) does neither."
  (remhash (%entry-key entry) (in-memory-ttl-cache-table cache))
  (%heap-remove cache entry)
  (%unlink entry)
  (decf (%total-weight cache) (%entry-weight entry))
  (case reason
    (:size (incf (%evictions cache)))
    (:expired (incf (%expirations cache))))
  (when (and reason (cache-on-evict cache))
    (push (list (%entry-key entry) (%entry-value entry) reason) *removed*)))

(defun %live-entry (cache key &key touch)
  "The live entry for KEY, or NIL. Drops an expired entry. TOUCH marks it
most recently used. The caller holds the cache lock."
  (let ((entry (gethash key (in-memory-ttl-cache-table cache))))
    (cond
     ((null entry) nil)
     ((%expired-p cache entry)
      (%drop cache entry :expired)
      nil)
     (t (when touch (%touch cache entry))
        entry))))

(defun %purge-expired (cache &optional (now (%now cache)))
  "Drop every expired entry (reason :EXPIRED), earliest expiry first.
O(1) when none has expired, else O(log n) per entry dropped."
  (let ((heap (%heap cache)))
    (loop while (and (plusp (fill-pointer heap))
                     (%expired-p cache (aref heap 0) now))
          do (%drop cache (aref heap 0) :expired))))

(defun %weigh (cache key value)
  (let ((weigher (cache-weigher cache)))
    (if weigher
        (let ((w (funcall weigher key value)))
          (unless (typep w '(real 0))
            (error 'cache-error :key key
                                :message (format nil "weigher returned ~s, not a non-negative real" w)))
          w)
        1)))

(defun %over-bound-p (cache entry weight)
  "Would storing WEIGHT at ENTRY's key (ENTRY NIL: a new key) pass a bound?"
  (let ((max-n (cache-max-entries cache))
        (max-w (cache-max-weight cache)))
    (or (and max-n (null entry)
             (> (1+ (hash-table-count (in-memory-ttl-cache-table cache))) max-n))
        (and max-w
             (> (+ (%total-weight cache) (- weight (if entry (%entry-weight entry) 0)))
                max-w)))))

(defun %too-large-p (cache weight)
  (let ((max-n (cache-max-entries cache))
        (max-w (cache-max-weight cache)))
    (or (and max-n (< max-n 1))
        (and max-w (> weight max-w)))))

(defun %store (cache key value expiry)
  "Store VALUE at KEY with absolute EXPIRY (or NIL), most recently used.
First drops every expired entry (cachetools TTLCache.__setitem__), then
evicts as the bounds require. → VALUE, or (values NIL weight) when the
entry alone passes a bound (only the expired entries are dropped). The
caller holds the lock."
  (%purge-expired cache)
  (let ((table (in-memory-ttl-cache-table cache))
        (entry (gethash key (in-memory-ttl-cache-table cache))))
    (when (and expiry (<= expiry (%now cache)))
      ;; Gone at once: the put only removes the old value.
      (when entry (%drop cache entry nil))
      (return-from %store value))
    (let ((weight (%weigh cache key value)))
      (when (%too-large-p cache weight)
        (return-from %store (values nil weight)))
      (when (%over-bound-p cache entry weight)
        ;; As cachetools: evict from the LRU end. The key being
        ;; overwritten is not moved first, so it may be evicted itself.
        (loop while (%over-bound-p cache entry weight)
              do (let ((lru (%entry-next (%lru cache))))
                   (%drop cache lru :size)
                   (when (eq lru entry) (setf entry nil)))))
      (cond
       (entry
        (incf (%total-weight cache) (- weight (%entry-weight entry)))
        (setf (%entry-value entry) value
              (%entry-weight entry) weight)
        (%set-expiry cache entry expiry)
        (%touch cache entry))
       (t
        (let ((new (%make-entry key value nil weight)))
          (setf (gethash key table) new)
          (incf (%total-weight cache) weight)
          (%set-expiry cache new expiry)
          (%link-mru cache new))))
      value)))

(defun %signal-too-large (cache key weight value)
  "Signal CACHE-ENTRY-TOO-LARGE with no lock held. Restart CONTINUE skips
the store and returns VALUE."
  (restart-case
      (error 'cache-entry-too-large
             :key key :weight weight
             :max-entries (cache-max-entries cache)
             :max-weight (cache-max-weight cache))
    (continue ()
      :report "Skip storing the entry."
      value)))

(defun %lru-contents (cache)
  "Live (key value) lists, least recently used first. Drops expired
entries first, as cachetools iteration and len skip them. For tests."
  (with-cache-lock (cache)
    (%purge-expired cache)
    (let ((s (%lru cache))
          (now (%now cache)))
      (loop for e = (%entry-next s) then (%entry-next e)
            until (eq e s)
            unless (%expired-p cache e now)
              collect (list (%entry-key e) (%entry-value e))))))

(defun %integer-text-p (string)
  "Redis string2ll syntax: an optional minus sign, then a non-zero digit
and more ASCII digits, or a lone \"0\". \"007\", \"-0\", \"+1\" and \" 1\"
are refused, as INCR refuses them."
  (let* ((len (length string))
         (start (if (and (plusp len) (char= #\- (char string 0))) 1 0)))
    (flet ((digitp (c) (char<= #\0 c #\9)))
      (cond
       ((= start len) nil)
       ((string= string "0") t)
       (t (and (char<= #\1 (char string start) #\9)
               (every #'digitp (subseq string start))))))))

(defmethod cache-get ((cache in-memory-ttl-cache) key &key)
  (with-cache-lock (cache)
    (let ((entry (%live-entry cache key :touch t)))
      (if entry
          (progn (incf (%hits cache))
                 (values (%entry-value entry) t))
          (progn (incf (%misses cache))
                 (values nil nil))))))

(defmethod cache-put ((cache in-memory-ttl-cache) key value &key ttl)
  (check-type ttl (or null real))
  (let ((seconds (%ttl-seconds key ttl)))
    (multiple-value-bind (stored too-large)
        (with-cache-lock (cache)
          (%store cache key value (%expires-at cache seconds)))
      (if too-large
          (%signal-too-large cache key too-large value)
          stored))))

(defmethod cache-delete ((cache in-memory-ttl-cache) key &key)
  (with-cache-lock (cache)
    (let ((live (%live-entry cache key)))
      (when live (%drop cache live nil))
      (and live t))))

(defmethod cache-incr ((cache in-memory-ttl-cache) key &key (delta 1))
  (check-type delta integer)
  ;; Read, add and store under the lock; keep the entry's expiry (Redis
  ;; INCR keeps the TTL). Values and results stay in (signed-byte 64), as
  ;; on Redis. Errors are reported after the lock is released, so handlers
  ;; never run while holding it.
  (multiple-value-bind (new problem too-large)
      (with-cache-lock (cache)
        (let* ((entry (%live-entry cache key))
               (cur (and entry (%entry-value entry)))
               (base (cond
                      ((null cur) 0)
                      ((integerp cur) cur)
                      ((and (stringp cur) (%integer-text-p cur))
                       (parse-integer cur)))))
          (cond
           ((or (null base)
                (not (typep base '(signed-byte 64)))
                (not (typep delta '(signed-byte 64))))
            (values nil (format nil "value is not an integer or out of range: ~s"
                                cur)))
           ((not (typep (+ base delta) '(signed-byte 64)))
            (values nil (format nil "increment or decrement would overflow: ~s + ~s"
                                base delta)))
           (t (let ((sum (+ base delta)))
                (multiple-value-bind (stored too-large)
                    (%store cache key sum (and entry (%entry-expiry entry)))
                  (declare (ignore stored))
                  (values sum nil too-large)))))))
    (when problem
      (error 'cache-error :key key :message problem))
    (if too-large
        (%signal-too-large cache key too-large new)
        new)))

(defmethod cache-cas ((cache in-memory-ttl-cache) key expected new &key ttl)
  (check-type ttl (or null real))
  ;; Compare and store in one critical section: of several threads that
  ;; saw the same EXPECTED, exactly one swaps. The mismatch is signalled
  ;; after the lock is released.
  (let ((seconds (%ttl-seconds key ttl)))
    (multiple-value-bind (swapped actual too-large)
        (with-cache-lock (cache)
          (let* ((entry (%live-entry cache key))
                 (actual (and entry (%entry-value entry))))
            (if (equal actual expected)
                (multiple-value-bind (stored too-large)
                    (%store cache key new (%expires-at cache seconds))
                  (declare (ignore stored))
                  (values t actual too-large))
                (values nil actual))))
      (cond
       (too-large (%signal-too-large cache key too-large new))
       (swapped new)
       (t
        (restart-case
            (error 'cache-cas-mismatch
                   :key key :expected expected :actual actual)
          (use-value (value)
            :report "Use a supplied value (treat CAS as success)"
            value)))))))

(defmethod cache-stats ((cache in-memory-ttl-cache))
  (with-cache-lock (cache)
    (%purge-expired cache)
    (list :hits (%hits cache)
          :misses (%misses cache)
          :evictions (%evictions cache)
          :expirations (%expirations cache)
          :entries (hash-table-count (in-memory-ttl-cache-table cache))
          :weight (%total-weight cache))))

(defmethod cache-reset-stats ((cache in-memory-ttl-cache))
  (with-cache-lock (cache)
    (setf (%hits cache) 0 (%misses cache) 0
          (%evictions cache) 0 (%expirations cache) 0))
  cache)
