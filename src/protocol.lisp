(in-package #:cache-protocol)

(defclass cache-backend () ())

(defvar *cache-backend* nil)

(defgeneric cache-preserves-values-p (cache)
  (:documentation "Can CACHE return stored values without changing their types?
The default preserves compatibility with existing Lisp stores. Text stores
must return NIL unless configured with a suitable serializer.")
  (:method ((cache t)) t))

(defgeneric cache-get (cache key &key)
  (:documentation "Return the value for KEY, or NIL if missing/expired. A backend may
   return a second value, T when the key was present, so a stored NIL can
   be told from a miss."))

(defgeneric cache-put (cache key value &key ttl)
  (:documentation "Store VALUE at KEY. TTL is seconds from now as a real (fractions
   allowed), or NIL (no expiry). The entry is gone once TTL has elapsed.
   → VALUE."))

(defgeneric cache-delete (cache key &key)
  (:documentation "Delete KEY. → T if a value was present."))

(defgeneric cache-incr (cache key &key delta)
  (:documentation "Atomically add DELTA (an integer, default 1) to an integer value.
   Missing key starts at 0; the entry keeps its TTL. A value that is not an
   integer (or integer text) signals CACHE-ERROR. → new integer."))

(defgeneric cache-cas (cache key expected new &key ttl)
  (:documentation "Atomic compare-and-set: if the current value equals EXPECTED, store
   NEW with TTL (NIL: no expiry). EXPECTED NIL matches a missing key.
   Mismatch → CACHE-CAS-MISMATCH with USE-VALUE restart."))

(defgeneric cache-stats (cache)
  (:documentation "→ plist :HITS :MISSES (CACHE-GET lookups), :EVICTIONS (dropped
   for a bound), :EXPIRATIONS, :ENTRIES, :WEIGHT; NIL when the backend keeps
   no counters.")
  (:method ((cache t)) nil))

(defgeneric cache-reset-stats (cache)
  (:documentation "Zero the hit / miss / eviction / expiration counters. → CACHE.")
  (:method ((cache t)) cache))
