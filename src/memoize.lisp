(in-package #:cache-protocol)

(defun memoize (function &key (cache (make-in-memory-ttl-cache)) (key #'list) ttl)
  "Wrap FUNCTION so its primary value is cached in CACHE, any
cache-protocol store. KEY is applied to the call's arguments to make the
cache key (default LIST: the argument list, fine for EQUAL hashing; a
network store needs a key it can serialise). TTL (seconds, or NIL) is
passed to CACHE-PUT. A value too large for the cache is returned and not
stored. A NIL result is cached only by a store that returns CACHE-GET's
second value. Concurrent misses on one key may each call FUNCTION; the
cache itself is thread-safe.
→ (values wrapper cache)."
  (let ((function (coerce function 'function))
        (key (coerce key 'function)))
    (values
     (lambda (&rest args)
       (let ((k (apply key args)))
         (multiple-value-bind (value found) (cache-get cache k)
           (if (or found value)
               value
               (let ((new (apply function args)))
                 (handler-bind ((cache-entry-too-large
                                  (lambda (c)
                                    (let ((r (find-restart 'continue c)))
                                      (when r (invoke-restart r))))))
                   (cache-put cache k new :ttl ttl))
                 new)))))
     cache)))

(defmacro defmemo (name-and-options lambda-list &body body)
  "DEFUN NAME as a memoized function. NAME-AND-OPTIONS is NAME or
 (NAME &key cache key ttl max-entries max-weight weigher on-evict).
CACHE is a form for any store; without it each DEFMEMO gets its own
IN-MEMORY-TTL-CACHE with the given bounds (default: unbounded). KEY and
TTL are as for MEMOIZE. Recursive calls go through the cache.
(MEMO-CACHE 'NAME) returns the cache."
  (destructuring-bind (name &key (cache nil cache-p) (key '#'list) ttl
                              max-entries max-weight weigher on-evict)
      (if (listp name-and-options) name-and-options (list name-and-options))
    (let ((doc (and (stringp (first body)) (rest body) (list (first body))))
          (body (if (and (stringp (first body)) (rest body)) (rest body) body))
          (store (gensym "CACHE"))
          (fn (gensym "FN"))
          (args (gensym "ARGS")))
      `(progn
         (declaim (ftype function ,name))
         (let* ((,store ,(if cache-p
                             cache
                             `(make-in-memory-ttl-cache
                               :max-entries ,max-entries :max-weight ,max-weight
                               :weigher ,weigher :on-evict ,on-evict)))
                (,fn (memoize (lambda ,lambda-list ,@body)
                              :cache ,store :key ,key :ttl ,ttl)))
           (setf (get ',name 'memo-cache) ,store)
           (defun ,name (&rest ,args)
             ,@doc
             (apply ,fn ,args)))
         ',name))))

(defun memo-cache (name)
  "The cache of the function DEFMEMO defined as NAME, or NIL."
  (get name 'memo-cache))
