(in-package #:cache-protocol)

(defun memoize (function &key (cache (make-in-memory-ttl-cache)) (key #'list) ttl)
  "Return a wrapper caching FUNCTION's primary value, and CACHE.
Signal CACHE-ERROR at construction if CACHE cannot preserve values.
KEY maps the arguments to a cache key. TTL is passed to CACHE-PUT.
Oversized results bypass the cache. Caching NIL requires the presence
flag from CACHE-GET. Concurrent misses may each call FUNCTION."
  (unless (cache-preserves-values-p cache)
    (error 'cache-error
           :message "MEMOIZE needs a value-preserving cache. Configure a serializer."))
  (let ((function (coerce function 'function))
        (key (coerce key 'function)))
    (flet ((lookup (&rest args)
             (let ((k (apply key args)))
               (multiple-value-bind (value found) (cache-get cache k)
                 (when (or found value)
                   (return-from lookup value)))
               (let ((result (apply function args)))
                 (handler-bind ((cache-entry-too-large #'continue))
                   (cache-put cache k result :ttl ttl))
                 result))))
      (values #'lookup cache))))

(defmacro defmemo (name-and-options lambda-list &body body)
  "DEFUN NAME as a memoized function. NAME-AND-OPTIONS is NAME or
 (NAME &key cache key ttl max-entries max-weight weigher on-evict).
CACHE must preserve values. By default each function gets its own
IN-MEMORY-TTL-CACHE with the given bounds. KEY and
TTL are as for MEMOIZE. Recursive calls go through the cache.
(MEMO-CACHE 'NAME) returns the cache."
  (destructuring-bind (name &key (cache nil cache-p) (key '#'list) ttl
                              max-entries max-weight weigher on-evict)
      (if (listp name-and-options) name-and-options (list name-and-options))
    (let ((doc (when (and (stringp (first body)) (rest body))
                 (list (pop body))))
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
