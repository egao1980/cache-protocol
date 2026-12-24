(defsystem "cache-protocol"
  :version "0.4.0"
  :description "CLOS cache protocol for cl-stack (get/put/delete/incr/cas + in-memory TTL + LRU, memoize)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("bordeaux-threads")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol")
               (:file "memory")
               (:file "memoize"))
  :in-order-to ((test-op (test-op "cache-protocol/tests"))))

(defsystem "cache-protocol/tests"
  :depends-on ("cache-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "bordeaux-threads")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "restarts-test")
               (:file "ttl-atomicity-test")
               (:file "edge-test")
               (:file "float-ttl-test")
               (:file "evidence-r2-test")
               (:file "clock-test")
               (:file "lru-test")
               (:file "memoize-test")
               (:file "purge-test")
               (:file "parity-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
