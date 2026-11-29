(defsystem "coalton-io"
  :long-name "coalton-io"
  :version "0.3"
  :author "Jason Walker"
  :maintainer "Jason Walker"
  :mailto "Jason0@pm.me"
  :license "MIT"
  :depends-on ("uiop" "coalton" "named-readtables" "atomics" "usocket" "usocket-server" "precise-time")
  :components ((:module "src"
                :serial t
                :components
                (;;;
                 ;;; Library Private Packages
                 ;;;
                 (:file "utils")
                 (:module "utilities"
                  :serial t
                  :components ((:file "bt-compat")
                               (:file "atom-compat")
                               (:file "memory-order")
                               (:file "atomics")
                               (:file "garbage-compat")))
                 (:file "thread-exceptions")
                 ;; Load the two main "core classes" files first, before thread-impl/
                 (:file "classes/exceptions")
                 (:file "classes/monad-io")
                 (:module "classes"
                  :serial t
                  :components ((:file "terminal")
                               (:file "file")
                               (:file "thread")
                               (:file "delay")
                               (:file "unique")
                               (:file "random")
                               (:file "mut")
                               (:file "network")
                               (:file "runtime-utils")
                               (:file "conc/scheduler")
                               ))
                 ;; TODO: Finish converting this to use Runtime, then move
                 ;; to gen-impl/conc
                 (:file "thread-impl/data-broadcast-pool")
                 ;; TODO: Move back into gen-impl after io-resource gets moved
                 (:file "gen-impl/io-thread")
                 ;;;
                 ;;; Library Public Packages
                 ;;;
                 ;; These files don't define new, full capability classes. They just
                 ;; do useful things with the capabilities provided by the classes in classes/
                 ;; TODO: Move this into gen-impl or something, to fix load order issues.
                 (:file "io-resource")

                 ;;;
                 ;;; Library Private Packages
                 ;;;
                 (:module "gen-impl"
                  :serial t
                  :components ((:file "io-term")
                               (:file "io-mut")
                               (:file "conc/parking")
                               (:file "conc/io-mvar")
                               (:file "conc/io-future")
                               (:file "conc/io-atomic")
                               (:file "conc/concurrent-group")
                               (:file "conc/stm")
                               (:file "conc/worker-pool")
                               (:file "conc/queues/queues")
                               (:file "conc/queues/bounded-mpmc")
                               (:file "conc/queues/unbounded-mpmc")
                               (:file "conc/bounded-scheduler")
                               (:file "conc/unbounded-scheduler")
                               (:file "conc/tarray")
                               (:file "io-file")
                               (:file "io-random")
                               (:file "io-unique")
                               (:file "io-network")))
                 (:module "io-impl"
                  :serial t
                  :components ((:module "io-runtime"
                                :serial t
                                :components ((:file "runtime")
                                             (:file "delay")
                                             ))
                               (:file "runtime")
                               (:file "simple-io")
                               (:file "loops")
                               (:file "io-thread")
                               (:file "io-delay")
                               (:file "io-mvar")
                               (:file "io-future")
                               (:file "io-file")
                               (:file "conc/parking")
                               (:file "conc/worker-pool")))
                 ;;;
                 ;;; Library Public Packages (Re-Export)
                 ;;;
                 (:file "io-exception")
                 (:file "monad-io")
                 (:file "simple-io")
                 (:file "simple-io-loops")

                 (:file "io-mut")
                 (:file "io-term")
                 (:file "io-random")
                 (:file "io-thread")
                 (:file "io-delay")
                 (:file "io-file")
                 (:file "io-unique")
                 (:file "io-network")
                 (:file "io-all")

                 (:module "conc"
                  :serial t
                  :components ((:file "parking")
                               (:file "queues/queues")
                               (:file "queues/bounded-mpmc")
                               (:file "queues/unbounded-mpmc")
                               (:file "scheduler")
                               (:file "io-future")
                               (:file "io-atomic")
                               (:file "io-mvar")
                               (:file "concurrent-group")
                               (:file "stm")
                               (:file "tarray")
                               (:file "worker-pool")
                               ))

                 (:file "stubs/term")
                 )))
  :description "Functional IO interfaces and implementation for Coalton."
  :long-description "Functional IO interfaces and implementation for Coalton. Includes terminal IO, file system IO, random variables,
mutable variables, multithreading, and several data structures to safely share state between threads."
  :in-order-to ((test-op (test-op "coalton-io/tests"))))

(defsystem "coalton-io/tests"
  :author "Jason Walker"
  :license "MIT"
  :depends-on ("coalton-io"
               "coalton/testing"
               "fiasco")
  :components ((:module "tests"
                :serial t
                :components
                (
                 (:file "test-utils")
                 (:file "simple-io")
                 (:file "simple-io-loops")
                 (:file "exception")
                 (:file "mut")
                 (:file "random")
                 (:file "thread")
                 (:file "thread-async-boundary")
                 (:file "resource")
                 (:file "io-atomic")
                 (:file "mvar")
                 (:module "thread-impl"
                  :serial t
                  :components((:file "runtime--structured-conc")))
                 (:module "io-impl"
                  :serial t
                  :components ((:file "thread")
                               (:file "delay")
                               ))
                 (:module "conc"
                  :serial t
                  :components ((:file "parking")
                               (:file "future")
                               (:file "concurrent-group")
                               (:file "stm")
                               (:file "worker-pool")
                               (:file "queues/bounded-mpmc")
                               (:file "queues/unbounded-mpmc")
                               (:file "tarray")
                               ))
                 (:file "package"))))
  :description "Test system for coalton-io"
  :perform (test-op (op c)
            (uiop:with-current-directory ((asdf:system-source-directory c))
              (uiop:symbol-call '#:coalton-io/tests '#:run-tests))))

(defsystem "coalton-io/docs"
  :author "Jason Walker"
  :license "MIT"
  :depends-on ("coalton-io" "coalton/doc")
  :pathname "pkg"
  :components ((:file "gen-docs"))
  :description "Generate documentation for coalton-io."
  :perform (load-op (op c)
            (uiop:with-current-directory ((asdf:system-source-directory c))
              (uiop:symbol-call '#:coalton-io/docs '#:write-docs))))

(defsystem "coalton-io/examples"
  :author "Jason Walker"
  :license "MIT"
  :depends-on ("coalton-io")
  :components ((:module "examples"
                :serial t
                :components
                ((:file "greeter")
                 (:file "thread-basics")
                 (:file "thread-pool")
                 (:file "thread-pipeline")
                 (:file "hangman")
                 (:file "network-demo")
                 (:file "redis/protocol")
                 (:file "redis/client_cli")
                 (:file "redis/redis"))))
  :description "Example programs for coalton-io.")

(defsystem "coalton-io/benchmarks"
  :author "Jason Walker"
  :license "MIT"
  :depends-on ("coalton-io" "trivial-benchmark" "yason")
  :components ((:module "benchmarks"
                :serial t
                :components
                ((:file "benchmarks")
                 (:file "benchmark-utils")
                 (:file "simple-io")
                 (:file "runtime")
                 (:file "queues")
                 (:file "schedulers")
                 (:file "stm")
                 (:file "mvars")
                 )))
  :description "Benchmarks for coalton-io.")

(defsystem "coalton-io/stress-tests"
  :author "Jason Walker"
  :license "MIT"
  :depends-on ("coalton-io" "coalton/testing" "fiasco" "coalton-io/tests")
  :components ((:module "stress-tests"
                :serial t
                :components
                ((:file "stress-tests")
                 (:file "queues")
                 (:file "stm")
                 (:file "mvar")
                 (:file "package")
                 )))
  :description "Stress test system for coalton-io."
  :perform (test-op (op c)
            (uiop:with-current-directory ((asdf:system-source-directory c))
              (uiop:symbol-call '#:io/stress '#:run-tests))))
