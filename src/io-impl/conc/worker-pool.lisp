(cl:in-package :cl-user)
(defpackage :io/io-impl/conc/worker-pool
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/monad/classes
   #:io/classes/monad-io
   #:io/classes/exceptions
   #:io/classes/thread
   #:io/classes/conc/scheduler
   #:io/gen-impl/conc/worker-pool
   #:io/io-impl/io-runtime/runtime
   #:io/io-impl/runtime
   #:io/io-impl/simple-io
   )
  (:export
   #:submit-job_
   #:do-submit-job_
   ))
(in-package :io/io-impl/conc/worker-pool)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (inline)
  (declare submit-job_ ((LiftTo IO :m) (LiftIo IO :m)
                        => RunnerPool IO IoRuntime * IO Unit
                        &key (:timeout-strategy TimeoutStrategy)
                        -> :m Unit))
  (define (submit-job_ pool op &key (timeout-strategy NoTimeout))
    "Submit an operation to the runner pool. Any jobs submitted after a shutdown request
will be ignored.

Accepts an optional timeout.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (submit-job pool op :timeout-strategy timeout-strategy))
  )

(defmacro do-submit-job_ ((pool cl:&key timeout-strategy) cl:&body body)
  "Submit an IO wrapped in `do` notation to the `pool`."
  (cl:if timeout-strategy
         `(submit-job_ ,pool
           (do
            ,@body
            (pure Unit))
           :timeout-strategy ,timeout-strategy)
         `(submit-job_ ,pool
           (do
            ,@body
            (pure Unit)))))
