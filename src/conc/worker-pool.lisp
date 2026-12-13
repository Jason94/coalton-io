(cl:in-package :cl-user)

(defpackage :io/conc/worker-pool
  (:use
   #:io/gen-impl/conc/worker-pool
   #:io/io-impl/conc/worker-pool)
  (:export
   ;; Re-exports from io/gen-impl/conc/worker-pool
   #:SchedulerMode
   #:Unbounded
   #:Bounded

   #:Task
   #:WorkerPool
   #:new-worker-pool-with
   #:new-worker-pool
   #:do-new-worker-pool
   #:submit-task
   #:submit-chunk
   #:submit-indexed-chunks
   #:request-shutdown

   #:RunnerPool
   #:new-runner-pool-with
   #:new-runner-pool
   #:submit-job
   #:do-submit-job
   
   ;; Re-exports from io/io-impl/conc/worker-pool
   #:submit-job_
   #:do-submit-job_
   ))

(in-package :io/conc/worker-pool)
