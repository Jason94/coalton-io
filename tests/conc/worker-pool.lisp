(defpackage :coalton-io/tests/conc/worker-pool
  (:use #:coalton #:coalton-prelude #:coalton-testing
     #:coalton-library/experimental/do-control-core
     #:io/tests/utils
     #:io/utils
     #:io/monad-io
     #:io/simple-io
     #:io/exceptions
     #:io/conc/mvar
     #:io/thread
     #:io/conc/future
     #:io/conc/scheduler
     #:io/conc/worker-pool)
  (:local-nicknames
   (:v #:coalton/vector)
   (:e #:coalton/monad/environment)
   (:mt #:io/mut))
  )
(in-package :coalton-io/tests/conc/worker-pool)

(named-readtables:in-readtable coalton:coalton)

(fiasco:define-test-package #:coalton-io/tests/conc/worker-pool-fiasco)
(coalton-fiasco-init #:coalton-io/tests/conc/worker-pool-fiasco)

;;;
;;; WorkerPool tests
;;; 

(define-test test-worker-pool-submit-one-task ()
  (let result =
    (run-io!
     (do
      (result <- new-empty-mvar)
      (pool <-
       (do-new-worker-pool (a)
         (put-mvar result a)))
      (submit-task pool 10)
      (request-shutdown pool)
      (await pool)
      (try-take-mvar result))))
  (is (== (Some 10) result)))

(define-test test-worker-pool-task-raises ()
  (let result =
    (run-io!
     (do
      (result <- new-empty-mvar)
      (pool <-
       (do-new-worker-pool (a :n-threads 1)
         (if (zero? a)
             (raise (TE "Test Error"))
             (put-mvar result a))))
      (submit-task pool 0)
      (submit-task pool 10)
      (request-shutdown pool)
      (await pool)
      (try-take-mvar result))))
  (is (== (Some 10) result)))

(define-test test-worker-pool-submit-chunk ()
  (let result =
    (do-run-io!
      (vec <- (wrap-io (the (Vector UFix)
                            [0 0 0 0 0 0])))
      (pool <-
        (do-new-worker-pool (a)
          (wrap-io
           (v:set! a a vec)
           Unit)))
      (submit-chunk pool [0 1 2])
      (submit-chunk pool [3 4 5])
      (request-shutdown pool)
      (await pool)
      (pure vec)))
  (is (== [0 1 2 3 4 5]
          result)))

(define-test test-worker-pool-chunk-raises-continues-chunk ()
  (let result =
    (do-run-io!
      (vec <- (wrap-io (the (Vector UFix)
                            [0 0 0 0 0 0])))
      (pool <-
        (do-new-worker-pool (a)
          (if (== a 1)
              (raise (TE "Test Error"))
              (wrap-io
               (v:set! a a vec)
               Unit))))
      (submit-chunk pool [0 1 2])
      (submit-chunk pool [3 4 5])
      (request-shutdown pool)
      (await pool)
      (pure vec)))
  (is (== [0 0 2 3 4 5]
          result)))

(define-test test-worker-pool-submit-indexed-chunks ()
  (let result =
    (do-run-io!
      (vec <- (wrap-io (the (Vector UFix)
                            [0 0 0 0 0 0])))
      (pool <-
        (do-new-worker-pool (a)
          (wrap-io
           (v:set! a a vec)
           Unit)))
      (submit-indexed-chunks pool 0 6 4)
      (request-shutdown pool)
      (await pool)
      (pure vec)))
  (is (== [0 1 2 3 4 5]
          result)))

;;;
;;; RunnerPool tests
;;; 

(define-test test-runner-pool-submit-one-job ()
  (let result =
    (run-io!
     (do
      (result <- new-empty-mvar)
      (pool <- (new-runner-pool))
      (do-submit-job_ (pool)
        (put-mvar result 10))
      (request-shutdown pool)
      (await pool)
      (try-take-mvar result)))) 
  (is (== (Some 10) result)))

(define-test test-runner-pool-job-raises ()
  (let result =
    (run-io!
     (try-all
      (do
       (result <- new-empty-mvar)
       (pool <- (new-runner-pool :n-threads 1))
       (do-submit-job_ (pool)
         (raise (TE "Test Error")))
       (do-submit-job_ (pool)
         (put-mvar result 10))
       (request-shutdown pool)
       (await pool)
       (try-take-mvar result)))) )
  (is (== (Some (Some 10)) result)))

(define-test test-runner-pool-submit-envt ()
  (let result =
    (do-run-io!
      (result <- new-empty-mvar)
      (pool <- (new-runner-pool))
      (let job =
        (the (e:EnvT Integer IO Unit)
          (do
           (val <- e:ask-envT)
           (lift-io (put-mvar result val)))))
      (e:run-envT
       (submit-job pool job)
       (the Integer 10))
      (request-shutdown pool)
      (await pool)
      (try-take-mvar result)))
  (is (== (Some 10) result)))
