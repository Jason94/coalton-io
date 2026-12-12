(cl:in-package :cl-user)
(defpackage :io/gen-impl/conc/worker-pool
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/monad/classes
   #:coalton-library/experimental/do-control-core
   #:io/utils
   #:io/threads-exceptions
   #:io/classes/exceptions
   #:io/classes/monad-io
   #:io/classes/thread
   #:io/classes/conc/scheduler
   #:io/gen-impl/conc/group
   )
  (:import-from #:coalton-library/experimental/do-control-core
   #:do-when)
  (:local-nicknames
   (:m #:coalton/math/integral)
   (:it #:coalton/iterator)
   (:lp #:coalton/experimental/do-control-loops)
   (:l #:coalton-library/list))
  (:export
   ;; Library Public
   #:Task
   #:WorkerPool
   #:submit-task
   #:submit-chunk
   #:submit-indexed-chunks
   #:request-shutdown

   #:RunnerPool

   ;; Library Private
   #:new-worker-pool%
   ))
(in-package :io/gen-impl/conc/worker-pool)

(named-readtables:in-readtable coalton:coalton)

;;;
;;; Chunking
;;;

(cl:defvar +shutdown+ (cl:gensym "shutdown-worker-pool"))

(cl:defstruct worker-chunk%
  iterator)

(coalton-toplevel

  (repr :native cl:t)
  (define-type (Task :a))

  (inline)
  (declare shutdown (Void -> Task :a))
  (define (shutdown)
    (lisp (-> Task :a) ()
      +shutdown+))

  (inline)
  (declare shutdown? (Task :a -> Boolean))
  (define (shutdown? task)
    (lisp (-> Boolean) (task)
      (cl:eq task +shutdown+)))

  (inline)
  (declare chunk? (Task :a -> Boolean))
  (define (chunk? task)
    (lisp (-> Boolean) (task)
      (worker-chunk%-p task)))

  (inline)
  (declare to-chunk (it:IntoIterator :v :a => :v -> Task :a))
  (define (to-chunk coll)
    (let itr = (it:into-iter coll))
    (lisp (-> Task :a) (itr)
      (make-worker-chunk% :iterator itr)))

  (inline)
  (declare from-chunk (Task :a -> Iterator :a))
  (define (from-chunk task)
    (lisp (-> Iterator :a) (task)
      (worker-chunk%-iterator task))) 

  (inline)
  (declare to-val (Task :a -> :a))
  (define (to-val task)
    (lisp (-> :a) (task)
      task))

  (inline)
  (declare wrap-task (:a -> Task :a))
  (define (wrap-task val)
    (lisp (-> Task :a) (val)
      val))
  )

;;;
;;; WorkerPool type
;;; 

(coalton-toplevel
  ;; NOTE: It's necessary to peg the worker pool to a particular :rt, because erasing it
  ;; would allow submitting tasks across different runtimes.
  (define-type (WorkerPool :rt :a)
    "A pool of worker threads that execute :a values submitted to the pool."
    (declare WorkerPool% ((Scheduler :s) (Concurrent :c Unit)
                          => UFix                     ;; n-threads
                          *  ConcurrentGroup :c Unit  ;; threads
                          * :s (Task :a)              ;; scheduler
                          -> WorkerPool :rt :a))))

;;;
;;; WorkerPool operations
;;; 

(coalton-toplevel

  (inline)
  (declare worker-op ((BaseIo :i) (Threads :rt :t :i) (Scheduler :s)
                      => forall (:b) UFix * :s (Task :a) * (:a -> :i :b) -> :i Unit))
  (define (worker-op thread-index scheduler op-payload)
    (do
     (task <- (take-item thread-index scheduler))
     (cond
      ((shutdown? task)
       (pure Unit))
      ((chunk? task)
       (do
        (lp:do-foreach (val (from-chunk task))
          (op-payload val))
        (worker-op thread-index scheduler op-payload)))
      (True
       (do
        (op-payload (to-val task))
        (worker-op thread-index scheduler op-payload))))))

  (inline)
  (declare new-worker-pool% ((Threads :rt :t :i) (Concurrent :t Unit)
                             (LiftIo :i :m) (UnliftIo :i :i) (Exceptions :m)
                             (Scheduler :s)
                             => forall (:x)
                             UFix * :s (Task :a) * (:a -> :i :x) -> :m (WorkerPool :rt :a)))
  (define (new-worker-pool% n-threads scheduler op-payload)
    "Low-level worker pool constructor. Public verison in src/gen-impl/conc/worker-pool
supplies conveninet default arguments."
    ;; CONCURRENT:
    ;; - Concurrent concerns are managed by the thread group.
    ;; - If the thread is stopped after the fork completes but before the return, then
    ;;   structured concurrency keeps the forked threads from being orphaned.
    (if (zero? n-threads)
        (raise (InvalidArgument "Worker pool must be initialized with non-zero threads."))
        (do
         (threads <-
           (lift-io 
            (fork-n-threads n-threads
                            ƒi.(worker-op i scheduler op-payload))))
         (pure (WorkerPool% n-threads threads scheduler)))))

  (inline)
  (declare submit-task (Threads :rt :t :m => WorkerPool :rt :a * :a
                        &key (:timeout-strategy TimeoutStrategy)
                        -> :m Unit))
  (define (submit-task pool task &key (timeout-strategy NoTimeout))
    "Submit a job to the worker pool. Any jobs submitted after a shutdown request will
be ignored.

Accepts an optional timeout.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (match pool
      ((WorkerPool% _ _ s)
       (submit-with (wrap-task task) timeout-strategy s))))

  (inline)
  (declare submit-chunk ((Threads :rt :t :m) (it:IntoIterator :v :a)
                         => WorkerPool :rt :a * :v
                         &key (:timeout-strategy TimeoutStrategy)
                         -> :m Unit))
  (define (submit-chunk pool tasks &key (timeout-strategy NoTimeout))
    "Submit a chunk of tasks to the worker pool. Any jobs submitted after a shutdown
request will be ignored. If `tasks` is a bare `Iterator`, or any other instance of 
`IntoIterator` that produces a shared, mutable iterator, then it will be consumed.

Accepts an optional timeout.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (match pool
      ((WorkerPool% _ _ s)
       (do
        (chunk <- (wrap-io (to-chunk tasks)))
        (submit-with chunk timeout-strategy s)))))

  (declare submit-indexed-chunks ((Threads :rt :t :m) (Exceptions :m)
                                  => WorkerPool :rt UFix * UFix * UFix * UFix
                                  &key (:timeout-strategy TimeoutStrategy)
                                  -> :m Unit))
  (define (submit-indexed-chunks pool start end chunk-size &key (timeout-strategy NoTimeout))
    "Submit chunks of indexed-work to the worker pool. The first chunk starts at `start`,
and the last chunk ends at `end`, exclusive. Each chunk has size `chunk-size`, except the
last, which has the remaining work.

Any jobs submitted after a shutdown request will be ignored. Accepts an optional timeout.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (cond
      ((> start end)
       (raise (InvalidArgument "Error: `start` must come before `end`")))
      ((zero? chunk-size)
       (raise (InvalidArgument "Error: `chunk-size` cannot be 0")))
      ((== start end)
       (pure Unit))
      (True
       (let (values n-normal-chunks rem-work) = (m:divmod (- end start) chunk-size))
       (do
        (lp:do-loop-times (i n-normal-chunks)
          (let chunk-start = (+ start (* chunk-size i)))
          (let chunk-end = (+ chunk-start chunk-size))
          (chunk <- (wrap-io (it:range-increasing 1 chunk-start chunk-end)))
          (submit-chunk pool chunk :timeout-strategy timeout-strategy))
        (do-when (not (zero? rem-work))
          (chunk <- (wrap-io (it:range-increasing 1 (- end rem-work) end)))
          (submit-chunk pool chunk :timeout-strategy timeout-strategy))))))

  ;; TODO: Currently, submitting the sentinels does not actually guarantee a shutdown. In
  ;; practice, it does, because the current standard schedulers just wrap a single FIFO
  ;; queue. However, with custom schedulers, or someday with more complex standard
  ;; schedulers, a more sophisticated mechanism for transferring shutdown state to workers
  ;; will be needed. Simplest could be an atomic flag stored inside the pool that workers
  ;; check before each iteration; that would just add an atomic read and branch
  ;; instruction to each iteration.
  ;;
  ;; Additionally, currently tasks can get pushed after a shutdown is requested. If done
  ;; simultaneously with the shutdown request, it can slip some tasks into the pool that
  ;; shouldn't be accepted. If done after a shutdown request, the worst case is that it
  ;; can block if the sentinels fill up a bounded scheduler.
  (declare request-shutdown (Threads :rt :t :m => WorkerPool :rt :a -> :m Unit))
  (define (request-shutdown pool)
    "Request a shutdown. The threads in the pool will shutdown when all of the jobs already
in the queue are completed.

To immediately stop the threads, use `stop`.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (match pool
      ((WorkerPool% n-threads _ s)
       (lp:do-loop-times (_ n-threads)
         (submit-with (shutdown) NoTimeout s)))))
  )

(coalton-toplevel
  (define-instance (Concurrent (WorkerPool :rt :a) Unit)
    (inline)
    (define (stop pool)
      (match pool
        ((WorkerPool% _ threads _)
         (stop threads))))
    (inline)
    (define (await pool)
      (match pool
        ((WorkerPool% _ threads _)
         (do
          (await threads)
          (pure Unit)))))
    (inline)
    (define (mask pool)
      (match pool
        ((WorkerPool% _ threads _)
         (mask threads))))
    (inline)
    (define (unmask pool)
      (match pool
        ((WorkerPool% _ threads _)
         (unmask threads))))
    (inline)
    (define (unmask-finally pool f)
      (match pool
        ((WorkerPool% _ threads _)
         (unmask-finally threads f)))))
  )

;;;
;;; RunnerPool
;;;

(coalton-toplevel

  (repr :transparent)
  (define-type (RunnerPool :rt :i)
    "A pool of worker threads that execute `:i`-type IO operations submitted to the pool."
    (RunnerPool% (WorkerPool :rt (:i Unit))))

  (inline)
  (declare new-runner-pool% ((Scheduler :s) (LiftIo :i :m) (Exceptions :m) (UnliftIo :i :i)
                             (Threads :rt :t :i) (Concurrent :t Unit)
                             => UFix * :s (Task (:i Unit)) -> :m (RunnerPool :rt :i)))
  (define (new-runner-pool% n-threads scheduler)
    "Low-level runner pool constructor. Public verison in src/gen-impl/conc/worker-pool
supplies conveninet default arguments."
    (map RunnerPool%
         (new-worker-pool% n-threads scheduler id)))

  )
