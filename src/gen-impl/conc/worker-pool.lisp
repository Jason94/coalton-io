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
   #:io/gen-impl/conc/bounded-scheduler
   #:io/gen-impl/conc/unbounded-scheduler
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
  (define-type (Task :a)
    "A task submitted to a worker pool. Can represent a raw task value, a chunk of tasks,
or a shutdown sentinel.

WARNING: For efficiency, `Task` erases the type of one-off tasks at runtime. As such,
`Task` objects cannot be safely submitted into a `WorkerPool` themselves. This should
never be required, in any case.")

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

(coalton-toplevel
  (define-class (Pool :p)
    (request-shutdown
     "Request a shutdown. The threads in the pool will shutdown when all of the jobs already
in the queue are completed.

To immediately stop the threads, use `stop`.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
     (Threads :rt :t :m => :p :rt -> :m Unit))))

;;;
;;; WorkerPool type
;;; 

(coalton-toplevel
  ;; NOTE: It's necessary to peg the worker pool to a particular :rt, because erasing it
  ;; would allow submitting tasks across different runtimes.
  (define-type (WorkerPool :a :rt)
    "A pool of worker threads that execute :a values submitted to the pool."
    (declare WorkerPool% ((Scheduler :s) (Concurrent :c Unit)
                          => UFix                     ;; n-threads
                          *  ConcurrentGroup :c Unit  ;; threads
                          * :s (Task :a)              ;; scheduler
                          -> WorkerPool :a :rt))))

;;;
;;; WorkerPool operations
;;; 

(coalton-toplevel

  (declare worker-op ((BaseIo :i) (Threads :rt :t :i) (Scheduler :s) (Exceptions :i)
                      => forall (:b) UFix * :s (Task :a) * (:a -> :i :b) -> :i Unit))
  (define (worker-op thread-index scheduler op-payload)
    (handle-all
     (rec % ()
       (do
        (task <- (take-item thread-index scheduler))
        (cond
          ((shutdown? task)
           (pure Unit))
          ((chunk? task)
           (do
            (lp:do-foreach (val (from-chunk task))
              (op-payload val))
            (%)))
          (True
           (do
            (op-payload (to-val task))
            (%))))))
     (fn ()
       (worker-op thread-index scheduler op-payload))))

  (declare new-worker-pool-with ((Threads :rt :t :i) (Concurrent :t Unit) (Exceptions :i)
                                 (LiftIo :i :m) (UnliftIo :i :i) (Exceptions :m)
                                 (Scheduler :s)
                                 => forall (:x)
                                 UFix * :s (Task :a) * (:a -> :i :x) -> :m (WorkerPool :a :rt)))
  (define (new-worker-pool-with n-threads scheduler op-payload)
    "Create a new `WorkerPool` backed by `scheduler`.

This transfers ownership of `scheduler` to the `WorkerPool`. Nothing else should use
`scheduler` after this."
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
  (declare submit-task (Threads :rt :t :m => WorkerPool :a :rt * :a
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
                         => WorkerPool :a :rt * :v
                         &key (:timeout-strategy TimeoutStrategy)
                         -> :m Unit))
  (define (submit-chunk pool tasks &key (timeout-strategy NoTimeout))
    "Submit a chunk of tasks to the worker pool. Any jobs submitted after a shutdown
request will be ignored. If `tasks` is a bare `Iterator`, or any other instance of 
`IntoIterator` that produces a shared, mutable iterator, then it will be consumed.

If the worker operation raises an exception, the rest of the chunk will be skipped.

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
                                  => WorkerPool UFix :rt * UFix * UFix * UFix
                                  &key (:timeout-strategy TimeoutStrategy)
                                  -> :m Unit))
  (define (submit-indexed-chunks pool start end chunk-size &key (timeout-strategy NoTimeout))
    "Submit chunks of indexed-work to the worker pool. The first chunk starts at `start`,
and the last chunk ends at `end`, exclusive. Each chunk has size `chunk-size`, except the
last, which has the remaining work.

If the worker operation raises an exception, the rest of the chunk will be skipped.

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
  (define-instance (Pool (WorkerPool :a))
    (define (request-shutdown pool)
      (match pool
        ((WorkerPool% n-threads _ s)
         (lp:do-loop-times (_ n-threads)
           (submit-with (shutdown) NoTimeout s))))))
  )

(coalton-toplevel
  (define-instance (Concurrent (WorkerPool :a :rt) Unit)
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
  (define-type (RunnerPool :i :rt)
    "A pool of worker threads that execute `:i`-type IO operations submitted to the pool."
    (RunnerPool% (WorkerPool (:i Unit) :rt)))

  (declare new-runner-pool-with ((Scheduler :s) (LiftIo :i :m) (UnliftIo :i :i)
                                 (Threads :rt :t :i) (Concurrent :t Unit) (Exceptions :m)
                                 (Exceptions :i)
                                 => UFix * :s (Task (:i Unit)) -> :m (RunnerPool :i :rt)))
  (define (new-runner-pool-with n-threads scheduler)
    "Create a new `RunnerPool` backed by `scheduler`.

This transfers ownership of `scheduler` to the `RunnerPool`. Nothing else should use
`scheduler` after this."
    (map RunnerPool%
         (new-worker-pool-with n-threads scheduler id)))

  (inline)
  (declare submit-job ((LiftIo :i :m) (UnliftIo :r :i) (LiftTo :r :m)
                       (Threads :rt :t :i)
                       => RunnerPool :i :rt * :r Unit
                       &key (:timeout-strategy TimeoutStrategy)
                       -> :m Unit))
  (define (submit-job pool op &key (timeout-strategy NoTimeout))
    "Submit an operation to the runner pool. Any jobs submitted after a shutdown request
will be ignored.

Accepts an optional timeout.

Concurrent:
  - If the pool's scheduler is backed by a bounded data structure, then this can block
    while the scheduler is full."
    (let (RunnerPool% pool) = pool)
    (lift-to
     (with-run-in-io
         (fn (run)
           (submit-task pool
                        (run op)
                        :timeout-strategy timeout-strategy)))))
  )

(coalton-toplevel
  (define-instance (Concurrent (RunnerPool :i :rt) Unit)
    (inline)
    (define (stop (RunnerPool% pool))
      (stop pool))

    (inline)
    (define (await (RunnerPool% pool))
      (await pool))

    (inline)
    (define (mask (RunnerPool% pool))
      (mask pool))

    (inline)
    (define (unmask (RunnerPool% pool))
      (unmask pool))

    (inline)
    (define (unmask-finally (RunnerPool% pool) f)
      (unmask-finally pool f)))
  
  (define-instance (Pool (RunnerPool :i))
    (define (request-shutdown (RunnerPool% pool))
      (request-shutdown pool)))
  )

(defmacro do-submit-job ((pool cl:&key timeout-strategy) cl:&body body)
  "Submit an IO wrapped in `do` notation to the `pool`."
  (cl:if timeout-strategy
         `(submit-job ,pool
                      (do
                       ,@body
                       (pure Unit))
                      :timeout-strategy ,timeout-strategy)
         `(submit-job ,pool
                      (do
                       ,@body
                       (pure Unit)))))

;;;
;;; "Smart" Constructors
;;;

(coalton-toplevel
  (define-type SchedulerMode
    "Select a standard scheduler: `Unbounded` or `Bounded` with a positive capacity
measured in scheduler entries (individual tasks, jobs, or chunks)."
    Unbounded
    (Bounded UFix))

  (declare new-worker-pool ((Threads :rt :t :i) (Concurrent :t Unit) (Exceptions :i)
                            (LiftIo :i :m) (UnliftIo :i :i) (Exceptions :m)
                            => forall (:x)
                            (:a -> :i :x) &key (:n-threads UFix) (:scheduler-mode SchedulerMode)
                            -> :m (WorkerPool :a :rt)))
  (define (new-worker-pool op-payload &key (n-threads 4) (scheduler-mode Unbounded))
    "Create a new `WorkerPool`. Can specify number of threads and the type of scheduler
algorithm used.

Defaults to 4 worker threads and an Unbounded scheduler."
    (do-match scheduler-mode
      ((Unbounded)
       (s <- (lift-io new-unbounded-scheduler))
       (new-worker-pool-with n-threads s op-payload))
      ((Bounded capacity)
       (s <- (lift-io (new-bounded-scheduler capacity)))
       (new-worker-pool-with n-threads s op-payload))))
    
  (declare new-runner-pool ((Threads :rt :t :i) (Concurrent :t Unit) (Exceptions :i)
                            (LiftIo :i :m) (UnliftIo :i :i) (Exceptions :m)
                            => &key (:n-threads UFix) (:scheduler-mode SchedulerMode)
                            -> :m (RunnerPool :i :rt)))
  (define (new-runner-pool &key (n-threads 4) (scheduler-mode Unbounded))
    "Create a new `RunnerPool`. Can specify number of threads and the type of scheduler
algorithm used.

Defaults to 4 worker threads and an Unbounded scheduler."
    (do-match scheduler-mode
      ((Unbounded)
       (s <- (lift-io new-unbounded-scheduler))
       (new-runner-pool-with n-threads s))
      ((Bounded capacity)
       (s <- (lift-io (new-bounded-scheduler capacity)))
       (new-runner-pool-with n-threads s))))
  )

(defmacro do-new-worker-pool ((task-sym cl:&key n-threads scheduler-mode) cl:&body body)
  "Create a worker pool with a handler written in `do` notation. Bind each task to
`task-sym` and optionally specify `:n-threads` and `:scheduler-mode`."
  `(new-worker-pool
    (fn (,task-sym)
      (do
       ,@body))
    ,@(cl:when n-threads
        (cl:list :n-threads n-threads))
    ,@(cl:when scheduler-mode
        (cl:list :scheduler-mode scheduler-mode))))
