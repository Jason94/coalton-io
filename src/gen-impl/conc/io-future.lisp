(cl:in-package :cl-user)
(defpackage :io/gen-impl/conc/future
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton/monad/classes
   #:coalton/experimental/do-control-core
   #:io/utils
   #:io/utilities/garbage-compat
   #:io/threads-exceptions
   #:io/classes/exceptions
   #:io/classes/monad-io
   #:io/classes/thread
   #:io/gen-impl/conc/mvar
   )
  (:import-from #:io/utilities/bt-compat
   #:monotonic-ms)
  (:export
   #:Future
   #:Promise

   #:FutureException
   #:AbandonedPromise
   
   #:new-future
   #:fork-future
   #:satisfy-future
   #:await-future
   #:fail-future
   #:try-read-future

   #:do-fork-future
   ))
(in-package :io/gen-impl/conc/future)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (define-type (Future :a)
    "A concurrent value that starts empty, and can be satisfied or failed by the
associated `Promise`. Once a future is completed, it cannot be overwritten."
    (Future% (MVar (Result Dynamic :a))
             (WeakPointer (Promise :a))))

  (inline)
  (declare f-mvar% (Future :a -> MVar (Result Dynamic :a)))
  (define (f-mvar% (Future% mvar _))
    mvar)

  (inline)
  (declare f-prom% (Future :a -> WeakPointer (Promise :a)))
  (define (f-prom% (Future% _ prm))
    prm)

  (define-type (Promise :a)
    "Used to satisfy or fail the associated `Future`."
    (Promise% (MVar (Result Dynamic :a))))

  (inline)
  (declare p-mvar% (Promise :a -> MVar (Result Dynamic :a)))
  (define (p-mvar% (Promise% mvar))
    mvar)

  (define-exception FutureException
    AbandonedPromise)

  (inline)
  (declare new-future (Threads :rt :t :m => :m (Tuple (Future :a) (Promise :a))))
  (define new-future
    "Create a new `Future` and an associated `Promise`.

The `Promise` is not owned by any thread. It can be transferred between threads, and will
always guarantee a thread safe satisfaction or failure of the `Future`."
    (wrap-io
     (let mvar = (new-empty-mvar%))
     (let p = (Promise% mvar))
     (let f = (Future% mvar (make-weak-pointer p)))
     (Tuple f p)))

  (define default-check-timeout (Timeout 500))

  (inline)
  (declare await-future ((Threads :rt :t :m) (Exceptions :m)
                         => Future :a
                         &key (:wait-timeout TimeoutStrategy) (:check-timeout TimeoutStrategy)
                         -> :m :a))
  (define (await-future f &key (wait-timeout NoTimeout) (check-timeout default-check-timeout))
    "Await for `f` to be completed. Raises an exception if `f` has failed. Can specify a
timeout.

Does not clear `f`. Repeated awaits to `f` will return the same result. Raises an
exception if the promise associated with `f` has already been garbage collected.

Will periodically poll to see if the promise has been abandoned. Pass
`:check-timeout NoTimeout` to disable polling.

Concurrent:
  - If `f` is not completed, blocks until `f` is completed."
    (do
     (collected? <- (wrap-io (weak-pointer-collected? (f-prom% f))))
     (if collected?
         (raise AbandonedPromise)
         (match check-timeout
           ((NoTimeout)
            (raise-result-dynamic
             (read-mvar (f-mvar% f) :timeout wait-timeout)))
           ((Timeout wait-promise)
            (match wait-timeout
              ((NoTimeout)
               (rec % ()
                 (matchM (try-all (read-mvar (f-mvar% f) :timeout check-timeout))
                   ((Some res)
                    (lift-result-dynamic res))
                   ((None)
                    (%)))))
              ((Timeout wait-total)
               (rec % ((timeout-val (min wait-promise wait-total)))
                 (do
                  (let t = (Timeout timeout-val))
                  (do-matchM (try-all (read-mvar (f-mvar% f) :timeout t))
                    ((Some res)
                     (lift-result-dynamic res))
                    ((None)
                     ;; TODO: Use real time, don't assume wait-promise time
                     (let rem-time = (- timeout-val wait-promise))
                     (if (>= rem-time 0)
                         (% rem-time)
                         (raise (TimeoutException "Waiting for Future timed out"))))))))))))))

  (inline)
  (declare satisfy-future (Threads :rt :t :m => Promise :a * :a -> :m Boolean))
  (define (satisfy-future p val)
    "Satisfy the future corresponding to `p` with `val`.

Will not overwrite a previously completed future. Returns `True` if satisfies the future,
`False` if it was already completed."
    (try-put-mvar (p-mvar% p) (Ok val)))

  (inline)
  (declare fail-future ((Threads :rt :t :m) (Exception :e) => Promise :a * :e -> :m Boolean))
  (define (fail-future p exc)
    "Fail the future corresponding to `p` with `exc`.

Will not overwrite a previously completed future. Returns `True` if fails the future,
`False` if it was already completed."
    (try-put-mvar (p-mvar% p) (Err (to-dynamic exc))))

  (inline)
  (declare try-read-future ((Threads :rt :t :m) (Exceptions :m) => Future :a -> :m (Optional :a)))
  (define (try-read-future f)
    "Attempt to immediately read from `f`, returning `None` if it is empty. Raises an
exception if `f` has failed.

Raises an exception if the promise associated with `f` has already been garbage collected.

Concurrent:
  - Does not block."
    (do
     (collected? <- (wrap-io (weak-pointer-collected? (f-prom% f))))
     (if collected?
         (raise AbandonedPromise)
         (matchM (try-read-mvar (f-mvar% f))
           ((None)
            (pure None))
           ((Some res)
            (match res
              ((Err dyn-e)
               (raise-dynamic dyn-e))
              ((Ok a)
               (pure (Some a)))))))))
    
  (inline)
  (declare fork-future ((UnliftIo :r :i) (LiftTo :r :m) (Threads :rt :t :r) (Threads :rt :t :m)
                        => (Promise :a -> :r :b)
                        &key
                        (:unhandled UnhandledExceptionStrategy)
                        (:scope (ForkScope :t))
                        -> :m (Tuple (Future :a) :t)))
  (define (fork-future thunk &key (unhandled LogAndSwallow) (scope Structured))
    "Create a future-promise pair. Start a new thread with the `Promise`. Return the
`Future` and a handle to the running thread.

Other than receiving the promise as an argument, the spawned thread is independent of the
future. If the thread encounters an unhandled exception or otherwise finishes without
completing the promise, then the future will never be completed unless the spawned thread
transferred the promise to another thread before terminating.

If the thread raises an unhandled exception, the default behavior is to log it to
*ERROR-OUTPUT* and swallow it until/if the thread is joined. The default fork scope is
structured."
    (do
     ((Tuple f p) <- new-future)
     (t <- (fork-thread (thunk p) :unhandled unhandled :scope scope))
     (pure (Tuple f t))))
  )

(defmacro do-fork-future ((promise-sym) cl:&body forms)
  (cl:multiple-value-bind (unhandled scope body)
      (parse-fork-keywords% forms)
    `(fork-future
      (fn (,promise-sym)
        (do
         ,@body))
      :scope ,scope :unhandled ,unhandled)))
