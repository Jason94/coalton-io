(cl:in-package :cl-user)
(defpackage :io/utilities/bt-compat
  (:use
   #:coalton
   #:coalton-prelude
   )
  (:import-from #:coalton/exception #:LispError)
  (:local-nicknames
   (:pt #:org.shirakumo.precise-time)
   )
  (:export
   ;; Atomics
   #:AtomicInteger
   #:new-at
   #:cas!
   #:decf!
   #:incf!
   #:atomic-inc-old
   #:read

   ;; Locks
   #:Lock
   #:with-lock-held
   #:new-lk
   #:acquire
   #:acquire-no-wait
   #:release

   ;; Semaphores
   #:Semaphore
   #:new-sm
   #:signal
   #:await-sm

   ;; Condition Variables
   #:ConditionVariable
   #:new-cv
   #:await
   #:notify
   #:broadcast

   ;; Threads
   #:LispThread
   #:Thread
   #:spawn-lisp-thread
   #:spawn
   #:current-thread
   #:all-threads
   #:join-thread
   #:interrupt
   #:destroy
   #:alive?

   ;; System Time
   #:monotonic-ms
   ))
(in-package :io/utilities/bt-compat)

(cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

;;;; This code is derived from coalton-threads:
;;;; https://github.com/garlic0x1/coalton-threads/tree/master
;;;;
;;;; coalton-threads is licensed under the MIT license, and the original
;;;; upstream LICENSE.txt is reproduced in src/utilities/coalton-threads-LICENSE.txt

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                    Atomics                     ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (define-type-alias Word #+32-bit U32 #+64-bit U64
    "An integer that fits in a CPU word.")

  (repr :native bt2:atomic-integer)
  (define-type AtomicInteger
    "An unsigned machine word that allows atomic increment, decrement and swap.")

  (inline)
  (declare new-at (Word -> AtomicInteger))
  (define (new-at value)
    "Creates an `AtomicInteger' with initial value `value'."
    (lisp (-> AtomicInteger) (value)
      (bt2:make-atomic-integer :value value)))

  (inline)
  (declare cas! (AtomicInteger * Word * Word -> Boolean))
  (define (cas! atomic old new)
    "If the current value of `atomic' is equal to `old', replace it with `new'.
Returns True if the replacement was successful, otherwise False."
    (lisp (-> Boolean) (atomic old new)
      (bt2:atomic-integer-compare-and-swap atomic old new)))

  (inline)
  (declare decf! (AtomicInteger * Word -> Word))
  (define (decf! atomic delta)
    "Decrements the value of `atomic' by `delta'. Returns the new value."
    (lisp (-> Word) (atomic delta)
      (bt2:atomic-integer-decf atomic delta)))

  (inline)
  (declare incf! (AtomicInteger * Word -> Word))
  (define (incf! atomic delta)
    "Increments the value of `atomic' by `delta'. Returns the new value."
    (lisp (-> Word) (atomic delta)
      (bt2:atomic-integer-incf atomic delta)))

  (inline)
  (declare atomic-inc-old (AtomicInteger * Word -> Word))
  (define (atomic-inc-old atm n)
    "Atomically increment `atm` by `n`. Returns the old value."
    (lisp (-> Word) (atm n)
      #+sbcl
      (sb-ext:atomic-incf
          (bt2::atomic-integer-cell atm)
          n)
      #+ccl
      (cl:let ((new-value
                 (ccl::atomic-incf-decf
                  (cl:svref (bt2::atomic-integer-cell atm) 0)
                  1)))
        (cl:ldb (cl:byte #+32-bit 32
                         #+64-bit 64
                         0)
                (cl:- new-value n)))
      #-(or sbcl ccl)
      (cl:error "Only supported by SBCL and CCL.")))

  (inline)
  (declare read (AtomicInteger -> Word))
  (define (read atomic)
    "Returns the current value of `atomic'."
    (lisp (-> Word) (atomic)
      (bt2:atomic-integer-value atomic)))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                     Locks                      ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (repr :native bt2:lock)
  (define-type Lock
    "Wrapper for a native non-recursive lock.")

  (inline)
  (declare new-lk (Void -> Lock))
  (define (new-lk)
    "Creates a non-recursive lock."
    (lisp (-> Lock) ()
      (bt2:make-lock)))

  (inline)
  (declare acquire (Lock -> Boolean))
  (define (acquire lock)
    "Acquire `lock' for the calling thread."
    (lisp (-> Boolean) (lock)
      (bt2:acquire-lock lock)))

  (inline)
  (declare acquire-no-wait (Lock -> Boolean))
  (define (acquire-no-wait lock)
    "Acquire `lock' for the calling thread.
Returns Boolean immediately, True if `lock' was acquired, False otherwise."
    (lisp (-> Boolean) (lock)
      (bt2:acquire-lock lock :wait nil)))

  (inline)
  (declare release (Lock -> (Result LispError Lock)))
  (define (release lock)
    "Release `lock'. It is an error to call this unless
the lock has previously been acquired (and not released) by the same
thread. If other threads are waiting for the lock, the
`acquire-lock' call in one of them will now be able to continue.

Returns the lock."
    (lisp (-> Result LispError Lock) (lock)
      (cl:handler-case (Ok (bt2:release-lock lock))
        (cl:error (c) (Err c)))))

  (inline)
  (declare with-lock-held (Lock * (Void -> :a) -> :a))
  (define (with-lock-held lock thunk)
    (acquire lock)
    (let ((result (thunk)))
      (let _ = (release lock))
      result)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                   Semaphore                    ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (repr :native bt2:semaphore)
  (define-type Semaphore
    "Wrapper for a native semaphore.")

  (inline)
  (declare new-sm (Void -> Semaphore))
  (define (new-sm)
    "Creates a semaphore with initial count 0."
    (lisp (-> Semaphore) ()
      (bt2:make-semaphore)))

  (inline)
  (declare signal (Semaphore * UFix -> Unit))
  (define (signal sem count)
    "Increment `sem' by `count'.
If there are threads awaiting this semaphore, then `count' of them are woken up."
    (lisp (-> Unit) (sem count)
      (bt2:signal-semaphore sem :count count)
      Unit))

  (inline)
  (declare await-sm (Semaphore &key (:timeout (Optional F32)) -> Boolean))
  (define (await-sm sem &key (timeout None))
    "Decrement the count of `sem' by 1 if the count is larger than zero.
If the count is zero, blocks until `sem' can be decremented."
      (match timeout
        ((Some timeout)
         (lisp (-> Boolean) (sem timeout)
           (bt2:wait-on-semaphore sem :timeout timeout)))
        ((None)
         (lisp (-> Boolean) (sem)
           (bt2:wait-on-semaphore sem))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;              Condition Variables               ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (repr :native bt2:condition-variable)
  (define-type ConditionVariable
    "Wrapper for a native condition variable.")

  (inline)
  (declare new-cv (Void -> ConditionVariable))
  (define (new-cv)
    "Creates a condition variable."
    (lisp (-> ConditionVariable) ()
      (bt2:make-condition-variable)))

  (inline)
  (declare await (ConditionVariable * Lock -> Unit))
  (define (await cv lock)
    "Atomically release `lock' and enqueue the calling thread waiting for `cv'.
The thread will resume when another thread has notified it using `notify-cv';
it may also resume if interrupted by some external event or in other
implementation-dependent circumstances: the caller must always test on waking
that there is threading to be done, instead of assuming that it can go ahead."
    (lisp (-> Unit) (cv lock)
      (bt2:condition-wait cv lock)
      Unit))

  (inline)
  (declare notify (ConditionVariable -> Unit))
  (define (notify cv)
    "Notify one of the threads waiting for `cv'."
    (lisp (-> Unit) (cv)
      (bt2:condition-notify cv)
      Unit))

  (inline)
  (declare broadcast (ConditionVariable -> Unit))
  (define (broadcast cv)
    "Notify all of the threads waiting for `cv'."
    (lisp (-> Unit) (cv)
      (bt2:condition-broadcast cv)
      Unit)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                    Threads                     ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(coalton-toplevel
  (repr :native bt2:thread)
  (define-type (Thread :a)
    "A thread that can be joined to yield the result of the thunk used to create it.")

  (repr :native bt2:thread)
  (define-type LispThread
    "A plain lisp thread.")

  (define-instance (Eq LispThread)
    (inline)
    (define (== a b)
      (lisp (-> Boolean) (a b) (to-boolean (cl:eq a b)))))

  (define-instance (Eq (Thread :a))
    (inline)
    (define (== a b)
      (lisp (-> Boolean) (a b) (to-boolean (cl:eq a b)))))

  (define-instance (Into (Thread :a) LispThread)
    (inline)
    (define (into thread)
      (lisp (-> LispThread) (thread)
        thread)))

  (inline)
  (declare spawn-lisp-thread ((Void -> :a) -> LispThread))
  (define (spawn-lisp-thread thunk)
    "Creates and returns a thread, which will call the function
`thunk' with no arguments: when `thunk' returns, the thread terminates."
    (lisp (-> LispThread) (thunk)
      (bt2:make-thread
       (cl:lambda () (call-coalton-function thunk)))))

  (inline)
  (declare spawn ((Void -> :a) -> Thread :a))
  (define (spawn thunk)
    "Creates and returns a thread, which will call the function
`thunk' with no arguments: when `thunk' returns, the thread terminates."
    (lisp (-> Thread :a) (thunk)
      (bt2:make-thread
       (cl:lambda () (call-coalton-function thunk)))))

  (inline)
  (declare current-thread (Void -> LispThread))
  (define (current-thread)
    "Returns the thread object representing the calling thread."
    (lisp (-> LispThread) ()
      (bt2:current-thread)))

  (inline)
  (declare all-threads (Void -> (List LispThread)))
  (define (all-threads)
    "Returns a fresh list of all running threads."
    (lisp (-> List LispThread) ()
      (bt2:all-threads)))

  (inline)
  (declare join-thread (Thread :a -> (Result LispError :a)))
  (define (join-thread thread)
    "Wait until `thread' terminates, or if it has already terminated, return immediately."
    (lisp (-> Result LispError :a) (thread)
      (cl:handler-case (Ok (bt2:join-thread thread))
        (cl:error (c) (Err c)))))

  (declare interrupt ((Into :a LispThread) => :a * (Void -> Unit) -> (Result LispError :a)))
  (define (interrupt thread thunk)
    "Interrupt thread and call `thunk' within its dynamic context,
then continue with the interrupted path of execution."
    (lisp (-> Result LispError :a) (thread thunk)
      (cl:handler-case
          (Ok (bt2:interrupt-thread
               thread
               (cl:lambda () (call-coalton-function thunk))))
        (cl:error (c) (Err c)))))

  (inline)
  (declare destroy ((Into :a LispThread) => :a -> (Result LispError :a)))
  (define (destroy thread)
    "Terminates the thread `thread'."
    (lisp (-> Result LispError :a) (thread)
      (cl:handler-case (Ok (bt2:destroy-thread thread))
        (cl:error (c) (Err c)))))

  (inline)
  (declare alive? ((Into :a LispThread) => :a -> Boolean))
  (define (alive? thread)
    "Returns True if `thread' has not finished or `destroy' has not been called on it."
    (lisp (-> Boolean) (thread)
      (bt2:thread-alive-p thread)))

  (inline)
  (declare monotonic-ms (Void -> F64))
  (define (monotonic-ms)
    (lisp (-> F64) ()
      (cl:* 1000 (pt:get-monotonic-time/double)))))
