(cl:in-package :cl-user)
(defpackage :io/io-impl/io-runtime/runtime
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/monad/classes
   #:coalton-library/types
   #:io/utils
   #:io/threads-exceptions
   #:io/classes/monad-io
   #:io/classes/exceptions
   #:io/classes/thread
   #:io/classes/runtime-utils
   )
  (:local-nicknames
   (:bt #:io/utilities/bt-compat)
   (:opt #:coalton-library/optional)
   (:c #:coalton-library/cell)
   (:b #:coalton-library/bits)
   (:v #:coalton-library/vector)
   (:bt2 #:bordeaux-threads-2)
   )
  (:export
   ;; Library Public
   #:IoThread

   ;; Library Private

   ;; -- Mask & Stop bitflags --
   #:atomic-fetch-or
   #:matches-flag
   #:CLEAN
   #:PENDING-KILL
   #:has-pending-kill?
   #:atomic-remove-pending-kill
   #:masked-count
   #:masked-once?
   #:unmasked?
   #:atomically-unmask!
   
   #:*masking-enabled*
   #:current-thread!%
   #:is-thread?%
   #:construct-toplevel-current-thread
   #:sleep!%
   #:fork!%
   #:join!%
   #:stop!%
   #:mask!%
   #:unmask!%

   #:mask-current-thread!%
   #:unmask-finally!%
   #:unmask-finally%
   #:unmask-current-thread-finally!%
   #:unmask-current-thread-finally%
   #:unmask-current-thread!%
   #:stop-and-join-children!%
   #:*current-thread*
   #:*global-thread*

   #:park-current-thread-if!%
   #:park-current-thread-if-masked!%
   #:unpark-thread!%
   #:unpark-thread-masked!%

   #:write-line-sync%
   #:is-masked?%

   #:ThreadResult
   #:ThreadComplete
   #:ThreadStoppedEarly
   #:ThreadExcepted
   ))
(in-package :io/io-impl/io-runtime/runtime)

(cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 1)))

(named-readtables:in-readtable coalton:coalton)

;;; This package provides all of the "runtime" features for the canonical Threads
;;; implementation. For example, killing threads, masking, etc.
;;;
;;; If you wanted to build your own effect type that used a fundamentally different
;;; concurrency model, such as green threads on top of an m:n scheduler, you wouldn't
;;; ues any of this, and you'd provide your own implementation of the Threads interface.

(coalton-toplevel

  (define write-term-lock% (bt:new-lk))

  (define (write-line-sync% msg)
    (let thread-name =
      (lisp (-> String) ()
        (bt2:thread-name (bt2:current-thread))))
    (bt:acquire write-term-lock%)
    (trace (build-str (force-string msg) " <" thread-name ">"))
    (let _ = (bt:release write-term-lock%))
    (values))

  (declare atomic-fetch-or (bt:AtomicInteger * Word -> Word))
  (define (atomic-fetch-or at-int mask)
    (let old = (bt:read at-int))
    (let new = (b:or old mask))
    (if (bt:cas! at-int old new)
        new
        (atomic-fetch-or at-int mask)))

  (inline)
  (declare matches-flag (Word * Word -> Boolean))
  (define (matches-flag a b)
    "Check if A and B share any 1 bits."
    (lisp (-> Boolean) (a b)
      (cl:logtest a b)))

  ;;;
  ;;; Basic Thread Type
  ;;;

  (derive Eq)
  (repr :enum)
  (define-type ThreadStatus
    ThreadRunning
    ThreadStopping
    ThreadStopped)

  (define-type (ThreadResult :a)
    (ThreadComplete :a)
    ThreadStoppedEarly
    (ThreadExcepted Dynamic))

  ;; Flags - Not a traditional bit flag. First bit stores a pending kill. To support
  ;; nested masks, the remaining bits (as an integer) are the number of applied masks.
  ;; As such, masking/unmasking *once* is equivalent to +/- 2, and checking if we're
  ;; masked is shifting right 1 and checking if zero.
  ;; Clean        - 0           - 0000 0000
  ;; Pending Kill - (shift 0 1) - 0000 0001
  ;;
  ;; Parking Mechanism - IoThread uses a generational scheme to park/unpark. When a
  ;; function wants to park an IoThread, it calls (park-current-thread-if! WITH-GEN THREAD)
  ;; This:
  ;; - Increments the generation of the thread
  ;; - Calls WITH-GEN with the new generation. WITH-GEN is responsible for saving the
  ;;   generation so that it can be used to later unpark the thread.
  ;;   internal CV is notified).
  ;;
  ;; To unpark a thread, the waking thread must call (unpark-thread! RT GEN THREAD).
  ;; If the generation used to park == the generation used to signal, then the thread
  ;; will unpark.
  ;;
  ;; The purpose of the parking mechanism is to support waiting on multiple conditions.
  ;; If a thread wants to wait on conditions A, B, and C, and it is woken by the process
  ;; concerning condition A, then it would need to unsubscribe from conditions B & C.
  ;; Sometimes unsubscribing can be less efficient than letting the B & C processes
  ;; hold on to a stale reference to the thread in a waiting queue, and then fail to
  ;; unpark the thread when the B & C processes signal their waiting queue. Failure to
  ;; accomodate this scenario can lead to a situation where the thread parks, subscribed
  ;; to conditions D & E, but then process B or C erroneously unparks the thread that
  ;; is expecting to be unparked by only D or E.
  ;;
  ;; The generation mechanism supports this use-case, because in this scenario, processes
  ;; A, B, and C will be sent the same generation to unparked the thread. When the thread
  ;; is unparked by process A, any further parks will increment the generation of the thread.
  ;; Therefore, if B or C attempt to unpark the thread after A unparks the thread, then
  ;; the unpark will fail because the thread will either: (1) be on the same generation,
  ;; but not parked; or (2) have re-parked since being unparked, but ignores the unpark
  ;; signal from B or C because they signal with a stale generation.
  (define-struct IoThread
    (handle     (c:Cell (Optional bt:LispThread)))
    ;; Masking/Unmasking
    (flags      bt:AtomicInteger)
    (stop-lk    bt:Lock)
    ;; Parking/Unparking
    (generation (c:Cell Generation))
    (fired-gen  bt:AtomicInteger)
    (park-lock  bt:Lock)
    (park-cv    bt:ConditionVariable)
    ;; Structured Concurrency
    ;; NOTE: status is protected by the child-lk, and can only be touched with that
    ;; lock held.
    (status     (c:Cell ThreadStatus))
    (child-lk   bt:Lock)
    (children   (c:Cell (List IoThread)))
    ))

(coalton-toplevel

  (define-instance (Eq IoThread)
    (define (== a b)
      (and (unsafe-pointer-eq? (.handle a) (.handle b))
           (unsafe-pointer-eq? (c:read (.handle a)) (c:read (.handle b))))))

  (declare CLEAN Word)
  (define CLEAN 0)

  (inline)
  (declare new-io-thread (Void -> IoThread))
  (define (new-io-thread)
    (IoThread
     (c:new None)
     (bt:new-at CLEAN)
     (bt:new-lk)
     (c:new (Generation 0))
     (bt:new-at 0)
     (bt:new-lk)
     (bt:new-cv)
     (c:new ThreadRunning)
     (bt:new-lk)
     (c:new Nil)
     ))

  (declare PENDING-KILL Word)
  (define PENDING-KILL (b:shift 0 1))

  (inline)
  (declare has-pending-kill? (Word -> Boolean))
  (define (has-pending-kill? word)
    (matches-flag word PENDING-KILL))

  (inline)
  (declare atomic-remove-pending-kill (bt:AtomicInteger -> Word))
  (define (atomic-remove-pending-kill at-int)
    "Atomically remove the pending kill bit. Return the old bitmask."
    (let old = (bt:read at-int))
    (let new = (b:shift 1 (b:shift -1 old)))
    (if (bt:cas! at-int old new)
        old
        (atomic-remove-pending-kill at-int)))

  (inline)
  (declare atomic-set-pending-kill (bt:AtomicInteger -> Word))
  (define (atomic-set-pending-kill at-int)
    "Atomically set the pending kill bit. Return the new bitmask."
    (atomic-fetch-or at-int PENDING-KILL))

  (inline)
  (declare masked-count (Word -> Word))
  (define (masked-count word)
    (lisp (-> Word) (word)
      (cl:ash word -1)))

  (inline)
  (declare masked-once? (Word -> Boolean))
  (define (masked-once? word)
    "Check that WORD is masked only once."
    (== 1 (masked-count word)))

  (inline)
  (declare unmasked? (Word -> Boolean))
  (define (unmasked? word)
    (zero? (masked-count word)))
  
  (inline)
  (declare atomically-unmask! (bt:AtomicInteger -> Word))
  (define (atomically-unmask! flags)
    "Atomically unmask `flags` once. Returns the new flags."
    (bt:decf! flags 2))

  (declare construct-toplevel-current-thread (Void -> IoThread))
  (define (construct-toplevel-current-thread)
    (IoThread
     (c:new (Some (bt:current-thread)))
     (bt:new-at CLEAN)
     (bt:new-lk)
     (c:new (Generation 0))
     (bt:new-at 0)
     (bt:new-lk)
     (bt:new-cv)
     (c:new ThreadRunning)
     (bt:new-lk)
     (c:new Nil)
     ))
  )

;; To make sure that child threads have access to their current thread, store it
;; in a dynamic variable. Here be dragons. Tread carefully, you have been warned.
;; (The alternative is doing something even worse, like passing it around in the
;; IO monad.)

(cl:defvar *global-thread*
  cl:nil
  "Hold a reference to the global thread. Used for Detached fork scope.")
(cl:defvar *current-thread*
  cl:nil)

(coalton-toplevel

  (declare interrupt-iothread% (IoThread -> Void))
  (define (interrupt-iothread% thd)
    "Stop an IoThread. Does not check masked state, etc. Does check if the target
thread is alive before interrupting.

Concurrent:
  - Masks the thread before throwing the exception. Prevents another thread stopping again
    before the thread completes cleanup.
  - Locks both child-lk (to protect status) and stop-lk (to protect stop race conditions)
  - Masks around the critical region"
    ;; TODO: It might be possible to only use the child lock here, but I'd be nervous about
    ;; leaning on that for too much
    (mask-current-thread!%)
    (bt:acquire (.stop-lk thd))
    (bt:acquire (.child-lk thd))
    (let should-interrupt = (== ThreadRunning (c:read (.status thd))))
    (when should-interrupt
      (c:write! (.status thd) ThreadStopping))
    (atomic-remove-pending-kill (.flags thd))
    (let _ = (bt:release (.child-lk thd)))
    (let _ = (bt:release (.stop-lk thd)))
    (unmask-current-thread!%)
    (when should-interrupt
      (let native-thread? = (c:read (.handle thd)))
      (match native-thread?
        ((None)
         (error "Tried to kill misconstructed thread.")
         (values))
        ((Some native-thread)
         (mask!% thd)
         (lisp (-> :a) (native-thread)
           (cl:when (bt2:thread-alive-p native-thread)
             (bt2:error-in-thread native-thread (InterruptCurrentThread ""))))
         (values)))))

  ;;;
  ;;; Basic Thread Operations
  ;;;

  (inline)
  (declare current-thread!% (Void -> IoThread))
  (define (current-thread!%)
    (lisp (-> IoThread) ()
      *current-thread*))

  (inline)
  (declare is-thread?% (Anything -> Boolean))
  (define (is-thread?% obj)
    (lisp (-> Boolean) (obj)
      (cl:typep obj 'IoThread/IoThread)))

  (inline)
  (declare is-masked?% (IoThread -> Boolean))
  (define (is-masked?% thread)
    "Check if `thread` is masked. Not suitable for general usage! Provided for internal
testing purposes only."
    (let bits = (bt:read (.flags thread)))
    (not (unmasked? bits)))

  (inline)
  (declare global-thread!% (Void -> IoThread))
  (define (global-thread!%)
    (lisp (-> IoThread) ()
      *global-thread*))

  (inline)
  (declare subscribe-child!% (IoThread * IoThread -> Boolean))
  (define (subscribe-child!% child parent)
    "Subscribe child to parent if the parent has Running status. Returns TRUE
if the parent was running and the child should continue, FALSE if the parent
was stopping/stopped and the child should not start."
    ;; CONCURRENT:
    ;; - Masks around entire critical region
    ;; - Don't need to mask parent thread beacuse holding the child lock prevents race
    ;;   condition in case where parent tries to stop before child gets subscribed
    (mask-current-thread!%)
    (bt:acquire (.child-lk parent))
    (let should-run? = (== (c:read (.status parent)) ThreadRunning))
    (when should-run?
      (c:push! (.children parent) child))
    (let _ = (bt:release (.child-lk parent)))
    (unmask-current-thread!%)
    should-run?)

  (inline)
  (declare join!% (IoThread -> Result Dynamic Unit))
  (define (join!% thread)
    (let native-thread = (opt:from-some "Error: IoThread leaked without setting native thread handle"
                                        (c:read (.handle thread))))
    (let join-result =
      (lisp (-> ThreadResult Unit) (native-thread)
        (bt2:join-thread native-thread)))
    (match join-result
      ((ThreadComplete _)
       (Ok Unit))
      ((ThreadStoppedEarly)
       (Ok Unit))
      ((ThreadExcepted dyn)
       (Err dyn))))

  (inline)
  (declare stop-and-join-children!% (IoThread -> Void))
  (define (stop-and-join-children!% thread)
    "Concurrent: WARNING, does not mask! This MUST be run inside a masked region."
    (bt:acquire (.child-lk thread))
    (foreach (child (c:read (.children thread)))
      (stop!% child))
    (foreach (child (c:read (.children thread)))
      (let _ = (join!% child)))
    (c:write! (.status thread) ThreadStopped)
    (let _ = (bt:release (.child-lk thread)))
    (values))

  (inline)
  (declare handle-running-thread-result!% (ForkStrategy IoThread * ThreadResult :a -> ThreadResult :a))
  (define (handle-running-thread-result!% strategy res)
    (match res
      ((ThreadComplete _)
       res)
      ((ThreadStoppedEarly)
       res)
      ((ThreadExcepted dyn)
       (match (.unhandled strategy)
         ((ThrowException)
          (throw-dynamic dyn))
         ((LogAndSwallow)
          (lisp (-> :a) (dyn)
            (cl:format cl:*error-output*
                       "~%Unhandled exception occurred: ~a~%"
                       dyn))
          res)
         ((Swallow)
          res)))))

  (declare thread-runner!% (ForkStrategy IoThread * IoThread * (Void -> :a) -> ThreadResult :a))
  (define (thread-runner!% strategy thread-container thunk)
    ;; CONCURRENT:
    ;; - Once the catch machinery is set up, unmask from the initial mask. Prevents
    ;;   race conditions on stopping in an unsafe region.
    ;; - Don't need to mask here because the invariant is guaranteeing that
    ;;   children get stopped before this thread completes. If the IO returns
    ;;   with an async stop exception or this function catches one, then it will
    ;;   be masked automatically by the stop function.
    ;; - Never need to unmask from a potential stop because the thread will end
    ;;   itself anyway.
    ;; - Blocks while masked while waiting for children to stop. This is part of
    ;;   the structured concurrency contract.
    ;; - Thread starts with one mask level, and unmasks itself once it enters the
    ;;   catch block.
    ;; NOTE: The current thread is the forked thread (thread-container) thread at this point
    (c:write! (.handle thread-container)
              (Some (bt:current-thread)))
    (let res = (c:new None))
    (catch
        ;; TODO: Just catch here, don't use catch-thunk.
        ;; See https://github.com/Jason94/coalton-io/issues/82
        (progn
          (unmask!% thread-container)
          (c:write!
           res
           (Some
            (match (catch-thunk thunk)
              ((Ok val)
               (ThreadComplete val))
              ((Err e)
               (if (is-threading-exception e)
                   ThreadStoppedEarly
                   (ThreadExcepted (to-dynamic e)))))))
          (mask-current-thread!%)
          (stop-and-join-children!% thread-container)
          (unmask-current-thread!%))
      ((= e _)
       (stop-and-join-children!% thread-container)
       (c:write! res (Some ThreadStoppedEarly))
       (values)))
    (handle-running-thread-result!% strategy (opt:from-some "Unreachable error: thread-runner!%"
                                                            (c:read res))))

  (declare fork-inner!% (ForkStrategy IoThread * (Void -> :a) -> IoThread))
  (define (fork-inner!% strategy thunk)
    ;; Both the returning thread handle and the one made available to the child
    ;; thread have to have the IoThread packaged together before they do anything
    ;; meaningful. As such, we'll construct it and then each thread will set
    ;; native thread reference separately before they do any work. This guarantees
    ;; it will be available in either thread before subsequent code could reference it,
    ;; regardless of race conditions.
    (let thread-container = (new-io-thread))
    ;; TODO: Remove wrapping when this issue is fixed:
    ;; https://github.com/coalton-lang/coalton/issues/2037
    (let masking-enabled = (lisp (-> :a) ()
                             (coalton *masking-enabled*)))
    ;; CONCURRENT:
    ;; Start the thread masked. The thread runner will unmask itself before starting the
    ;; IO thunk, but after it sets up the async catch machinery to guarantee structured
    ;; cleanup.
    (when masking-enabled
      (mask!% thread-container))
    (let parent =
      (match (.scope strategy)
        ((Structured)
         (current-thread!%))
        ((Detached)
         (global-thread!%))
        ((StructuredIn t)
         t)))
    (let child-should-run? = (subscribe-child!% thread-container parent))
    ;; Dynamic variables don't cross the thread boundary, so we need to capture *global-thread*
    ;; so it can be re-propogated.
    (let global-thread = (global-thread!%))
    (let native-thread =
      ;; TODO: Could we use bt:make-threads's initial-bindings param to replace this
      ;; dynamic binding nonsense?? That would involve wrapping bt directly but honestly
      ;; we're basically there.
      ;; See https://sionescu.github.io/bordeaux-threads/threads/make-thread/
      (bt:spawn-lisp-thread
       (fn ()
         (if child-should-run?
             (dynamic-bind ((*masking-enabled* masking-enabled))
               (lisp (-> ThreadResult :a) (strategy thunk thread-container global-thread)
                 (cl:let ((*current-thread* thread-container)
                          (*global-thread* global-thread))
                   (call-coalton-function thread-runner!% strategy thread-container thunk))))
             ThreadStoppedEarly))))
    (c:write! (.handle thread-container) (Some native-thread))
    (when (not child-should-run?)
      (c:write! (.status thread-container) ThreadStopped))
    thread-container)

  (inline)
  (declare fork!% (ForkStrategy IoThread * (Void -> :a) -> IoThread))
  (define (fork!% strategy thunk)
    "NOTE: Thread will retain whatever :a value `thunk` returns."
    (fork-inner!% strategy thunk))

  (inline)
  (declare sleep!% (UFix -> Void))
  (define (sleep!% msecs)
    (lisp (-> :a) (msecs)
      (cl:sleep (cl:/ msecs 1000)))
    (values))

  ;;;
  ;;; Stopping & Masking Threads
  ;;;

  (define *masking-enabled* False)

  (inline)
  (declare mask-inner!% (IoThread -> Void))
  (define (mask-inner!% thread)
    ;; CONCURRENT:
    ;;   - Stops thread if it was previously unmasked AND the pending stop was
    ;;     previously set. Prevents a race condition where a stopped thread is
    ;;     masked between checking for unmasked and throwing the exception.
    (let old = (bt:atomic-inc-old (.flags thread) 2))
    (when  (== old PENDING-KILL)
      (interrupt-iothread% thread)))

  (inline)
  (declare mask!% (IoThread -> Void))
  (define (mask!% thread)
    (when *masking-enabled*
      (mask-inner!% thread)))

  (inline)
  (declare mask-current-thread-inner!% (Void -> Void))
  (define (mask-current-thread-inner!%)
    (mask-inner!%
     (lisp (-> IoThread) ()
       *current-thread*)))

  (inline)
  (declare mask-current-thread!% (Void -> Void))
  (define (mask-current-thread!%)
    (when *masking-enabled*
      (mask-current-thread-inner!%)))

  ;; TODO: Merge this with unmask-current-thread-finally!% when Threads
  ;; loses the unmask other thread functions
  (declare unmask-finally-inner!% (IoThread * (UnmaskFinallyMode -> :a) -> Void))
  (define (unmask-finally-inner!% thread finally-thunk)
    "Unmask the thread. Guarantees that `finally-thunk` will be run, regardless of pending
stop, with either the RUNNING or STOPPED mode. Finally, checks if there is a pending
stop and interrupts the thread if it finds one.

If `finally-thunk` throws, that exception is swallowed and the thread is still stopped.
---
This function does NOT guarantee that `finally-thunk` will be called with STOPPED in all cases
in which this function ultimately interrupts the current thread before exiting.
However, even if the runtime used locks for masking threads, that is unavoidable.

The fundamental problem is that it will always be possible for another thread to try
to stop you while you're executing `(finally-thunk running)`. You can do one of three things in
that instance:

1. Wrap `(finally-thunk running)` in a try/catch on this thread. Have the stopping thread signal us,
interrupting `(finally-thunk running)`. On this thread, in the catch, detect that `(finally-thunk running)`
was stopped and re-call with `(finally-thunk stopped)`.

This sounds good. But the problem is that `(finally-thunk running)` is supposed to be guaranteed
to execute. It could leave a resource in an un-recoverably inconsistent state.
It would also require every call to this function or any of the user-facing bracket
machinery to constantly hedge their cleanup functions against checking if it already
partially or completely ran. The second problem is a deal breaker. The first is fatal.

2. Ignore any stops that occur between checking the flag state, running the thunk, and
finally unmasking the thread. This would be possibly workable, but it would require
returning to stopping threads whether or not the stop succeeded. Then they could decide
what to do with that. The stopping thread would be responsible for re-stopping.

Again, this sounds good, but in practice it has serious problems. First, we don't
currently expose a way to check if a thread is masked to users. We probably shouldn't
because that's just too much surface area for race conditions that the runtime and
concurrency primitives are supposed to manage themselves. Second, the stopping thread
has no way of knowing how long it will take for this thread to finish its masked work.
In theory this thread could run masked indefinitely, which would effectively either block
the stopping thread or force it to give up on stopping this one.

3. The solution implemented here, where the mode that finally-thunk sees and what this function
ultimately decides to do can be inconsistent. This doesn't create any problems for the
stopping therad, and the only onus it puts on this thread is to guarantee that both
paths in finally-thunk cleanup whatever resource in a reasonable way. Ultimately that's something
they should be doing anyway. Suppose a function calling this (or higher level bracket-io
machinery, which will inherent this function's semantics) did something like this:

(bracket-lifecycle-masked-case
  (open-my-file)
  (fn (file exit-case)
    (if (== Errored exit-case)
        (cleanup-my-file file)
        (write-line \"Actually Im good. Ill leave the file open, thank you.\")))
  (fn (file)
    (do-something-expensive-with-the-file file)))

That function could get immediately killed as soon as that bracket operation finished, at which
point the file would remain open and whatever subsequent code that was planning on using
the file would not be run. A proper use of the Stopped/Running distinction is from
the MVar implementation:

    (unmask-current-thread-finally!%
     (fn (mode)
       (if (== Running mode)
           (bt:await cv lock)
           (progn
             (bt:release lock)
             Unit)))))

Where both codepaths release the lock, but in a slightly different way. And notice that our
choice to implement solution #3 doesn't have any negative impact, because even if the Running
path did run, the thread could still be stopped right after it started awaiting the CV,
which would have the same effect anyway.

---
Again, this is a fundamental problem with concurrency. Using locks instead of pure
atomics to implement masking would not help. Forgoing asynchronous exceptions and switching
to a purely cooperative model also wouldn't help. You'd have the same problem, but you'd
just be limited to implementing only solutions #2 or #3.
"
    (let flags = (.flags thread))
    ;; Wait to unmask until *after* we guarantee finally-thunk has been run.
    (let flag-state = (bt:read flags))
    ;; Only stop if there are no other masks applied besides the one
    ;; we're undoing now.
    (catch
        (progn
          (if (and (has-pending-kill? flag-state)
                   (masked-once? flag-state))
              (finally-thunk Stopped)
              (finally-thunk Running))
          (values))
      (_
       (values)))
    (let new-flag-state = (atomically-unmask! flags))
    (when (and (masked-once? flag-state)
               (has-pending-kill? new-flag-state))
      (interrupt-iothread% thread))
    (values))

  (inline)
  (declare unmask-finally!% (IoThread * (UnmaskFinallyMode -> :a) -> Void))
  (define (unmask-finally!% thread finally-thunk)
    (when *masking-enabled*
      (unmask-finally-inner!% thread finally-thunk)))

  (inline)
  (declare unmask-inner!% (IoThread -> Void))
  (define (unmask-inner!% thread)
    (let new-flag-state = (bt:decf! (.flags thread) 2))
    (when (== new-flag-state PENDING-KILL)
      (interrupt-iothread% thread))
    (values))

  (inline)
  (declare unmask!% (IoThread -> Void))
  (define (unmask!% thread)
    (when *masking-enabled*
      (unmask-inner!% thread)))

  (inline)
  (declare unmask-current-thread-finally-inner!% ((UnmaskFinallyMode -> Void) -> Void))
  (define (unmask-current-thread-finally-inner!% finally-thunk)
    (unmask-finally!% (current-thread!%) (fn (mode) (finally-thunk mode) Unit)))

  (inline)
  (declare unmask-current-thread-finally!% ((UnmaskFinallyMode -> Void) -> Void))
  (define (unmask-current-thread-finally!% finally-thunk)
    (when *masking-enabled*
      (unmask-current-thread-finally-inner!% finally-thunk)))

  (inline)
  (declare unmask-current-thread-inner!% (Void -> Void))
  (define (unmask-current-thread-inner!%)
    (unmask-inner!% (current-thread!%)))

  (inline)
  (declare unmask-current-thread!% (Void -> Void))
  (define (unmask-current-thread!%)
    (when *masking-enabled*
      (unmask-current-thread-inner!%)))

  (inline)
  (declare unmask-finally% ((UnliftIo :r :io) (LiftTo :r :m)
                            => IoThread * (UnmaskFinallyMode -> :r Unit) -> :m Unit))
  (define (unmask-finally% thread finally-op)
    (lift-to
     (with-run-in-io
         (fn (run)
           (wrap-io
            (unmask-finally!% thread (fn (m) (run! (run (finally-op m)))))
            Unit)))))

  (inline)
  (declare unmask-current-thread-finally% ((UnliftIo :r :io) (LiftTo :r :m)
                                           => (UnmaskFinallyMode -> :r Unit) -> :m Unit))
  (define (unmask-current-thread-finally% finally-op)
    (lift-to
     (with-run-in-io
         (fn (run)
           (wrap-io
            (unmask-current-thread-finally!% (fn (m)
                                               (run! (run (finally-op m)))
                                               (values)))
            Unit)))))

  (inline)
  (declare stop!% (IoThread -> Void))
  (define (stop!% thread)
    (let flag-state = (atomic-set-pending-kill (.flags thread)))
    (when (unmasked? flag-state)
      (interrupt-iothread% thread)))

  ;;;
  ;;; Parking & Unparking Threads
  ;;;

  (inline)
  (declare increment-gen (Generation -> Generation))
  (define (increment-gen (Generation g))
    (Generation (1+ g)))

  (declare atomic-set-generation%! (Generation * bt:AtomicInteger -> Void))
  (define (atomic-set-generation%! (Generation gen) atm)
    "Set the value of ATM to GEN."
    (rec % ()
      (if (bt:cas! atm (bt:read atm) gen)
          (values)
          (%))))

  ;; For full discussion of the park algorithm, see top of the file and docs/runtime.md
  (declare park-current-thread-if-masked!% (Runtime :rt IoThread
                                            => Proxy :rt
                                            * (Generation -> Void)
                                            * (Void -> Boolean)
                                            &key (:timeout TimeoutStrategy)
                                            -> Void))
  (define (park-current-thread-if-masked!% rt-prx with-gen should-park? &key (timeout NoTimeout))
    ;; CONCURRENT:
    ;; - WARNING: Must mask before calling and unmask after returning!
    ;; - Assumes mask was acquired before acquiring the lock and unmask after releasing the lock,
    ;;   so the thread can't be stopped while the lock is held
    ;; - But does pop one mask layer (A) so will be properly stoppable during block
    ;; - Acquires park-lock before running with-gen so there's no race condition window
    ;;   where the thread has been subscribed, but isn't waiting on the CV yet.
    ;; - (A) unmask-and-await-safely% guarantees that the thread can't be stopped while
    ;;   the lock and CV operations are performed such that the lock is held and the
    ;;   thread stopped
    ;; - (A) unmask-and-await-safely% returns with the popped mask-layer restored
    (let thread = (current-thread!%))
    (bt:acquire (.park-lock thread))
    ;; Checkout a new generation for the thread
    (let (Generation new-gen) = (c:update! increment-gen (.generation thread)))
    ;; Run any subscriptions with the new generation
    (with-gen (Generation new-gen))
    ;; (Re)check the "should I park?" pred now that the subscriptions have processed
    (let fired-gen = (bt:read (.fired-gen thread)))
    (if (should-park?)
        (progn
          ;; If another thread beat us to parking, re-attempt if SHOULD-PARK?
          (if (>= fired-gen new-gen)
              (progn
                (let _ = (bt:release (.park-lock thread)))
                (when (should-park?)
                  (park-current-thread-if-masked!% rt-prx with-gen should-park? :timeout timeout)))
              ;; If another thread did not beat us to parking, wait on the CV
              (rec wait-loop ()
                (unmask-and-await-safely-with% ;; (A)
                 rt-prx
                 timeout
                 (.park-cv thread)
                 (.park-lock thread)
                 :release-on-timeout True)
                ;; If we've been woken up, unmask, release, and return
                (if (>= (bt:read (.fired-gen thread)) new-gen)
                    (progn
                      (let _ = (bt:release (.park-lock thread)))
                      (values))
                    ;; Otherwise, re-loop
                    (wait-loop)))))
        (progn
          ;; Expire the checked-out generation. This CAS is safe because, if
          ;; fired-gen was updated, then new-gen is already expired.
          (bt:cas! (.fired-gen thread) fired-gen new-gen)
          (let _ = (bt:release (.park-lock thread)))
          (values))))

  (declare park-current-thread-if!% (Runtime :rt IoThread
                                            => Proxy :rt
                                            * (Generation -> Void)
                                            * (Void -> Boolean)
                                            &key (:timeout TimeoutStrategy)
                                            -> Void))
  (define (park-current-thread-if!% rt-prx with-gen should-park? &key (timeout NoTimeout))
    (mask-current-thread!%)
    (park-current-thread-if-masked!% rt-prx with-gen should-park? :timeout timeout)
    (unmask-current-thread!%))

  (declare unpark-thread-masked!% (Generation * IoThread -> Boolean))
  (define (unpark-thread-masked!% gen thread)
    "Attempt to unpark. Returns `True` if unparked, `False` if stale.

Concurrent:
  - WARNING: Assumes thread is already masked!"
    ;; CONCURRENT:
    ;; - Notifying after release is valid because all waiter/notifiers evaluate guard
    ;;   condition and interpose lock acquisition before waiting/notifying.
    ;;   See https://stackoverflow.com/questions/21439359/signal-on-condition-variable-without-holding-lock

    ;; Only unpark if the targeted gen is more recent than the last fired gen
    (if (> gen (Generation (bt:read (.fired-gen thread))))
        (progn
          (bt:acquire (.park-lock thread))
          (if (> gen (Generation (bt:read (.fired-gen thread))))
              (progn
                (atomic-set-generation%! gen (.fired-gen thread))
                (let _ = (bt:release (.park-lock thread)))
                (bt:notify (.park-cv thread))
                True)
              (progn
                (let _ = (bt:release (.park-lock thread)))
                False)))
        False))

  (declare unpark-thread!% (Generation * IoThread -> Boolean))
  (define (unpark-thread!% gen thread)
    "Attempt to unpark. Returns `True` if unparked, `False` if stale."
    ;; CONCURRENT:
    ;; - Masks around the critical region
    ;; - Notifying after release is valid because all waiter/notifiers evaluate guard
    ;;   condition and interpose lock acquisition before waiting/notifying.
    ;;   See https://stackoverflow.com/questions/21439359/signal-on-condition-variable-without-holding-lock

    ;; Only unpark if the targeted gen is more recent than the last fired gen
    (if (> gen (Generation (bt:read (.fired-gen thread))))
        (progn
          (mask-current-thread!%)
          (bt:acquire (.park-lock thread))
          (if (> gen (Generation (bt:read (.fired-gen thread))))
              (progn
                (atomic-set-generation%! gen (.fired-gen thread))
                (let _ = (bt:release (.park-lock thread)))
                (bt:notify (.park-cv thread))
                (unmask-current-thread!%)
                True)
              (progn
                (let _ = (bt:release (.park-lock thread)))
                (unmask-current-thread!%)
                False)))
        False))
  )

;;;
;;; IoThread Concurrent Instance
;;;

;; TODO: Try to move this to a later file, where it can re-open the package
;; and base the instance on the machinery already provided by Threads.
;; I tried this and got some type inference errors that I *think* were a
;; Coalton bug on the fundeps, but need more investigation.
(coalton-toplevel

  (define-instance (Concurrent IoThread Unit)
    (inline)
    (define (stop thread)
      (wrap-io (stop!% thread) Unit))
    (inline)
    (define (await thread)
      (raise-result-dynamic (wrap-io (join!% thread))))
    (inline)
    (define (mask thread)
      (wrap-io (mask!% thread) Unit))
    (inline)
    (define (unmask thread)
      (wrap-io (unmask!% thread) Unit))
    (inline)
    (define (unmask-finally thread callback)
      (lift-to
       (with-run-in-io
         (fn (run)
           (wrap-io (unmask-finally!% thread (fn (mode)
                                               (run! (run (callback mode)))))
                    Unit))))))

  )
