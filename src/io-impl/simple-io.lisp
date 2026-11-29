(cl:in-package :cl-user)
(defpackage :io/io-impl/simple-io
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/functions
   #:io/utils
   #:io/threads-exceptions
   #:io/classes/thread
   #:io/classes/delay
   #:io/classes/exceptions
   #:io/classes/monad-io
   #:io/io-impl/io-runtime/runtime
   #:io/io-impl/io-runtime/delay
   #:io/io-impl/runtime
   )
  (:import-from #:coalton-library/types
   #:RuntimeRepr)
  (:local-nicknames
   (:r #:coalton-library/result)
   (:st #:coalton-library/monad/statet)
   (:env #:coalton-library/monad/environment)
   )
  (:export
   ;; Library Public
   #:IO
   #:run-io!
   #:run-io-handled!
   #:do-run-io!

   #:raise-io
   #:raise-io_
   #:raise-dynamic-io
   #:reraise-io
   #:handle-io
   #:handle-all-io
   #:try-dynamic-io

   #:with-run-in-io_

   ;; Library Private
   #:run-io-no-cleanup!
   #:run-io-unhandled!
   ))
(in-package :io/io-impl/simple-io)

(cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

;;;
;;; Debugging Helpers
;;;

(defmacro compile-debug-sleep (sleep-ms)
  "If environmental variable SIMPLE_IO_DEBUG_SLEEP = 'y', sleep for SLEEP-MS.
See >>="
  (cl:if (cl:equalp (uiop:getenv "SIMPLE_IO_DEBUG_SLEEP") "y")
         `(lisp (-> Void) ()
            (cl:format cl:t "~%Entering compile debug sleep~%")
            (cl:sleep ,(cl:/ sleep-ms 1000.0)))
         `Unit))

;;;
;;; Simple IO
;;;

(coalton-toplevel

  ;;
  ;; IO Monad
  ;;
  (repr :transparent)
  (define-type (IO :a)
    (IO% (Void -> :a)))

  (inline)
  (declare wrap-io%_ ((Void -> :a) -> IO :a))
  (define (wrap-io%_ f)
    (IO% f))

  ;; NOTE: Catching prevents SBCL from optimizing tail calls because it needs to protect
  ;; the stack. Therefore run-io-handled!% can *only* be called in exception combinators,
  ;; where we'll eat the cost (in theory looping those could blow the stack) and at
  ;; the top-level run boundary. Usually use run-io-unhandled! or run-io!
  (inline)
  (declare run-io-handled!% (IO :a -> Result IoError :a))
  (define (run-io-handled!% (IO% f->a?))
    "Run an IO, but instead of raising, pass on any exceptions. Used internally to
implement Exceptions and handle asynchronous exception signals."
    (catch-thunk f->a?))

  (inline)
  (declare run-io-handled! (IO :a -> Result Dynamic :a))
  (define (run-io-handled! io)
    (r:map-err (fn (io-err)
                 (match io-err
                   ((UnhandledError _ _)
                    (to-dynamic io-err))
                   ((HandledError dyn-err _)
                    dyn-err)))
               (run-io-handled!% io)))

  (inline)
  (declare run-io-unhandled! (IO :a -> :a))
  (define (run-io-unhandled! (IO% f->a?))
    (f->a?))

  (declare run-io-no-cleanup! (IO :a -> :a))
  (define (run-io-no-cleanup! io-op)
    "Top-level run-io! that raises any unhandled exceptions. Also sets the current thread
as the global thread for structured concurrency. Does not cleanup child threads on
completion. Used for internal testing only."
    (let f = (fn ()
               (let result =
                 (match (run-io-handled!% io-op)
                   ((Ok a)
                    a)
                   ((Err io-err)
                    (match io-err
                      ((UnhandledError _ throw-thunk)
                       (throw-thunk)
                       (error "Malformed UnhandledError throw-thunk"))
                      ((HandledError _ err-thunk)
                       (err-thunk)
                       (error "Malformed HandledError err-thunk"))))))
               result))
    (lisp (-> :a) (f)
      ;; Only bind dynamic variables if at the top level
      (cl:if *global-thread*
             (call-coalton-function f)
             (cl:let* ((current-thread (call-coalton-function construct-toplevel-current-thread))
                       (*current-thread* current-thread)
                       (*global-thread* current-thread))
               (call-coalton-function f)))))

  (inline)
  (declare run-io! (IO :a &key (:disable-masking Boolean) -> :a))
  (define (run-io! io-op &key (disable-masking False))
    "Top-level run-io! that raises any unhandled exceptions. Also sets the current thread
as the global thread for structured concurrency, and exits any child threads on exit.

Can disable masking with `:disable-masking` set to `True.` For programs that need
high-performance hot loops around a cheap synchronized IO operation, such as enqueuing to
an MPMC queue, this can give up to a ~33% speedup. However, if the loop is also doing any
meaningful CPU work or any kind of slow IO call (like writing to a file or reading from a
network socket), then disabling masking will likely not result in a significant speedup.

If masking is disabled, then asynchronous thread stopping is not safe. Because of this,
all structured concurrency thread cleanups except the top level will join child threads
but not stop them. So if masking is disabled, threads must stop cooperatively. Regardless,
all threads will be stopped by the main thread when `run-io!` completes."
    ;; CONCURRENT:
    ;;   - Masks around stop-and-join-children!%
    (let toplevel? = (lisp (-> Boolean) () (cl:null *global-thread*)))
    (let f = (fn ()
               (let result =
                 (match (if toplevel?
                            (dynamic-bind ((*masking-enabled* (not disable-masking)))
                              (run-io-handled!% io-op))
                            (run-io-handled!% io-op))
                   ((Ok a)
                    a)
                   ((Err io-err)
                    (match io-err
                      ((UnhandledError _ throw-thunk)
                       (throw-thunk)
                       (error "Malformed UnhandledError throw-thunk"))
                      ((HandledError _ err-thunk)
                       (err-thunk)
                       (error "Malformed HandledError err-thunk"))))))
               (when toplevel?
                 (mask-current-thread!%)
                 (stop-and-join-children!% (current-thread!%))
                 (unmask-current-thread!%))
               result))
    (lisp (-> :a) (f toplevel?)
      ;; Only bind dynamic variables and set up catching if at the top level
      (cl:if toplevel? 
             (cl:let* ((current-thread (call-coalton-function construct-toplevel-current-thread))
                       (*current-thread* current-thread)
                       (*global-thread* current-thread))
               (cl:handler-case
                   (call-coalton-function f)
                 (cl:error (e)
                   ;; NOTE: No performance need to respect disable-masking for toplevel cleanup.
                   ;; Safer to guarantee toplevel thread can't be stopped.
                   (coalton
                    (mask-current-thread!%)
                    (stop-and-join-children!% (current-thread!%))
                    (unmask-current-thread!%))
                   (cl:error e))))
             (call-coalton-function f))))

  (define-instance (Functor IO)
    (inline)
    (define (map fa->b io-a)
      (match io-a
        ((IO% funit->a)
         (IO%
          (fn ()
            (fa->b (funit->a))))))))

  (define-instance (Applicative IO)
    (inline)
    (define (pure x) (IO% (fn () x)))
    (inline)
    (define (liftA2 fa*b->c (IO% f->a) (IO% f->b))
      (IO%
       (fn ()
         (fa*b->c
          (f->a)
          (f->b))))))

  (define-instance (Monad IO)
    (inline)
    (define (>>= (IO% f->a) fa->io-b)
      (IO%
       (fn ()
         ;; It's VERY difficult to determinalistically test the thread runtime's
         ;; behavior for managing async exceptions outside of the wrap-io boundary.
         ;; To support those test cases, IO provides a conditional compilation
         ;; mechanism to insert a 5 MS sleep during the >>= operation, which is
         ;; guaranteed to be outside of wrap-io.
         ;;
         ;; To trigger this, set SIMPLE_IO_DEBUG_SLEEP = 'y' and compile simple-io.lisp
         (let a = (f->a))
         (compile-debug-sleep 5)
         (run-io-unhandled! (fa->io-b a))))))

  (inline)
  (declare raise-io (Exception :e => :e -> IO :a))
  (define (raise-io e)
    (IO% (fn () (throw (HandledError (to-dynamic e)
                                     (fn () (throw e)))))))

  (inline)
  (declare raise-dynamic-io (Dynamic -> IO :a))
  (define (raise-dynamic-io dyn)
    (IO% (fn () (throw (HandledError dyn
                                     (fn () (throw-dynamic dyn)))))))

  (inline)
  (declare raise-io_ (Exception :e => :e -> IO Unit))
  (define raise-io_ raise-io)

  (inline)
  (declare reraise-io (IO :a * (Void -> IO :b) -> IO :a))
  (define (reraise-io op on-exception-op)
    (IO%
     (fn ()
       (let result = (run-io-handled!% op))
       (match result
         ((Ok a)
          a)
         ((Err e)
          (run-io-unhandled! (on-exception-op))
          (throw e))))))

  (inline)
  (declare handle-io (RuntimeRepr :e => IO :a * (:e -> IO :a) -> IO :a))
  (define (handle-io io-op on-exception-op)
    (IO%
     (fn ()
      (let result = (run-io-handled!% io-op))
      (match result
        ((Ok a)
         a)
        ((Err io-err)
         (match io-err
           ((UnhandledError _ _)
            (throw io-err))
           ((HandledError e? _)
            (let casted = (cast e?))
            (match casted
              ((Some e)
               (run-io-unhandled! (on-exception-op e)))
              ((None)
               (throw io-err))))))))))

  (inline)
  (declare handle-all-io (IO :a * (Void -> IO :a) -> IO :a))
  (define (handle-all-io io-op on-exception-op)
    "Run IO-OP, and run `on-exception-op` to handle exceptions of any type thrown by IO-OP."
    (IO%
     (fn ()
      (let result = (run-io-handled!% io-op))
      (match result
        ((Ok a)
         a)
        ((Err io-err)
         ;; Don't allow handle-all to accidentally mask the thread!
         (if (is-threading-exception io-err)
             (throw io-err)
             (run-io-unhandled! (on-exception-op))))))))

  (inline)
  (declare try-dynamic-io (IO :a -> IO (Result Dynamic :a)))
  (define (try-dynamic-io io-op)
    (IO%
     (fn ()
       (let result = (run-io-handled!% io-op))
       (match result
         ((Ok a)
          (Ok a))
         ((Err io-err)
          ;; Don't allow accidentally masking the thread!
          (if (is-threading-exception io-err)
              (throw io-err)
              (match io-err
                ((UnhandledError _ _)
                 (throw io-err))
                ((HandledError e _)
                 (Err e)))))))))

  ;;
  ;; Exceptions Instance
  ;;

  (define-instance (Exceptions IO)
    (define raise raise-io)
    (define raise-dynamic raise-dynamic-io)
    (define reraise reraise-io)
    (define handle-exc handle-io)
    (define handle-all handle-all-io)
    (define try-dynamic try-dynamic-io))

  (define-instance (LiftIo IO IO)
    (inline)
    (define lift-io id))

  (define-instance (BaseIo IO)
    (inline)
    (define run! run-io!)
    (inline)
    (define run-unsafe! run-io-unhandled!)
    (inline)
    (define run-handled! run-io-handled!))

  (define-instance (UnliftIo IO IO)
    (inline)
    (define (with-run-in-io inner)
      (inner id)))

  (declare with-run-in-io_ (UnliftIo :m IO => (((:m :a -> IO :a) -> IO :b) -> :m :b)))
  (define with-run-in-io_
    "`with-run-in-io`, but pegged to the simple-io implementation. Useful when you
need to unlift, run, then immediately re-run a function. See, e.g., io-file:with-open-file%."
    with-run-in-io)

  ;;
  ;; MonadIo Instances
  ;;

  (define-instance (MonadIo IO)
    (inline)
    (define wrap-io_ wrap-io%_)))

(defmacro do-run-io! (cl:&body body)
  `(run-io!
    (do ,@body)))

;;;
;;; IO Capability Implementations
;;;

(coalton-toplevel
  (define-instance (Threads IoRuntime IoThread IO))
  (define-instance (Delays IoRuntime IO))
  (io/gen-impl/mut:implement-mutable-var IO)
  (io/gen-impl/file:implement-files IO)
  (io/gen-impl/random:implement-random IO)
  (io/gen-impl/term:implement-terminal IO)
  (io/gen-impl/unique:implement-unique-gen IO)
  (io/gen-impl/network:implement-sockets IO)
  )
