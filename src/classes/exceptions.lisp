(cl:in-package :cl-user)
(defpackage :io/classes/exceptions
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/experimental/do-control-core
   #:io/utils)
  (:import-from #:coalton-library/types
   #:RuntimeRepr)
  (:local-nicknames
   (:r #:coalton-library/result)
   (:st #:coalton-library/monad/statet)
   (:e #:coalton-library/monad/environment)
   )
  (:export
   #:Exceptions
   #:raise
   #:raise-dynamic
   #:reraise
   #:handle-exc
   #:handle-all
   #:try-dynamic

   #:finally
   #:on-success-or-exception
   #:do-finally

   #:try
   #:try-all
   #:raise-result
   #:lift-result
   #:raise-result-dynamic
   #:lift-result-dynamic
   #:wrap-error_
   #:wrap-error

   #:do-reraise
   #:do-handle-exc
   #:do-handle-all
   ))
(in-package :io/classes/exceptions)

(named-readtables:in-readtable coalton:coalton)

;;; Exception & Resource naming conventions:
;;;
;;; operation/op:      A function/monad operation that is run as the "main" operation
;;;                    in an exception/resource combinator.
;;; 
;;; finally(-op):      A function/monad operation that should always be run after the
;;;                    computation, regardless of its success or failure.
;;;
;;; release(-op):      A function/monad operation that should always be run after the
;;;                    computation, regardless of its success or failure, to release
;;;                    a previously acquired resource.
;;;
;;; on-exception(-op): A function/monad operation that should only be run after a
;;;                    failed computation.
;;;
;;; on-success(-op):   A function/monad operation that should only be run after a
;;;                    successful computation.

;; NOTE: Unlike most IO classes, this one can't be implemented on top of
;; standard MonadIo functionality. As such, it has no implement macro.
;;
;; Also, `handle-exc` can't be simply lifted with `lift`, so there's no
;; derive monad either. See the implementations for the Std. Library
;; transformers below for examples.

(coalton-toplevel
  ;; NOTE: The second argument for several of these could be :m :a. Wrapping
  ;; in a function call allows transformer instances to avoid running-down
  ;; to the base Exceptions layer in the stack, even if no
  ;; exceptions are raised. The alternative is to limit those functions to
  ;; just instances of UnliftIo.
  (define-class (Monad :m => Exceptions :m)
    "A Monad that can raise and handle exceptions. IMPORTANT: Any Exceptions
must catch and wrap all unhandled errors inside a wrap-io call."
    (raise
     "Raise an exception."
     ((RuntimeRepr :e) (Exception :e) => :e -> :m :a))
    (raise-dynamic
     "Raise an exception wrapped in a Dynamic. Mainly useful to hand-off eexceptions
between IO instances."
     (Dynamic -> :m :a))
    (reraise
     "Run an operation, run `on-exception` if the first operation raised, then re-raise
the exception. If `on-exception` raises, that exception will be emitted instead of the
original exception."
     (:m :a * (Void -> :m :b) -> :m :a))
    (handle-exc
     "Run an operation, immediately handling if it raised an exception that matches :e."
     (RuntimeRepr :e => :m :a * (:e -> :m :a) -> :m :a))
    (handle-all
     "Run an operation, immediately handling any exceptions raised."
     (:m :a * (Void -> :m :a) -> :m :a))
    (try-dynamic
     "Bring any unhandled exceptions into a Result wrapped in Dynamic."
     (:m :a -> :m (Result Dynamic :a)))))

(coalton-toplevel
  (inline)
  (declare try ((Exceptions :m) (RuntimeRepr :e) => :m :a -> :m (Result :e :a)))
  (define (try op)
     "Bring any unhandled exceptions of type :e up into a Result.
Continues to carry any unhandeld exceptions not of type :e."
    (handle-exc
     (map Ok op)
     (compose pure Err)))

  (inline)
  (declare try-all (Exceptions :m => :m :a -> :m (Optional :a)))
  (define (try-all op)
    "Bring the result of OP up into an Optional. Returns None if OP
raised any exceptions."
    (handle-all
     (map Some op)
     (fn () (pure None))))

  (inline)
  (declare raise-result ((Exceptions :m) (Exception :e) => :m (Result :e :a) -> :m :a))
  (define (raise-result io-res)
    "Raise any (Err :e) into :m. Useful if (Err :e) represents any unhandleable, fatal
exception to the program."
    (matchM io-res
      ((Ok a)
       (pure a))
      ((Err e)
       (raise e))))

  (inline)
  (declare lift-result ((Exceptions :m) (Exception :e) => Result :e :a -> :m :a))
  (define (lift-result res)
    (match res
      ((Ok a) (pure a))
      ((Err e) (raise e))))

  (inline)
  (declare raise-result-dynamic (Exceptions :m => :m (Result Dynamic :a) -> :m :a))
  (define (raise-result-dynamic op)
    (matchM op
      ((Ok a)
       (pure a))
      ((Err dyn-e)
       (raise-dynamic dyn-e))))

  (inline)
  (declare lift-result-dynamic (Exceptions :m => Result Dynamic :a -> :m :a))
  (define (lift-result-dynamic res)
    (match res
      ((Ok a) (pure a))
      ((Err e) (raise-dynamic e))))

  (inline)
  (declare wrap-error_ (Exceptions :m => (Void -> :a) -> :m :a))
  (define (wrap-error_ op)
    "Run `op`, catching any unhandled Lisp/Coalton errors and raising
them as exceptions."
    (raise-result-dynamic (pure
                           (r:map-err to-dynamic
                                      (catch-thunk op)))))
  )

(defmacro wrap-error (cl:&body body)
    "Run BODY, catching any unhandled Lisp/Coalton errors and raising
them as exceptions."
  `(wrap-error_ (fn () ,@body)))

;;;
;;; Class-based functions
;;; 

(coalton-toplevel
  (inline)
  (declare finally (Exceptions :m => :m :a * :m :b -> :m :a))
  (define (finally op finally-op)
    "Run `op` followed by `finally-op`, returning the result of `op`. If `op` raises,
`finally-op` is run and `op`'s exception is re-raised. If `finally-op` raises, that
exception is propogated instead of `op`'s exception."
    (reraise
     (do
      (result <- op)
      finally-op
      (pure result))
     (fn () finally-op)))

  (inline)
  (declare on-success-or-exception (Exceptions :m => :m :a * :m :b * :m :c -> :m :a))
  (define (on-success-or-exception op on-success on-exception)
    "Run `op`. If `op` raises an exception, run `on-exception` and re-raise `op`'s
exception. If `op` succeeds, run `on-success` and return the result from `op`.

If either `on-success` or `on-exception` raise an exception, that exception is raised
instead."
    (do
     (result <-
       (reraise
        op
        (fn () on-exception)))
     on-success
     (pure result))))

;;;
;;; Syntax Macros
;;;

(defmacro do-reraise (op cl:&body body)
  "Convenience macro for reraise."
  `(reraise ,op
    (fn ()
      (do
       ,@body))))

(defmacro do-finally (finally-op cl:&body body)
  "Type: (Exceptions :m => :m :b &body :m :a -> :m :a)

Run `body` followed by `finally-op`, returning the result of `body`. If `body` raises,
`finally-op` is run and `body`'s exception is re-raised. If `finally-op` raises, that
exception is propogated instead of `body`'s exception.

`body` is wrapped in `do` notation."
  `(finally
    (do
     ,@body)
    ,finally-op))

(defmacro do-handle-exc (op (err-sym) cl:&body body)
  "Convenience macro for handle."
  `(handle-exc ,op
    (fn (,err-sym)
      (do
       ,@body))))

(defmacro do-handle-all (op cl:&body body)
  "Convenience macro for handle-all.

Example:

(do-handle-all add-three-ints
  (modify (Cons 2))
  (pure 10))
===>
(handle-all add-three-ints
  (fn ()
    (do
     (modify (cons 2))
     (pure 10))))
"
  `(handle-all ,op
    (fn ()
     (do
      ,@body))))

;;;
;;; Std. Library Transformer Instances
;;;

(coalton-toplevel

  (inline)
  (declare handle-stateT ((Exceptions :m) (RuntimeRepr :e)
                          => st:StateT :s :m :a * (:e -> st:StateT :s :m :a)
                          -> st:StateT :s :m :a))
  (define (handle-stateT st-op st-on-exception)
    (st:StateT
     (fn (s)
       (handle-exc
        (st:run-stateT st-op s)
        (fn (e)
          (st:run-stateT
           (st-on-exception e)
           s))))))

  (inline)
  (declare handle-all-stateT (Exceptions :m
                              => st:StateT :s :m :a * (Void -> st:StateT :s :m :a)
                              -> st:StateT :s :m :a))
  (define (handle-all-stateT st-op st-on-exception)
    (st:StateT
     (fn (s)
       (handle-all
        (st:run-stateT st-op s)
        (fn ()
         (st:run-stateT (st-on-exception) s))))))

  (inline)
  (declare reraise-stateT (Exceptions :m
                           => st:StateT :s :m :a
                           * (Void -> st:StateT :s :m :b)
                           -> st:StateT :s :m :a))
  (define (reraise-stateT st-op st-on-exception)
    (st:StateT
     (fn (s)
       (reraise
        (st:run-stateT st-op s)
        (fn ()
          (st:run-stateT
           (st-on-exception) s))))))

  (inline)
  (declare try-dynamic-stateT (Exceptions :m
                               => st:StateT :s :m :a
                               -> st:StateT :s :m (Result Dynamic :a)))
  (define (try-dynamic-stateT st-op)
    (st:StateT
     (fn (s)
       (let result? =
         (try-dynamic
          (st:run-stateT st-op s)))
       (matchM result?
         ((Ok (Tuple s2 x))
          (pure (Tuple s2 (Ok x))))
         ((Err dyn-e)
          (pure (Tuple s (Err dyn-e))))))))

  (define-instance (Exceptions :m => Exceptions (st:StateT :s :m))
    (define raise (compose lift raise))
    (define raise-dynamic (compose lift raise-dynamic))
    (define reraise reraise-stateT)
    (define handle-exc handle-stateT)
    (define handle-all handle-all-stateT)
    (define try-dynamic try-dynamic-stateT))

  (inline)
  (declare handle-envT ((Exceptions :m) (RuntimeRepr :err)
                        => e:EnvT :e :m :a * (:err -> e:EnvT :e :m :a)
                        -> e:EnvT :e :m :a))
  (define (handle-envT env-op env-on-exception)
    (e:EnvT
     (fn (env)
       (handle-exc
        (e:run-envT env-op env)
        (fn (err)
          (e:run-envT
           (env-on-exception err)
           env))))))

  (inline)
  (declare handle-all-envT (Exceptions :m
                            => e:EnvT :e :m :a * (Void -> e:EnvT :e :m :a)
                            -> e:EnvT :e :m :a))
  (define (handle-all-envT env-op env-on-exception)
    (e:EnvT
     (fn (env)
       (handle-all
        (e:run-envT env-op env)
        (fn ()
          (e:run-envT
           (env-on-exception)
           env))))))

  (inline)
  (declare reraise-envT (Exceptions :m
                            => e:EnvT :e :m :a * (Void -> e:EnvT :e :m :b)
                            -> e:EnvT :e :m :a))
  (define (reraise-envT env-op env-on-exception)
    (e:EnvT
     (fn (env)
       (reraise
        (e:run-envT env-op env)
        (fn ()
          (e:run-envT
           (env-on-exception)
           env))))))

  (inline)
  (declare try-dynamic-envT (Exceptions :m
                             => e:EnvT :e :m :a
                             -> e:EnvT :e :m (Result Dynamic :a)))
  (define (try-dynamic-envT env-op)
    (e:EnvT
     (fn (env)
       (let result? =
         (try-dynamic
          (e:run-envT env-op env)))
       (matchM result?
         ((Ok x)
          (pure (Ok x)))
         ((Err dyn-e)
          (pure (Err dyn-e)))))))

  (define-instance (Exceptions :m => Exceptions (e:EnvT :e :m))
    (define raise (compose lift raise))
    (define raise-dynamic (compose lift raise-dynamic))
    (define reraise reraise-envT)
    (define handle-exc handle-envT)
    (define handle-all handle-all-envT)
    (define try-dynamic try-dynamic-envT))

  ;; TODO: Add instance for LoopT
  )
