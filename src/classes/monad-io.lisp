(cl:in-package :cl-user)
(defpackage :io/classes/monad-io
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/types
   #:coalton-library/monad/classes
   #:io/utils
   )
  (:import-from #:coalton-library/experimental/loops
   #:dotimes
   #:dolist)
  (:import-from #:coalton-library/experimental/do-control-loops-adv
   #:LoopT)
  (:local-nicknames
   (:c #:coalton-library/cell)
   (:it #:coalton-library/iterator)
   (:st #:coalton-library/monad/statet)
   (:e #:coalton-library/monad/environment))
  (:export
   #:MonadIo
   #:derive-monad-io
   #:wrap-io_
   #:wrap-io
   #:unit-io

   #:BaseIo
   #:run!
   #:run-unsafe!
   #:run-handled!
   #:run-as!

   #:LiftIo
   #:derive-lift-io
   #:lift-io

   #:UnliftIo
   #:with-run-in-io
   #:base-io-prx-for
   #:unlift-io-prx-for))

(in-package :io/classes/monad-io)

(named-readtables:in-readtable coalton:coalton)

(cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(coalton-toplevel

  ;;;
  ;;; Define the Core Classes
  ;;;

  (define-class (Monad :m => MonadIo :m)
    (wrap-io_
     "Wrap a (potentially) side-effectful function in the monad."
     ((Void -> :a) -> :m :a)))

  (define-class ((MonadIo :i) (MonadIo :m) => LiftIo :i :m (:m -> :i))
    (lift-io (:i :a -> :m :a)))

  (define-class (LiftIo :m :m => BaseIo :m)
    "A 'base' IO implementation, which can be run to execute some
(potentially side-effectful) operation."
    (run!
     "Run a (potentially) side-effectful operation. Throws any unhandled exceptions."
     (:m :a -> :a))
    (run-unsafe!
     "Run a (potentially) side-effectful operation. Throws any unhandled exceptions.

WARNING: Not meant to be used top-level! Use `run!` to run an operation. `run-unsafe!` is
intended to be used to run an IO inside of an already-running IO for optimizations."
     (:m :a -> :a))
    (run-handled!
     "Run a (potentially) side-effectful operation. Returns any unhandled
exceptions as an (Err e)."
     (:m :a -> Result Dynamic :a)))

  (define-class ((LiftIo :i :m) (BaseIo :i) => UnliftIo :m :i (:m -> :i))
    (with-run-in-io (((:m :a -> :i :a) -> :i :b) -> :m :b)))
  )

;;;
;;; Derive Macros
;;;

(defmacro derive-monad-io (monad-param monadT-form)
  "Automatically derive an instance of MonadIo for a monad transformer.

Example:
  (derive-monad-io :m (st:StateT :s :m))"
  `(define-instance (MonadIo ,monad-param => MonadIo ,monadT-form)
     (define wrap-io_ (compose lift wrap-io_))))

(defmacro derive-lift-io (monad-param monadT-form)
  "Automatically derive an instance of LiftIo for a monad transformer.

Example:
  (derive-lift-io :m (e:EnvT :e :m))"
  `(define-instance ((LiftIo :i ,monad-param) => LiftIo :i ,monadT-form)
     (define lift-io (compose lift lift-io))))

(coalton-toplevel

  ;;;
  ;;; Define Standard Library Instances
  ;;;

  (derive-monad-io :m (st:StateT :s :m))
  (derive-monad-io :m (e:EnvT :env :m))
  (derive-monad-io :m (LoopT :m))

  (derive-lift-io :m (st:StateT :s :m))
  (derive-lift-io :m (e:EnvT :env :m))
  (derive-lift-io :m (LoopT :m))

  (define-instance (UnliftIo :m :r => UnliftIo (e:EnvT :env :m) :r)
    (inline)
    (define (with-run-in-io enva*ioa-->iob)
      (e:EnvT
       (fn (env)
         (with-run-in-io
           (fn (ma*ioa-->iob)
             (enva*ioa-->iob
              (fn (m-env)
               (ma*ioa-->iob
                (e:run-envT m-env env))))))))))

  (inline)
  (declare base-io-prx-for (UnliftIo :r :i => Proxy (:r :a) -> Proxy (:i :b)))
  (define (base-io-prx-for _)
    "For an UnliftIo, get a proxy for its BaseIo."
    Proxy)

  (inline)
  (declare unlift-io-prx-for (UnliftIo :r :i => Proxy (:i :a) -> Proxy (:r :b)))
  (define (unlift-io-prx-for _)
    "For an BaseIo, get a proxy for one of its UnliftIo's."
    Proxy)
  )

;;;
;;; Monad Helpers
;;;

(defmacro wrap-io (cl:&body body)
  "Wrap the execution of BODY in the IO monad.
Supports any MonadIo instance.

Example:
  (wrap-io
    (lisp (-> :a) (str)
      (cl:print str))"
  `(wrap-io_ (fn () ,@body)))

(defmacro unit-io (cl:&body body)
  "Wrap the execution of BODY in the IO monad, and return Unit.
Supports any MonadIo instance. Usefuly to easily call `Void` functions.

Example:
  (wrap-io
    (lisp (-> :a) (str)
      (cl:print str))"
  `(wrap-io_ (fn ()
               ,@body
               Unit)))

(defmacro run-as! (m-type m-op)
  "Run M-OP using the concrete RunIo M-TYPE. Useful for situations where
you want to create a generic MonadIo operation and immediately run it,
so the compiler can't infer the type of the actual monad you want to use.

Example:
  (run-as! (IO Unit) (pure Unit))

NOTE: Unfortunately, there seems to be a type inference bug that requires
putting in the full type of M-OP, not just (IO :a).
"

  ;; NOTE: This should be fine, until Coalton gets scoped type variables.
  ;; Then we'll need to use a gensym to construct the keyword.
  ;; NOTE: This *should* work. See above.
  ;; `(run! (the (,m-type :a) ,m-op)))
  `(run! (the ,m-type ,m-op)))

