(cl:in-package :cl-user)
(defpackage :io/utilities/garbage-compat
  (:use
   #:coalton
   #:coalton-prelude
   )
  (:import-from #:coalton-library/types
   #:RuntimeRepr)
  (:local-nicknames
   (:tg #:trivial-garbage)
   )
  (:export
   #:WeakPointer
   #:make-weak-pointer
   #:weak-pointer-alive?
   #:weak-pointer-collected?

   #:force-gc
   ))

(in-package :io/utilities/garbage-compat)

(cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 1)))

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (repr :native (cl:satisfies tg:weak-pointer-p))
  (define-type (WeakPointer :a))

  (inline)
  (declare make-weak-pointer (RuntimeRepr :a => :a -> WeakPointer :a))
  (define (make-weak-pointer obj)
    "Make a weak pointer to `obj`.

Warning: `obj` must exist on the heap and it must not be `nil`. `RuntimeRepr` does not
guarantee this."
    (lisp (-> WeakPointer :a) (obj)
      (tg:make-weak-pointer obj)))

  (inline)
  (declare weak-pointer-alive? (RuntimeRepr :a => WeakPointer :a -> Boolean))
  (define (weak-pointer-alive? ptr)
    "Returns `True` if the target of the weak pointer has not been garbage collected."
    (lisp (-> Boolean) (ptr)
      (cl:not (cl:not (tg:weak-pointer-value ptr)))))

  (inline)
  (declare weak-pointer-collected? (RuntimeRepr :a => WeakPointer :a -> Boolean))
  (define (weak-pointer-collected? ptr)
    "Returns `True` if the target of the weak pointer has been garbage collected."
    (lisp (-> Boolean) (ptr)
      (cl:not (tg:weak-pointer-value ptr))))

  (inline)
  (declare force-gc (&key (:full Boolean) -> Void))
  (define (force-gc &key (full False))
    (lisp (-> :a) (full)
      (tg:gc :full full))
    (values))
  
  )
