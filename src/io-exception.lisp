(cl:in-package :cl-user)
(defpackage :io/exceptions
  (:use
   #:coalton
   #:coalton-prelude
   #:io/classes/exceptions)
  (:export
   ;; Re-exports from io/classes/exceptions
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
(in-package :io/exceptions)
