(cl:in-package :cl-user)
(defpackage :benchmark-utils
  (:use
   #:coalton
   #:coalton-prelude
   #:io/monad-io
   )
  (:local-nicknames
   (:bt #:io/utilities/bt-compat))
  (:import-from #:io/io-impl/simple-io #:IO #:run-io-unhandled!)
  (:export
   #:sample-io
   #:s-new
   #:s-signal
   #:s-await
   ))
(in-package :benchmark-utils)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (declare sample-io (IO :a -> IO :a))
  (define (sample-io workload)
    (let run = (fn () (run-io-unhandled! workload)))
    (wrap-io
      (lisp (-> :a) (run)
        (io/benchmarks:with-benchmark-sampling
          (cl:funcall run))))))

(coalton-toplevel
  (declare s-new (MonadIo :m => :m bt:Semaphore))
  (define s-new
    (wrap-io (bt:new-sm)))

  (define (s-signal s)
    (wrap-io (bt:signal s 1)))

  (define (s-await s)
    (wrap-io (bt:await-sm s)))
  )
