#lang racket/base

;; The FFI binding to CUDD's BDDs. A node pointer's low bit is CUDD's
;; complement mark: the pointer with it set denotes the node's negation.
(provide cudd-available? cudd-wmc-available? cudd-wmc-start! cudd-wmc-weight! cudd-wmc-prob
         cudd-init cudd-new-var cudd-one cudd-and cudd-or cudd-not
         cudd-ref! cudd-deref! cudd-regular cudd-complement?
         cudd-constant? cudd-index cudd-then cudd-else cudd-dag-size
         cudd-same? cudd-reorderings cudd-size cudd-autodyn! cudd-key
         cudd-time-limit! cudd-no-time-limit! (struct-out exn:cudd-timeout))

(require ffi/unsafe ffi/unsafe/define racket/runtime-path racket/math)

(define lib-path
  (let ([dir (or (getenv "CUDD_LIB_DIR")
                 (build-path (find-system-path 'home-dir) ".cache" "probalog-bench" "psouffle"
                             "cudd-install" "lib"))])
    (build-path dir "libcudd")))
;; Loaded only if present: probalog falls back to rsdd without it.
(define lib (ffi-lib lib-path #:fail (lambda () #f)))
(define (cudd-available?) (and lib #t))
(define-ffi-definer define-cudd lib #:default-make-fail make-not-available)

(define _manager _pointer)
(define _node _pointer)

;; The probability walk in C (cudd-wmc/), built with cc against this CUDD;
;; without it guards.rkt walks the diagram from Racket.
(define-runtime-path wmc-path "cudd-wmc/libprobalog_cudd_wmc")
(define wmc-lib (and lib (ffi-lib wmc-path #:fail (lambda () #f))))
(define (cudd-wmc-available?) (and wmc-lib #t))
(define-ffi-definer define-wmc wmc-lib #:default-make-fail make-not-available)
(define-wmc probalog_cudd_start (_fun _manager -> _void))
(define-wmc probalog_cudd_weight (_fun _double -> _void))
(define-wmc probalog_cudd_prob (_fun _manager _node -> _double))
(define (cudd-wmc-start! m) (probalog_cudd_start m))
(define (cudd-wmc-weight! p) (probalog_cudd_weight p))
(define (cudd-wmc-prob m f) (probalog_cudd_prob m f))

(define-cudd Cudd_Init (_fun _uint _uint _uint _uint _size -> _manager))
(define-cudd Cudd_bddNewVar (_fun _manager -> _node))
(define-cudd Cudd_ReadOne (_fun _manager -> _node))
(define-cudd Cudd_bddAnd (_fun _manager _node _node -> _node))
(define-cudd Cudd_bddOr (_fun _manager _node _node -> _node))
(define-cudd Cudd_Ref (_fun _node -> _void))
(define-cudd Cudd_RecursiveDeref (_fun _manager _node -> _void))
(define-cudd Cudd_IsConstant (_fun _node -> _int))
(define-cudd Cudd_NodeReadIndex (_fun _node -> _uint))
(define-cudd Cudd_T (_fun _node -> _node))
(define-cudd Cudd_E (_fun _node -> _node))
(define-cudd Cudd_DagSize (_fun _node -> _int))
(define-cudd Cudd_ReadReorderings (_fun _manager -> _uint))
(define-cudd Cudd_ReadSize (_fun _manager -> _int))
(define-cudd Cudd_AutodynEnable (_fun _manager _int -> _void))
(define-cudd Cudd_ResetStartTime (_fun _manager -> _void))
(define-cudd Cudd_SetTimeLimit (_fun _manager _ulong -> _ulong))
(define-cudd Cudd_UnsetTimeLimit (_fun _manager -> _void))
(define-cudd Cudd_ReadErrorCode (_fun _manager -> _int))
(define-cudd Cudd_ClearErrorCode (_fun _manager -> _void))

;; An operation that CUDD's time limit stopped (CUDD_TIMEOUT_EXPIRED).
(struct exn:cudd-timeout exn:fail ())
(define (cudd-time-limit! m ms)
  (Cudd_ClearErrorCode m)
  (Cudd_ResetStartTime m)
  (Cudd_SetTimeLimit m (max 1 (exact-round ms))))
(define (cudd-no-time-limit! m) (Cudd_UnsetTimeLimit m) (Cudd_ClearErrorCode m))

;; CUDD's defaults: 256 slots a subtable, a 256K-entry cache, no memory cap.
(define (cudd-init) (Cudd_Init 0 0 256 262144 0))
(define (cudd-new-var m) (null-check 'cudd-new-var m (Cudd_bddNewVar m)))
(define (cudd-one m) (Cudd_ReadOne m))
(define (null-check who m p)
  (cond
    [p p]
    [(= (Cudd_ReadErrorCode m) 4)   ; CUDD_TIMEOUT_EXPIRED
     (Cudd_ClearErrorCode m)
     (raise (exn:cudd-timeout "CUDD's time limit expired" (current-continuation-marks)))]
    [else (error who "CUDD failed: error code ~a" (Cudd_ReadErrorCode m))]))
(define (cudd-and m f g) (null-check 'cudd-and m (Cudd_bddAnd m f g)))
(define (cudd-or m f g) (null-check 'cudd-or m (Cudd_bddOr m f g)))
(define (cudd-ref! p) (Cudd_Ref p))
(define (cudd-deref! m p) (Cudd_RecursiveDeref m p))

(define (key p) (cast p _pointer _uintptr))
(define (unkey k) (cast k _uintptr _pointer))
;; Cudd_Not, Cudd_Regular and Cudd_IsComplement are macros on the low bit.
(define (cudd-not p) (unkey (bitwise-xor (key p) 1)))
(define (cudd-regular p) (unkey (bitwise-and (key p) (bitwise-not 1))))
(define (cudd-complement? p) (odd? (key p)))
(define (cudd-key p) (key p))
(define (cudd-same? p q) (= (key p) (key q)))

(define (cudd-constant? p) (= 1 (Cudd_IsConstant p)))
(define (cudd-index p) (Cudd_NodeReadIndex p))
(define (cudd-then p) (Cudd_T p))
(define (cudd-else p) (Cudd_E p))
(define (cudd-dag-size p) (Cudd_DagSize p))
(define (cudd-reorderings m) (Cudd_ReadReorderings m))
(define (cudd-size m) (Cudd_ReadSize m))

;; CUDD's Cudd_ReorderingType, from cudd.h.
(define methods
  (hash "sift" 4 "sift-converge" 5 "symm-sift" 6 "symm-sift-converge" 7
        "window2" 8 "window3" 9 "window4" 10 "group-sift" 14 "group-sift-converge" 15
        "annealing" 16 "genetic" 17 "linear" 18 "linear-converge" 19 "lazy-sift" 20
        "exact" 21))
(define (cudd-autodyn! m name)
  (Cudd_AutodynEnable m (hash-ref methods name (lambda () (error 'cudd "unknown reordering: ~a" name)))))
