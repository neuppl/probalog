#lang racket/base

;; The FFI binding to Aytdd's BDDs with complement edges (capi/include/aytdd/bcdd.h).
;; A BDD is a 32-bit word, (target << 1) | complement with target zero the
;; terminal: 0 is false, 1 is true, the low bit is negation, and equal words
;; are equal functions. Variables are ordered by number, 0 nearest the root.
;; The library frees no node.
;;
;; It ships as a static archive; the shared library this loads is linked
;; from it (see aytdd/README.md in the bench cache), from $AYTDD_LIB_DIR or
;; the bench cache.
(provide aytdd-available? aytdd-manager aytdd-var aytdd-and aytdd-or
         aytdd-node-count aytdd-labeling aytdd-amc aytdd-allocated)

(require ffi/unsafe ffi/unsafe/define)

(define lib-path
  (build-path (or (getenv "AYTDD_LIB_DIR")
                  (build-path (find-system-path 'home-dir) ".cache" "probalog-bench" "aytdd" "lib"))
              "libaytdd"))
(define lib (ffi-lib lib-path #:fail (lambda () #f)))
(define (aytdd-available?) (and lib #t))
(define-ffi-definer define-aytdd lib #:default-make-fail make-not-available)

;; aytdd_bcdd_config: initial table sizes (0 takes the package's default)
;; and the stored decisions per cache slot at which a table grows (0 never).
(define-cstruct _config ([node-table _size] [and-cache _size] [xor-cache _size] [ite-cache _size]
                         [and-exist-cache _size] [compose-cache _size] [vector-compose-cache _size]
                         [ratio _uint8]))

(define _manager _pointer)
(define _bdd _uint32)

(define-aytdd aytdd_bcdd_manager_new (_fun _config-pointer/null -> _manager))
(define-aytdd aytdd_bcdd_var (_fun _manager _uint32 -> _bdd))
(define-aytdd aytdd_bcdd_and (_fun _manager _bdd _bdd -> _bdd))
(define-aytdd aytdd_bcdd_or (_fun _manager _bdd _bdd -> _bdd))
(define-aytdd aytdd_bcdd_node_count (_fun _manager _bdd -> _uint64))
(define-aytdd aytdd_bcdd_allocated_nodes (_fun _manager -> _uint64))
(define-aytdd aytdd_labeling_new (_fun _uint32 _int _int _int -> _pointer))
(define-aytdd aytdd_labeling_free (_fun _pointer -> _void))
(define-aytdd aytdd_labeling_set_prob_double (_fun _pointer _uint32 _double -> _void))
(define-aytdd aytdd_bcdd_amc_double (_fun _manager _bdd _pointer -> _double))

;; The configuration of the example in capi/include/aytdd/bcdd.h: a
;; conjunction table of 2^19 slots, and tables that grow at one slot per 64
;; stored decisions, where the package's defaults keep every table at its
;; initial size. The paper's benchmark adapter (2^18 slots, growth at 128, a
;; node table reserved from the memory budget) was slower here: grid8 in
;; 16.8s against 6.2s.
(define (aytdd-manager)
  (define c (make-config 0 (arithmetic-shift 1 19) 0 0 0 0 0 64))
  (or (aytdd_bcdd_manager_new c) (error 'aytdd "the runtime did not start")))
(define (aytdd-var m v) (aytdd_bcdd_var m v))
(define (aytdd-and m f g) (aytdd_bcdd_and m f g))
(define (aytdd-or m f g) (aytdd_bcdd_or m f g))
(define (aytdd-node-count m f) (aytdd_bcdd_node_count m f))
(define (aytdd-allocated m) (aytdd_bcdd_allocated_nodes m))

;; A labeling of probabilities in doubles under sum and product, variable i
;; true with probability (vector-ref ps i); freed when collected.
(define (aytdd-labeling ps)
  (define lab (aytdd_labeling_new (max 1 (vector-length ps)) 0 1 0))
  (for ([p (in-vector ps)] [i (in-naturals)]) (aytdd_labeling_set_prob_double lab i p))
  (define holder (box lab))
  (register-finalizer holder (lambda (b) (aytdd_labeling_free (unbox b))))
  holder)

;; The probability of f under a labeling.
(define (aytdd-amc m f holder) (aytdd_bcdd_amc_double m f (unbox holder)))
