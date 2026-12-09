#lang racket/base

;; The guard operations that `hash-set.rkt` builds sym-sets out of, over one
;; of three BDD backends, chosen by PROBALOG_BACKEND: CUDD's (`cudd`, the
;; default where CUDD is installed; reordering by PROBALOG_REORDER, e.g.
;; `sift`), rsdd's (`rsdd`, the default without CUDD) or Aytdd's (`aytdd`).
(provide guard-true guard-false
         guard-var guard-and guard-or guard-not
         guard-implies
         guard-equiv? guard-prob
         guard-true? guard-false? guard-size
         reset-guards! add-reset-hook! guard-stats
         set-op-hook! set-reorder! set-backend-deadline! guard-timeout?
         total-bdd-time)

(require "rsdd.rkt"
         "cudd.rkt"
         "aytdd.rkt"
         "engine/gvector.rkt"
         ffi/unsafe
         ffi/unsafe/custodian)

(define backend
  (let ([b (getenv "PROBALOG_BACKEND")])
    (cond
      [(member b '("rsdd" "cudd" "aytdd")) b]
      [b (error 'probalog "unknown PROBALOG_BACKEND: ~a (rsdd, cudd or aytdd)" b)]
      [(cudd-available?) "cudd"]
      [else "rsdd"])))
(when (and (equal? backend "cudd") (not (cudd-available?)))
  (error 'probalog "PROBALOG_BACKEND=cudd, but the CUDD library was not found (set CUDD_LIB_DIR)"))
(when (and (equal? backend "aytdd") (not (aytdd-available?)))
  (error 'probalog "PROBALOG_BACKEND=aytdd, but libaytdd was not found (set AYTDD_LIB_DIR)"))
(define aytdd-backend? (equal? backend "aytdd"))
(define cudd-backend? (equal? backend "cudd"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The manager
;;

(define builder #f)
(define weights #f)      ; label -> (cons false-weight true-weight)
(define cache #f)        ; scratch cells allocated by wmc
(define ops 0)           ; every guard operation, for guard-stats

;; Run after each reset, so state holding guards (accumulated evidence,
;; caches) can drop what is now meaningless. Without this a stale guard
;; outlives its manager and the next operation on it faults in Rust
;; rather than raising.
;; CUDD's state. A guard is a cg holding one reference to its node, given
;; back when the cg is collected. Old managers are never quit, so a late
;; finalizer always finds its own.
(define cudd #f)
(define cudd-one-g #f)
(define cudd-zero-g #f)
(struct cg (mgr ptr))

;; Aytdd's state. A guard is the BDD's word: 0 false, 1 true, the low bit
;; negation, equal words equal functions. The labeling is rebuilt when a
;; variable is added after the last count.
(define ay #f)
(define ay-labeling #f)

(define reset-hooks '())
(define (add-reset-hook! thunk) (set! reset-hooks (cons thunk reset-hooks)))

(define (reset-guards!)
  (cond
    [aytdd-backend?
     (set! ay (aytdd-manager))
     (set! ay-labeling #f)
     (set! weights (make-gvector))]
    [cudd-backend?
     (set! cudd (cudd-init))
     (when (cudd-wmc-available?) (cudd-wmc-start! cudd))
     (define r (or reorder (getenv "PROBALOG_REORDER")))
     (when (and r (not (equal? r "none"))) (cudd-autodyn! cudd r))
     (set! weights (make-gvector))
     (set! cudd-one-g (c-wrap (cudd-one cudd)))
     (set! cudd-zero-g (c-wrap (cudd-not (cudd-one cudd))))]
    [else
     (set! builder (mk-bdd-manager-default-order 0))
     (register-finalizer-and-custodian-shutdown builder free-bdd-manager)
     ;; labels come out sequentially from 0, so appending per variable
     ;; keeps gvector index and label in step
     (set! weights (make-gvector))
     (set! cache (box '()))
     (register-finalizer-and-custodian-shutdown cache free-weight-cache)])
  (set! ops 0)
  ;; after the new manager is in place, so hooks may build guards
  (for-each (lambda (t) (t)) reset-hooks))

;; Called every 256 guard operations, between calls into the backend, so a
;; caller can abandon work in progress (engine/ground-first.rkt's race).
(define op-hook #f)
(define (set-op-hook! f) (set! op-hook f))
(define (op!)
  (set! ops (add1 ops))
  (when (and op-hook (zero? (bitwise-and ops 255))) (op-hook)))

;; A time limit the backend enforces inside its own operations, in ms from
;; now, or #f for none: CUDD's, where an operation past it raises
;; exn:cudd-timeout. The other backends have none, so only the op hook
;; stops them, between operations.
(define (set-backend-deadline! ms)
  (when cudd-backend?
    (if ms (cudd-time-limit! cudd ms) (cudd-no-time-limit! cudd))))
(define (guard-timeout? e) (exn:cudd-timeout? e))

;; The reordering the next reset gives a CUDD manager, over PROBALOG_REORDER.
(define reorder #f)
(define (set-reorder! r) (set! reorder r))

;; Milliseconds spent inside the backend's operations, for the timing
;; split. It overlaps the engine's phases rather than adding to them.
(define total-bdd-time 0.0)
(define-syntax-rule (in-rsdd e)
  (let ([start (current-inexact-monotonic-milliseconds)])
    (begin0 e
            (set! total-bdd-time
                  (+ total-bdd-time (- (current-inexact-monotonic-milliseconds) start))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CUDD

(define (c-wrap p)
  (cudd-ref! p)
  (define m cudd)
  (define g (cg m p))
  (register-finalizer g (lambda (g) (cudd-deref! (cg-mgr g) (cg-ptr g))))
  g)

(define (c-var p)
  (gvector-add! weights (exact->inexact p))
  (when (cudd-wmc-available?) (cudd-wmc-weight! (exact->inexact p)))
  (c-wrap (cudd-new-var cudd)))

(define (c-true? g) (cudd-same? (cg-ptr g) (cg-ptr cudd-one-g)))
(define (c-false? g) (cudd-same? (cg-ptr g) (cg-ptr cudd-zero-g)))

(define (c-and a b)
  (cond [(or (c-false? a) (c-false? b)) cudd-zero-g]
        [(c-true? a) b] [(c-true? b) a]
        [else (op!) (c-wrap (in-rsdd (cudd-and cudd (cg-ptr a) (cg-ptr b))))]))
(define (c-or a b)
  (cond [(or (c-true? a) (c-true? b)) cudd-one-g]
        [(c-false? a) b] [(c-false? b) a]
        [else (op!) (c-wrap (in-rsdd (cudd-or cudd (cg-ptr a) (cg-ptr b))))]))
(define (c-not a)
  (cond [(c-true? a) cudd-zero-g] [(c-false? a) cudd-one-g]
        [else (op!) (c-wrap (cudd-not (cg-ptr a)))]))

;; A regular node's probability and its negation's, memoised by node for
;; one count. Both are sums of products, so neither is computed as one
;; minus the other, which loses digits near 1. Every variable's weights sum
;; to one, so a level the diagram skips needs no factor.
;; In C where cudd-wmc/ is built, with a memo kept across counts.
(define (c-prob g)
  (if (cudd-wmc-available?)
      (cudd-wmc-prob cudd (cg-ptr g))
      (c-prob/racket g)))

(define (c-prob/racket g)
  (define memo (make-hasheqv))
  ;; (values p(node) p(not node)) for a pointer
  (define (value p)
    (define r (cudd-regular p))
    (define-values (v nv)
      (cond
        [(cudd-constant? r) (values 1.0 0.0)]
        [else
         (define k (cudd-key r))
         (define hit (hash-ref memo k #f))
         (cond
           [hit (values (car hit) (cdr hit))]
           [else
            (define w (gvector-ref weights (cudd-index r)))
            (define-values (t nt) (value (cudd-then r)))
            (define-values (e ne) (value (cudd-else r)))
            (define x (+ (* w t) (* (- 1.0 w) e)))
            (define nx (+ (* w nt) (* (- 1.0 w) ne)))
            (hash-set! memo k (cons x nx))
            (values x nx)])]))
    (if (cudd-complement? p) (values nv v) (values v nv)))
  (define-values (v _) (value (cg-ptr g)))
  v)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Aytdd

(define (a-var p)
  (define v (gvector-count weights))
  (gvector-add! weights (exact->inexact p))
  (set! ay-labeling #f)
  (aytdd-var ay v))

(define (a-and a b)
  (cond [(or (= a 0) (= b 0)) 0] [(= a 1) b] [(= b 1) a]
        [else (op!) (in-rsdd (aytdd-and ay a b))]))
(define (a-or a b)
  (cond [(or (= a 1) (= b 1)) 1] [(= a 0) b] [(= b 0) a]
        [else (op!) (in-rsdd (aytdd-or ay a b))]))

(define (a-prob g)
  (cond
    [(= g 0) 0.0]
    [(= g 1) 1.0]
    [else
     (unless ay-labeling
       (set! ay-labeling
             (aytdd-labeling (for/vector #:length (gvector-count weights)
                                         ([i (in-range (gvector-count weights))])
                               (gvector-ref weights i)))))
     (aytdd-amc ay g ay-labeling)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; rsdd

;; A fresh variable holding with probability p, independent of every
;; other. p of 0 or 1 is a constant, not a variable, so an unannotated
;; program allocates none.
(define (r-var p)
  (define l (rsdd-label builder))
  (gvector-add! weights (cons (- 1 p) p))
  (rsdd-var builder l))

;; Unnormalised probability that a guard holds.
;;
;; SHARP EDGE: `wmc` memoises in each node's scratch cell, keyed by the
;; number of variables, so results hold only while existing weights are
;; unchanged. True here: conditioning conjoins evidence rather than
;; reweighting.
(define (r-prob g) (wmc g weights cache))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Operations

(define (guard-true)  (cond [aytdd-backend? 1] [cudd-backend? cudd-one-g] [else (make-rsdd-true builder)]))
(define (guard-false) (cond [aytdd-backend? 0] [cudd-backend? cudd-zero-g] [else (make-rsdd-false builder)]))

(define (guard-var p)
  (cond
    [(= p 0) (guard-false)]
    [(= p 1) (guard-true)]
    [aytdd-backend? (a-var p)]
    [cudd-backend? (c-var p)]
    [else (r-var p)]))

(define (guard-and a b)
  (cond [aytdd-backend? (a-and a b)] [cudd-backend? (c-and a b)]
        [else (op!) (in-rsdd (rsdd-and builder a b))]))
(define (guard-or a b)
  (cond [aytdd-backend? (a-or a b)] [cudd-backend? (c-or a b)]
        [else (op!) (in-rsdd (rsdd-or builder a b))]))
(define (guard-not a)
  (cond [aytdd-backend? (bitwise-xor a 1)] [cudd-backend? (c-not a)]
        [else (op!) (in-rsdd (rsdd-not builder a))]))

(define (guard-implies a b) (guard-or (guard-not a) b))

;; Logical equivalence: canonical diagrams make it a comparison.
(define (guard-equiv? a b)
  (cond [aytdd-backend? (= a b)]
        [cudd-backend? (cudd-same? (cg-ptr a) (cg-ptr b))]
        [else (op!) (in-rsdd (rsdd-equal? builder a b))]))

(define (guard-true? g)  (cond [aytdd-backend? (eqv? g 1)] [cudd-backend? (c-true? g)] [else (rsdd-true? g)]))
(define (guard-false? g) (cond [aytdd-backend? (eqv? g 0)] [cudd-backend? (c-false? g)] [else (rsdd-false? g)]))

(define (guard-prob g) (cond [aytdd-backend? (a-prob g)] [cudd-backend? (c-prob g)] [else (r-prob g)]))

;; The guard's BDD nodes.
(define (guard-size g)
  (cond
    [aytdd-backend? (if (< g 2) 0 (aytdd-node-count ay g))]
    [cudd-backend? (if (or (c-true? g) (c-false? g)) 0 (cudd-dag-size (cg-ptr g)))]
    [(or (rsdd-true? g) (rsdd-false? g)) 0]
    [else (rsdd-nodes g)]))

(define (guard-stats)
  (cond
    [aytdd-backend?
     (list (cons 'guard-ops ops)
           (cons 'apply-calls (aytdd-allocated ay))
           (cons 'variables (gvector-count weights)))]
    [cudd-backend?
     (list (cons 'guard-ops ops)
           (cons 'apply-calls (cudd-reorderings cudd))
           (cons 'variables (gvector-count weights)))]
    [else
     (list (cons 'guard-ops ops)
           (cons 'apply-calls (rsdd-num-recursive-calls builder))
           (cons 'variables (gvector-count weights)))]))

(reset-guards!)
