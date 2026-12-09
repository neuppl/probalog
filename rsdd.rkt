#lang racket/base

(provide (struct-out semiring) make-semiring
         semiring-zero semiring-one
         boolean-semiring number-semiring log-semiring
         expectation-semiring polynomial-semiring
         mk-bdd-manager-default-order free-bdd-manager
         rsdd-label rsdd-var
         rsdd-and rsdd-or rsdd-not rsdd-equal?
         rsdd-true? rsdd-false?
         make-rsdd-true make-rsdd-false
         rsdd-nodes rsdd-num-recursive-calls
         wmc free-weight-cache)

(require ffi/unsafe
         "ffi-lazy.rkt"
         racket/match
         "engine/gvector.rkt")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FFI prelude

(define rsdd-lib (memo-lib (lambda () (ffi-lib "librsdd"))))
(define-lazy-definer define-rsdd rsdd-lib)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The builder
;;
;; A manager owns every diagram made from it. Nothing here may outlive
;; its builder: an operation on a node whose manager has been freed
;; faults in Rust rather than raising.

(define-cpointer-type _rsdd_bdd_builder)
(define-cpointer-type _rsdd_bdd_ptr)

(define-rsdd mk-bdd-manager-default-order
  (_fun _int64 -> _rsdd_bdd_builder)
  #:c-id mk_bdd_manager_default_order)

(define-rsdd free-bdd-manager
  (_fun _rsdd_bdd_builder -> _void)
  #:c-id free_bdd_manager)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Variables and constants

;; Labels are handed out sequentially from 0, which is what lets the
;; weight map be a gvector indexed by label.
(define-rsdd rsdd-label
  (_fun _rsdd_bdd_builder -> _int64)
  #:c-id bdd_new_label)

(define-rsdd bdd-var
  (_fun _rsdd_bdd_builder _int64 _stdbool -> _rsdd_bdd_ptr)
  #:c-id bdd_var)

;; Always the positive literal; negation is a separate operation.
(define (rsdd-var builder label) (bdd-var builder label #t))

(define-rsdd make-rsdd-true
  (_fun _rsdd_bdd_builder -> _rsdd_bdd_ptr) #:c-id bdd_true)
(define-rsdd make-rsdd-false
  (_fun _rsdd_bdd_builder -> _rsdd_bdd_ptr) #:c-id bdd_false)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Operations

(define-rsdd rsdd-and
  (_fun _rsdd_bdd_builder _rsdd_bdd_ptr _rsdd_bdd_ptr -> _rsdd_bdd_ptr)
  #:c-id bdd_and)
(define-rsdd rsdd-or
  (_fun _rsdd_bdd_builder _rsdd_bdd_ptr _rsdd_bdd_ptr -> _rsdd_bdd_ptr)
  #:c-id bdd_or)
(define-rsdd rsdd-not
  (_fun _rsdd_bdd_builder _rsdd_bdd_ptr -> _rsdd_bdd_ptr)
  #:c-id bdd_negate)

;; Diagrams are canonical, so equivalence is a comparison rather than a
;; search.
(define-rsdd rsdd-equal?
  (_fun _rsdd_bdd_builder _rsdd_bdd_ptr _rsdd_bdd_ptr -> _stdbool)
  #:c-id bdd_eq)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Inspection

(define-rsdd rsdd-true?
  (_fun _rsdd_bdd_ptr -> _stdbool) #:c-id bdd_is_true)
(define-rsdd rsdd-false?
  (_fun _rsdd_bdd_ptr -> _stdbool) #:c-id bdd_is_false)
(define-rsdd rsdd-neg?
  (_fun _rsdd_bdd_ptr -> _stdbool) #:c-id bdd_is_neg)
(define-rsdd rsdd-low
  (_fun _rsdd_bdd_ptr -> _rsdd_bdd_ptr) #:c-id bdd_low)
(define-rsdd rsdd-high
  (_fun _rsdd_bdd_ptr -> _rsdd_bdd_ptr) #:c-id bdd_high)
(define-rsdd rsdd-topvar
  (_fun _rsdd_bdd_ptr -> _int64) #:c-id bdd_topvar)
(define-rsdd rsdd-nodes
  (_fun _rsdd_bdd_ptr -> _size) #:c-id bdd_count_nodes)

;; Every apply call rsdd has made on this builder. The one number that
;; tracks how much work inference actually did.
(define-rsdd rsdd-num-recursive-calls
  (_fun _rsdd_bdd_builder -> _size)
  #:c-id bdd_num_recursive_calls)

;; Each node carries one scratch word, which `wmc` memoises into.
(define-rsdd rsdd-scratch
  (_fun _rsdd_bdd_ptr _gcpointer -> _gcpointer) #:c-id bdd_scratch)
(define-rsdd rsdd-set-scratch!
  (_fun _rsdd_bdd_ptr _gcpointer -> _void) #:c-id bdd_set_scratch)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Semirings
;;
;; What the weights on a diagram mean, and how to combine them. `wmc`
;; only ever adds along a node's two branches and multiplies down an
;; edge, so swapping the semiring reinterprets the same traversal:
;; probabilities with (+, *), satisfiability with (or, and), log-space
;; with (logsumexp, +), gradients with the expectation semiring.
;;
;; Zero and one come from calling the operations with no arguments,
;; which is why `make-semiring` lifts fixed-arity operations to
;; variadic ones carrying their identity.

(struct semiring (predicate add mul)
  #:property prop:procedure 0)

(define (semiring-zero s) ((semiring-add s)))
(define (semiring-one s)  ((semiring-mul s)))

(define (lift-op unit op)
  (case-lambda
    [() unit]
    [args (foldl op unit args)]))

(define (make-semiring p zero add one mul)
  (semiring p (lift-op zero add) (lift-op one mul)))

;; Probabilities. What probalog uses.
(define number-semiring (semiring number? + *))

;; Whether any model exists at all, ignoring weights.
(define boolean-semiring
  (make-semiring boolean?
                 #f (lambda (a b) (or a b))
                 #t (lambda (a b) (and a b))))

;; The same counts in log space, where a long chain of multiplications
;; will not underflow.
(define log-add
  (case-lambda
    [() -inf.0]
    [args (log (apply + (map exp args)))]))
(define log-semiring (semiring real? log-add +))

;; Carries a probability alongside its derivative, so one traversal
;; yields both the marginal and its gradient.
(define expectation-semiring
  (make-semiring
   (lambda (v) (and (list? v) (= 2 (length v)) (andmap real? v)))
   (list 0 0)
   (match-lambda**
    [((list p u) (list q v)) (list (+ p q) (+ u v))])
   (list 1 0)
   (match-lambda**
    [((list p u) (list q v)) (list (* p q) (+ (* p v) (* q u)))])))

;; Coefficient lists over another semiring, for counting by size or
;; tracking a marginal as a polynomial in one fact's probability.
(define (polynomial-semiring semi)
  (match-define (semiring predicate add mul) semi)
  (define (polynomial? v) (and (list? v) (andmap predicate v)))
  (define (polynomial-add p1 p2)
    (let go ([p1 p1] [p2 p2])
      (match* (p1 p2)
        [('() '()) '()]
        [('() p2) p2]
        [(p1 '()) p1]
        [((cons c1 r1) (cons c2 r2)) (cons (add c1 c2) (go r1 r2))])))
  (define (polynomial-mul p1 p2)
    (cond
      [(and (null? p1) (null? p2)) '()]
      [else
       (define result (make-vector (sub1 (+ (length p1) (length p2)))
                                   (semiring-zero semi)))
       (for ([c1 (in-list p1)] [k (in-naturals)]
             #:when #t
             [c2 (in-list p2)] [l (in-naturals)])
         (define i (+ k l))
         (vector-set! result i (add (vector-ref result i) (mul c1 c2))))
       (vector->list result)]))
  (make-semiring polynomial?
                 '() polynomial-add
                 (list (mul)) polynomial-mul))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Weighted model counting

;; The weight of `val` under `weights`: a gvector indexed by label
;; holding `(cons false-weight true-weight)`. With the default semiring
;; those weights are probabilities and this is the probability that
;; `val` holds; under another semiring they are whatever that semiring
;; measures, and the weight map must hold its elements rather than
;; reals.
;;
;; The count is over every variable in `weights`, smoothed: a variable
;; the diagram skips contributes the sum of its two weights. A label is
;; also its position in the order, so the variables an edge skips are
;; the labels strictly between its ends, and the terminals sit at
;; position n. Every variable is unconditional here (no path condition),
;; so no smoothing needs a guard. Where every variable's weights sum to
;; one, smoothing is the identity and is skipped.
;;
;; A node's value is memoised in its scratch cell for both polarities --
;; a negated pointer denotes the same node read the other way round --
;; keyed by the semiring and the number of variables, since smoothed
;; values depend on both. `cache` is a box of the cells allocated, since
;; immobile cells are not garbage collected; `free-weight-cache` releases
;; them.
;;
;; SHARP EDGE: the memo assumes existing weights never change, only that
;; variables are added. That holds for probalog, where conditioning
;; conjoins evidence rather than reweighting.
(define (wmc val weights cache [semi number-semiring])
  (match-define (semiring _ add mul) semi)
  (define zero (semiring-zero semi))
  (define one (semiring-one semi))
  (define n (gvector-count weights))
  (define gap (smoothing-gaps weights n add mul one))
  (define (position v) (if (or (rsdd-true? v) (rsdd-false? v)) n (rsdd-topvar v)))
  (define (go val)
    (define neg? (rsdd-neg? val))
    (define cell (rsdd-scratch val #f))
    (define entry (and cell (ptr-ref cell _racket 0)))
    (define valid? (and entry (eq? (vector-ref entry 0) semi) (= (vector-ref entry 1) n)))
    (define self (and valid? (vector-ref entry (if neg? 3 2))))
    (cond
      [self self]
      [(rsdd-true? val) (if neg? zero one)]
      [(rsdd-false? val) (if neg? one zero)]
      [else
       (define x (rsdd-topvar val))
       (define w (gvector-ref weights x))
       (define (branch weight child)
         (mul weight (mul (gap (add1 x) (position child)) (go child))))
       (define result
         (add (branch (car w) (rsdd-low val))
              (branch (cdr w) (rsdd-high val))))
       (define other (and valid? (vector-ref entry (if neg? 2 3))))
       (define new (if neg? (vector semi n other result) (vector semi n result other)))
       (cond
         [cell (ptr-set! cell _racket new)]
         [else
          (define scratch (malloc-immobile-cell new))
          (set-box! cache (cons scratch (unbox cache)))
          (rsdd-set-scratch! val scratch)])
       result]))
  (mul (gap 0 (position val)) (go val)))

;; (gap a b): the product of every variable's weight sum over labels a to
;; b - 1, or one for all of them where every sum is one. A segment tree,
;; since a semiring need not have division.
(define (smoothing-gaps weights n add mul one)
  (define sums
    (for/vector #:length n ([i (in-range n)])
      (define w (gvector-ref weights i))
      (add (car w) (cdr w))))
  (define (unit? s) (or (equal? s one) (and (number? s) (number? one) (= s one))))
  (cond
    [(for/and ([s (in-vector sums)]) (unit? s)) (lambda _ one)]
    [else
     (define size (let loop ([k 1]) (if (>= k n) k (loop (* 2 k)))))
     (define tree (make-vector (* 2 size) one))
     (for ([s (in-vector sums)] [i (in-naturals)]) (vector-set! tree (+ size i) s))
     (for ([i (in-range (sub1 size) 0 -1)])
       (vector-set! tree i (mul (vector-ref tree (* 2 i)) (vector-ref tree (add1 (* 2 i))))))
     (lambda (a b)
       (let loop ([l (+ a size)] [r (+ b size)] [acc one])
         (cond
           [(>= l r) acc]
           [else
            (define acc1 (if (odd? l) (mul acc (vector-ref tree l)) acc))
            (define acc2 (if (odd? r) (mul acc1 (vector-ref tree (sub1 r))) acc1))
            (loop (quotient (if (odd? l) (add1 l) l) 2)
                  (quotient (if (odd? r) (sub1 r) r) 2)
                  acc2)])))]))

(define (free-weight-cache cache)
  (for ([ptr (in-list (unbox cache))])
    (free-immobile-cell ptr)))
