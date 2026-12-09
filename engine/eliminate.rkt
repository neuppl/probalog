#lang racket/base

;; Ground first, part 2: solving a cyclic component by Gaussian elimination
;; over the Boolean semiring instead of iterating to a fixpoint.

(provide (all-defined-out))
(require racket/match
         "ground.rkt"
         "../guards.rkt"
         "gvector.rkt")

(define (conj-of guard-of d)
  (for/fold ([c (guard-true)]) ([p (in-list d)]) (guard-and c (guard-of p))))

;; The premise of `d` in the component, or #f. linear-recursion? rules out
;; a second one.
(define (internal-premise member? d)
  (for/fold ([found #f]) ([p (in-list d)] #:when (member? p))
    (when (and found (not (= found p)))
      (error 'run-datalog "internal: atoms ~a and ~a are in one cycle" found p))
    p))

;; Gaussian elimination of a cyclic component. Nodes go in greedy order of
;; fill, |in| × |out|, nodes read outside the component last, and ties to
;; the node whose labels hold the fewest original edges, so a long cycle's
;; labels merge in balanced pairs rather than one growing path, then to the
;; later-numbered node (measured best on chordring). Only nodes read
;; outside, and what their equations reach, are solved.
(define (solve-eliminate g comp member? guards base-guard guard-of last?)
  (define A (make-hasheqv))
  (define in (make-hasheqv))   ; j -> (hasheqv i -> L_ij)
  (define out (make-hasheqv))  ; i -> (hasheqv j -> #t)
  (for ([f (in-list comp)])
    (hash-set! in f (make-hasheqv))
    (hash-set! out f (make-hasheqv))
    (hash-set! A f (base-guard f)))
  (for* ([f (in-list comp)] [d (in-list (in-derivations g f))])
    (define b (internal-premise member? d))
    (cond
      [(not b) (hash-set! A f (guard-or (hash-ref A f) (conj-of guard-of d)))]
      [(= b f) (void)]
      [else
       (define l (conj-of guard-of (filter (lambda (p) (not (= p b))) d)))
       (hash-update! (hash-ref in f) b (lambda (old) (guard-or old l)) (guard-false))
       (hash-set! (hash-ref out b) f #t)]))
  (define n (gvector-count (ground-atoms g)))
  (define (edge i j) (+ (* i n) j))
  (define w (make-hasheqv))   ; edge -> original edges in its label
  (for* ([(j ls) (in-hash in)] [i (in-hash-keys ls)]) (hash-set! w (edge i j) 1))
  (define (weight k)
    (+ (for/sum ([i (in-hash-keys (hash-ref in k))]) (hash-ref w (edge i k)))
       (for/sum ([j (in-hash-keys (hash-ref out k))]) (hash-ref w (edge k j)))))
  (define (key k)
    (list (+ (* (hash-count (hash-ref in k)) (hash-count (hash-ref out k)))
             (if (last? k) (expt 2 40) 0))
          (weight k)))
  ;; entries are (fill weight id): smaller fill, then weight, then larger id
  (define (before? a b)
    (match-define (list fa wa ia) a)
    (match-define (list fb wb ib) b)
    (or (< fa fb) (and (= fa fb) (or (< wa wb) (and (= wa wb) (>= ia ib))))))
  (define heap (make-heap before?))
  (for ([k (in-list comp)]) (heap-add! heap (append (key k) (list k))))
  (define done (make-hasheqv))
  (define order '())
  (let loop ()
    (when (positive? (heap-count heap))
      (match-define (list f t k) (heap-min heap))
      (heap-remove-min! heap)
      (cond
        [(or (hash-ref done k #f) (not (equal? (list f t) (key k)))) (loop)]
        [else
         (define preds (hash-ref in k))
         (define a (hash-ref A k))
         (for ([j (in-list (hash-keys (hash-ref out k)))])
           (define in-j (hash-ref in j))
           (define l-kj (hash-ref in-j k))
           (hash-remove! in-j k)
           (unless (guard-false? a)
             (hash-set! A j (guard-or (hash-ref A j) (guard-and a l-kj))))
           (for ([(i l-ik) (in-hash preds)] #:unless (= i j))
             (hash-update! in-j i (lambda (old) (guard-or old (guard-and l-ik l-kj))) (guard-false))
             (hash-update! w (edge i j) (lambda (old) (+ old (hash-ref w (edge i k)) (hash-ref w (edge k j)))) 0)
             (hash-set! (hash-ref out i) j #t))
           (heap-add! heap (append (key j) (list j))))
         (for ([i (in-hash-keys preds)])
           (hash-remove! (hash-ref out i) k)
           (heap-add! heap (append (key i) (list i))))
         (hash-set! done k #t)
         (set! order (cons k order))
         (loop)])))
  ;; each equation reads only nodes eliminated after it
  (define (solve k)
    (or (vector-ref guards k)
        (let ([v (for/fold ([v (hash-ref A k)]) ([(i l) (in-hash (hash-ref in k))])
                   (guard-or v (guard-and (solve i) l)))])
          (vector-set! guards k v)
          v)))
  (for ([k (in-list order)] #:when (last? k)) (solve k)))
