#lang racket/base

;; Indexes over facts and join ordering, shared by both evaluation
;; strategies: facts by predicate and by argument value, and the order a
;; rule body's atoms are joined in.

(provide (all-defined-out))
(require racket/list
         "program.rkt")

;; all is a fallback for by-pos, which indexes arguments at every position.
;; Indexes hold facts, not guards: a fact's guard is read from the current
;; set when it is matched, so an index stays valid as guards grow and only
;; needs extending with facts that are new.
(struct pred-index ([all #:mutable] [count #:mutable] by-pos) #:transparent)
(define (empty-pred-index) (pred-index '() 0 (hash)))

;; by-pos maps a position to a hash from value to (cons count facts), so
;; a lookup can pick the smallest bucket among the bound positions.
(define (pred-index-add pi f)
  (define new-by-pos
    (for/fold ([bp (pred-index-by-pos pi)]) ([a (fact-args f)] [i (in-naturals)])
      (hash-update bp i
                   (lambda (inner)
                     (hash-update inner a
                                  (lambda (b) (cons (add1 (car b)) (cons f (cdr b))))
                                  (cons 0 '())))
                   (hash))))
  (pred-index (cons f (pred-index-all pi)) (add1 (pred-index-count pi)) new-by-pos))

;; predicate name -> pred-index
(define (index-add idx keys)
  (for/fold ([idx idx]) ([k keys])
    (hash-update idx (fact-name k)
                 (lambda (pi) (pred-index-add pi k))
                 empty-pred-index)))

;; index-add in place, for an index only its owner reads: ground-first's,
;; where rebuilding immutable tables per fact was half of grounding.
(define (index-add! idx keys)
  (for ([k (in-list keys)])
    (define pi (hash-ref! idx (fact-name k) (lambda () (pred-index '() 0 (make-hasheqv)))))
    (set-pred-index-all! pi (cons k (pred-index-all pi)))
    (set-pred-index-count! pi (add1 (pred-index-count pi)))
    (for ([a (in-list (fact-args k))] [i (in-naturals)])
      (hash-update! (hash-ref! (pred-index-by-pos pi) i make-hash) a
                    (lambda (b) (cons (add1 (car b)) (cons k (cdr b))))
                    (cons 0 '()))))
  idx)

(define (index-size idx name)
  (define pi (hash-ref idx name #f))
  (if pi (pred-index-count pi) 0))

;; The facts that could match `clause`: the smallest bucket over its
;; arguments already known, or every fact of the predicate if none are.
(define (candidates-for clause bindings idx)
  (define pi (hash-ref idx (fact-name clause) #f))
  (cond
    [(not pi) '()]
    [else
     (define best
       (for/fold ([best #f]) ([a (in-list (fact-args clause))] [i (in-naturals)])
         (define known? (or (not (symbol? a)) (hash-has-key? bindings a)))
         (cond
           [(not known?) best]
           [else
            (define v (if (symbol? a) (hash-ref bindings a) a))
            (define bucket (hash-ref (hash-ref (pred-index-by-pos pi) i (hash)) v '(0)))
            (if (or (not best) (< (car bucket) (car best))) bucket best)])))
     (if best (cdr best) (pred-index-all pi))]))

;; The smallest relation first (the delta on a tie), then at each step an
;; atom sharing a bound argument, fewest arguments still unbound first and
;; smaller relations breaking ties, so each step after the first is an
;; index lookup rather than a cross product. The delta atom's size is the
;; delta's.
(define (join-order body delta-pos full-idx delta-idx)
  (define (size ci)
    (- (index-size (if (= (cdr ci) delta-pos) delta-idx full-idx) (fact-name (car ci)))
       (if (= (cdr ci) delta-pos) 1/2 0)))
  (define (unbound ci bound)
    (define args (fact-args (car ci)))
    (define free (for/sum ([a (in-list args)])
                   (if (and (symbol? a) (not (hash-ref bound a #f))) 1 0)))
    (if (and (pair? args) (= free (length args))) (+ free 1000) free))
  (define (bind bound atom)
    (for/fold ([bound bound]) ([a (in-list (fact-args atom))] #:when (symbol? a))
      (hash-set bound a #t)))
  (define atoms (for/list ([c (in-list body)] [i (in-naturals)]) (cons c i)))
  (define start (argmin size atoms))
  (let loop ([order (list start)]
             [bound (bind (hasheq) (car start))]
             [rest (remq start atoms)])
    (cond
      [(null? rest) (reverse order)]
      [else
       (define next (argmin (lambda (ci) (+ (* (unbound ci bound) 1e9) (size ci))) rest))
       (loop (cons next order) (bind bound (car next)) (remq next rest))])))
