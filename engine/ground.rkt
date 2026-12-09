#lang racket/base

;; Ground first, part 1: the ground program. Grounds the magic-set program
;; without guards, numbers every ground atom, records each atom's
;; derivations, and finds what the goals reach and its strongly connected
;; components.
;;
;; Where every recursive rule reads at most one atom of its own cycle, the
;; magic-set program is ground without guards, only the ground facts the
;; goals reach are kept, and guards are built over that fixed graph one
;; strongly connected component at a time. A cycle is then reachability,
;;
;;   v_f = A_f ∨ ⋁_b (v_b ∧ L_bf)
;;
;; with A_f the derivations of f reading nothing in the cycle and L_bf
;; those through b, and is solved by Gaussian elimination rather than
;; rounds (Tarjan, JACM 1981): eliminating k gives each reader j
;;
;;   A_j ∨= A_k ∧ L_kj        L_ij ∨= L_ik ∧ L_kj  (i ≠ j)
;;
;; and drops self-loops, since the least solution of v = x ∨ (v ∧ l) is x.

(provide (all-defined-out))
(require racket/vector
         "program.rkt"
         "index.rkt"
         "gvector.rkt")

;; Whether each rule reads at most one atom of its head's predicate cycle,
;; magic atoms aside. Ground cycles lie within predicate cycles, so then
;; every ground derivation has at most one premise in its own component.
(define (linear-recursion? rules deterministic)
  (define (live? p) (not (hash-ref deterministic p #f)))
  (define edges (make-hasheq))
  (for* ([r (in-list rules)] [b (in-list (rule-body r))] #:when (live? (fact-name b)))
    (hash-update! edges (fact-name (rule-head r)) (lambda (s) (hash-set s (fact-name b) #t)) (hasheq)))
  (define (reaches? from to)
    (let walk ([todo (list from)] [seen (hasheq)])
      (cond
        [(null? todo) #f]
        [(eq? (car todo) to) #t]
        [(hash-ref seen (car todo) #f) (walk (cdr todo) seen)]
        [else (walk (append (hash-keys (hash-ref edges (car todo) (hasheq))) (cdr todo))
                    (hash-set seen (car todo) #t))])))
  (for/and ([r (in-list rules)])
    (define h (fact-name (rule-head r)))
    (<= (for/sum ([b (in-list (rule-body r))]
                  #:when (and (live? (fact-name b)) (reaches? (fact-name b) h)))
          1)
        1)))

;; Ground atoms are numbered once, as they are made, and everything after
;; the join works on the numbers: the derivation graph, reachability, the
;; components and the guards, in vectors or tables keyed by fixnums.
(struct ground (atoms ids by-object object-id! value-id! derivs))  ; derivs: id -> premise lists or #f

;; find-bindings-prob/at without guards, also returning the facts matched,
;; by body position. They are the index's own structs, so their ids are an
;; eq lookup away.
(define (ground-bindings body full-idx delta-idx delta-pos)
  (define n (length body))
  (for/fold ([worlds (list (cons (hash) (make-vector n #f)))])
            ([ci (in-list (join-order body delta-pos full-idx delta-idx))])
    (define clause (car ci))
    (define idx (if (= (cdr ci) delta-pos) delta-idx full-idx))
    (for*/list ([w worlds]
                [f (candidates-for clause (car w) idx)]
                [b (in-value (match-fact clause f (car w)))]
                #:when b)
      (define matched (vector-copy (cdr w)))
      (vector-set! matched (cdr ci) f)
      (cons b matched))))

;; Semi-naive over facts alone. A base fact is numbered when a join first
;; matches it, by its struct, so base facts the goals never reach are never
;; hashed. Equal facts get one number: a struct is looked up by value the
;; first time it is seen, and a new head or goal is checked against the base
;; facts of its predicate, through a table built only for predicates that
;; need one.
(define (ground-program base-keys rules)
  (define atoms (make-gvector))
  (define ids (make-hash))
  (define by-object (make-hasheq))
  (define derivs (make-gvector))
  (define base-by-name (make-hasheq))
  (for ([k (in-list base-keys)]) (hash-update! base-by-name (fact-name k) (lambda (l) (cons k l)) '()))
  (define base-tables (make-hasheq))
  ;; the base structs equal to f
  (define (equal-base f)
    (define objs (hash-ref base-by-name (fact-name f) '()))
    (if (null? objs) '()
        (hash-ref (hash-ref! base-tables (fact-name f)
                             (lambda ()
                               (for/fold ([t (hash)]) ([o (in-list objs)])
                                 (hash-update t o (lambda (l) (cons o l)) '()))))
                  f '())))
  (define (new-id! f)
    (define i (gvector-count atoms))
    (gvector-add! atoms f) (gvector-add! derivs #f) (hash-set! ids f i)
    i)
  ;; f's number, numbering it and every base struct equal to it if new
  (define (value-id! f)
    (or (hash-ref ids f #f)
        (let ([i (new-id! f)])
          (hash-set! by-object f i)
          (for ([o (in-list (equal-base f))]) (hash-set! by-object o i))
          i)))
  (define (object-id! f)
    (or (hash-ref by-object f #f)
        (let ([i (value-id! f)]) (hash-set! by-object f i) i)))
  (define full-idx (index-add! (make-hasheq) base-keys))
  (let loop ([delta base-keys])
    (define delta-idx (index-add! (make-hasheq) delta))
    (define fresh
      (for*/fold ([fresh '()]) ([r (in-list rules)]
                                [body (in-value (rule-body r))]
                                [(clause pos) (in-indexed body)]
                                #:when (hash-ref delta-idx (fact-name clause) #f)
                                [w (in-list (ground-bindings body full-idx delta-idx pos))])
        (define head (substitute (rule-head r) (car w)))
        (define known (hash-ref ids head #f))
        (define h (or known (value-id! head)))
        (define premises (for/list ([f (in-vector (cdr w))]) (object-id! f)))
        (define ds (or (gvector-ref derivs h) (let ([t (make-hash)]) (gvector-set! derivs h t) t)))
        (hash-set! ds premises #t)
        (if known fresh (cons head fresh))))
    (cond
      [(null? fresh) (ground atoms ids by-object object-id! value-id! derivs)]
      [else (index-add! full-idx fresh) (loop fresh)])))

(define (derivations-of g i) (gvector-ref (ground-derivs g) i))

(define (premise<? a b)
  (cond [(null? a) (pair? b)] [(null? b) #f]
        [(= (car a) (car b)) (premise<? (cdr a) (cdr b))]
        [else (< (car a) (car b))]))
;; A fact's derivations in a fixed order, so the order guards are combined
;; in, which sets the intermediate diagrams' sizes, does not follow a hash.
(define (in-derivations g i) (sort (hash-keys (derivations-of g i)) premise<?))

;; Ids the goals reach through premises, as a vector of booleans.
(define (ground-reachable g goal-ids)
  (define seen (make-vector (gvector-count (ground-atoms g)) #f))
  (let walk ([todo goal-ids])
    (unless (null? todo)
      (define i (car todo))
      (cond
        [(vector-ref seen i) (walk (cdr todo))]
        [else
         (vector-set! seen i #t)
         (define ds (derivations-of g i))
         (walk (if ds
                   (for*/fold ([todo (cdr todo)]) ([d (in-hash-keys ds)] [p (in-list d)]) (cons p todo))
                   (cdr todo)))])))
  seen)

;; Tarjan's algorithm over the given ids, through premises among them;
;; components premises first.
(define (ground-components g nodes)
  (define n (gvector-count (ground-atoms g)))
  (define node? (make-vector n #f))
  (for ([i (in-list nodes)]) (vector-set! node? i #t))
  (define index (make-vector n #f))
  (define low (make-vector n 0))
  (define on-stack (make-vector n #f))
  (define stack '())
  (define counter 0)
  (define out '())
  (define (visit f)
    (vector-set! index f counter) (vector-set! low f counter) (set! counter (add1 counter))
    (set! stack (cons f stack)) (vector-set! on-stack f #t)
    (for* ([d (in-hash-keys (or (derivations-of g f) #hash()))] [p (in-list d)] #:when (vector-ref node? p))
      (cond
        [(not (vector-ref index p)) (visit p) (vector-set! low f (min (vector-ref low f) (vector-ref low p)))]
        [(vector-ref on-stack p) (vector-set! low f (min (vector-ref low f) (vector-ref index p)))]))
    (when (= (vector-ref low f) (vector-ref index f))
      (let pop ([comp '()])
        (define top (car stack))
        (set! stack (cdr stack)) (vector-set! on-stack top #f)
        (if (= top f)
            (set! out (cons (cons top comp) out))
            (pop (cons top comp))))))
  (for ([f (in-list nodes)] #:unless (vector-ref index f)) (visit f))
  (reverse out))
