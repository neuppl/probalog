#lang racket/base

;; Greedy eliminations of the ground program's interaction graph, for the
;; engine's variable orders: a vertex per needed atom other than magic ones
;; and a clique per derivation, over its head and premises.

(provide min-fill-preorder elimination-preorder)
(require racket/list
         "ground.rkt"
         "gvector.rkt")

;; Min-fill elimination of the interaction graph over `vertices`: the
;; order, and each vertex's parent in the elimination tree (#f at a root).
;; Work, counted in adjacency checks and edges added, past which min-fill
;; gives up: a dense graph's eliminations cost the square of its degrees.
(define min-fill-budget (or (let ([b (getenv "PROBALOG_MINFILL_BUDGET")]) (and b (string->number b))) 20000000))

;; #f where the budget runs out.
(define (min-fill g vertices key)
  (let/ec give-up
    (min-fill* g vertices (lambda () (give-up #f #f)) key)))

;; Greedy elimination: `key` 'fill takes the vertex adding the fewest fill
;; edges, 'degree the vertex with the fewest neighbours, which needs no
;; fill count.
(define (min-fill* g vertices out-of-work key)
  (define work 0)
  (define (charge! n)
    (set! work (+ work n))
    (when (> work min-fill-budget) (out-of-work)))
  (define adj (make-hasheqv))
  (for ([v (in-list vertices)]) (hash-set! adj v (make-hasheqv)))
  (define (link! a b)
    (unless (= a b)
      (charge! 1)
      (hash-set! (hash-ref adj a) b #t)
      (hash-set! (hash-ref adj b) a #t)))
  (for ([i (in-list vertices)] #:when (derivations-of g i))
    (for ([d (in-hash-keys (derivations-of g i))])
      (define c (cons i (filter (lambda (p) (hash-has-key? adj p)) d)))
      (for* ([a (in-list c)] [b (in-list c)]) (link! a b))))
  (define (fill v)
    (if (eq? key 'degree)
        (hash-count (hash-ref adj v))
        (fill-count v)))
  (define (fill-count v)
    (define ns (hash-keys (hash-ref adj v)))
    (charge! (* (length ns) (length ns)))
    (for*/sum ([a (in-list ns)] [b (in-list ns)] #:when (< a b))
      (if (hash-ref (hash-ref adj a) b #f) 0 1)))
  ;; lazy heap: stale entries are skipped
  (define heap (make-heap (lambda (x y) (or (< (car x) (car y))
                                            (and (= (car x) (car y)) (<= (cdr x) (cdr y)))))))
  (for ([v (in-list vertices)]) (heap-add! heap (cons (fill v) v)))
  (define done (make-hasheqv))
  (define order '())
  (define nbrs-at (make-hasheqv))
  (let loop ()
    (when (positive? (heap-count heap))
      (define top (heap-min heap))
      (heap-remove-min! heap)
      (define v (cdr top))
      (cond
        [(or (hash-ref done v #f) (not (= (car top) (fill v)))) (loop)]
        [else
         (define ns (hash-keys (hash-ref adj v)))
         (hash-set! nbrs-at v ns)
         (for* ([a (in-list ns)] [b (in-list ns)]) (link! a b))
         (for ([a (in-list ns)]) (hash-remove! (hash-ref adj a) v))
         (hash-remove! adj v)
         (hash-set! done v #t)
         (set! order (cons v order))
         (for ([a (in-list ns)]) (heap-add! heap (cons (fill a) a)))
         (loop)])))
  (define order* (reverse order))
  (define pos (for/hasheqv ([v (in-list order*)] [k (in-naturals)]) (values v k)))
  (define parent
    (for/hasheqv ([v (in-list order*)])
      (define ns (hash-ref nbrs-at v))
      (values v (and (pair? ns) (argmin (lambda (a) (hash-ref pos a)) ns)))))
  (values order* parent))

;; A pre-order of the min-fill elimination tree, latest-eliminated roots
;; first, or #f where min-fill's budget runs out.
(define (min-fill-preorder g vertices) (elimination-preorder g vertices 'fill))

;; The same for a greedy elimination by `key`, 'fill or 'degree.
(define (elimination-preorder g vertices key)
  (define-values (order parent) (min-fill g vertices key))
  (if order (preorder order parent) #f))

(define (preorder order parent)
  (define children (make-hasheqv))
  (for ([v (in-list (reverse order))])
    (define p (hash-ref parent v))
    (when p (hash-update! children p (lambda (l) (cons v l)) '())))
  (define roots (for/list ([v (in-list (reverse order))] #:unless (hash-ref parent v)) v))
  (let walk ([todo roots] [acc '()])
    (if (null? todo)
        (reverse acc)
        (walk (append (hash-ref children (car todo) '()) (cdr todo)) (cons (car todo) acc)))))
