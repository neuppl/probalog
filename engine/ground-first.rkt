#lang racket/base

;; Ground first, part 3: putting it together. compile-guards builds
;; guards component by component in dependency order, and run-ground-first
;; runs the whole pipeline for the magic-set program.

(provide (all-defined-out))
(require racket/promise
         "program.rkt"
         "order.rkt"
         "magic.rkt"
         "ground.rkt"
         "eliminate.rkt"
         "../hash-set.rkt"
         "../guards.rkt"
         "gvector.rkt"
         "minfill.rkt")

;; Guards for the ids in `nodes`, component by component, in a vector by
;; id (#f where none was built). Magic facts hold with the guard true, as
;; in saturate-semi, so no guard waits on them and the components are over
;; the other derived atoms alone.
(define (compile-guards g nodes base-guards deterministic? goal-ids)
  (define n (gvector-count (ground-atoms g)))
  (define guards (make-vector n #f))
  (define (base-guard i) (or (vector-ref base-guards i) (guard-false)))
  (define (guard-of i) (or (vector-ref guards i) (base-guard i)))
  (for ([i (in-list nodes)] #:when (deterministic? i)) (vector-set! guards i (guard-true)))
  (define derived
    (filter (lambda (i) (and (derivations-of g i) (not (deterministic? i)))) nodes))
  (define comps (ground-components g derived))
  (define comp-of (make-vector n #f))
  (for* ([(c k) (in-indexed comps)] [i (in-list c)]) (vector-set! comp-of i k))
  (define read-outside (make-vector n #f))
  (for ([i (in-list goal-ids)]) (vector-set! read-outside i #t))
  (for* ([i (in-list derived)] [d (in-hash-keys (derivations-of g i))] [p (in-list d)]
         #:unless (eqv? (vector-ref comp-of p) (vector-ref comp-of i)))
    (vector-set! read-outside p #t))
  (for ([comp (in-list comps)])
    (cond
      [(and (null? (cdr comp))
            (not (for*/or ([d (in-hash-keys (derivations-of g (car comp)))] [p (in-list d)])
                   (= p (car comp)))))
       (define i (car comp))
       (vector-set! guards i
                    (for/fold ([v (base-guard i)]) ([d (in-list (in-derivations g i))])
                      (guard-or v (conj-of guard-of d))))]
      [else
       (define k (vector-ref comp-of (car comp)))
       (solve-eliminate g comp (lambda (p) (eqv? (vector-ref comp-of p) k))
                        guards base-guard guard-of (lambda (i) (vector-ref read-outside i)))]))
  guards)

;; The base facts in the order their variables are made, by PROBALOG_ORDER:
;;   minfill  (the default) a pre-order of the interaction graph's min-fill
;;            elimination tree (engine/minfill.rkt); where
;;            min-fill runs out of its budget, the same for minimum degree,
;;            and `cm` where that runs out too
;;   mindeg   the minimum-degree elimination tree alone
;;   bfs      breadth-first from the goals through derivations (bfs-rev:
;;            the same reversed)
;;   minfill-cm  min-fill, falling straight back to `cm` (the old default)
;;   cm       breadth-first over shared constants (order-base-facts)
;;   decl     as declared
;;   dfs      depth-first from the goals through derivations, a fact at
;;            its first visit
(define (initial-order kind g needed goal-ids base needed-id deterministic?)
  (define (by-rank rank)
    (sort base < #:key (lambda (fp) (hash-ref rank (needed-id fp) +inf.0)) #:cache-keys? #t))
  (case kind
    [("cm") (order-base-facts base)]
    [("decl") base]
    [("bfs" "bfs-rev")
     ;; layers from the goals through derivations: on reachability, edges by
     ;; their distance from the source, a front sweeping the graph
     (define rank (make-hasheqv))
     (define seen (make-hasheqv))
     (let layer ([front goal-ids])
       (unless (null? front)
         (define next
           (for*/fold ([next '()]) ([i (in-list front)] #:unless (hash-ref seen i #f))
             (hash-set! seen i #t)
             (unless (hash-ref rank i #f) (hash-set! rank i (hash-count rank)))
             (if (derivations-of g i)
                 (append (apply append (in-derivations g i)) next)
                 next)))
         (layer (reverse next))))
     (define r (by-rank rank))
     (if (equal? kind "bfs-rev") (reverse r) r)]
    [("dfs")
     (define rank (make-hasheqv))
     (define seen (make-hasheqv))
     (let walk ([todo goal-ids])
       (unless (null? todo)
         (define i (car todo))
         (cond
           [(hash-ref seen i #f) (walk (cdr todo))]
           [else
            (hash-set! seen i #t)
            (unless (hash-ref rank i #f) (hash-set! rank i (hash-count rank)))
            (walk (append (if (derivations-of g i) (apply append (in-derivations g i)) '())
                          (cdr todo)))])))
     (by-rank rank)]
    [("minfill" "mindeg" "minfill-cm")
     (define vertices (filter (lambda (i) (not (deterministic? i))) needed))
     (define rank (make-hasheqv))
     ;; min-fill, else minimum degree (no fill counts), else cm, each where
     ;; the one before runs out of its budget; minfill-cm skips min-degree
     (define pre
       (case kind
         [("mindeg") (elimination-preorder g vertices 'degree)]
         [("minfill-cm") (min-fill-preorder g vertices)]
         [else (or (min-fill-preorder g vertices) (elimination-preorder g vertices 'degree))]))
     (cond
       [pre (for ([i (in-list pre)]) (hash-set! rank i (hash-count rank)))
            (by-rank rank)]
       [else (order-base-facts base)])]
    [else (error 'ground-setup "unknown PROBALOG_ORDER: ~a" kind)]))

;; The ground program, the ids the goals need, and a variable per needed
;; base fact, in the engine's order. Returns the ground program, the goals'
;; ids, the needed ids, the base guards and whether an id is deterministic.
(define (ground-setup base seeds magic-rules deterministic goals [order #f])
  (define-values (g goal-ids needed deterministic? make-base-guards)
    (ground-only base seeds magic-rules deterministic goals))
  (values g goal-ids needed (make-base-guards (or order (getenv "PROBALOG_ORDER") "minfill"))
          deterministic?))

;; Grounding, which no order or backend changes, and a procedure making the
;; base guards under an order, for a fresh manager.
(define (ground-only base seeds magic-rules deterministic goals)
  (define g (ground-program (map car (append seeds base)) magic-rules))
  (define (atom i) (gvector-ref (ground-atoms g) i))
  ;; seeds are what coverage looks up; a goal no join reached may still be a
  ;; base fact
  (for ([s (in-list seeds)]) ((ground-object-id! g) (car s)))
  (define goal-ids (map (ground-value-id! g) goals))
  (define (base-id fp) (hash-ref (ground-by-object g) (car fp) #f))
  (define needed? (ground-reachable g goal-ids))
  (define needed (for/list ([(x i) (in-indexed needed?)] #:when x) i))
  (define (deterministic? i) (hash-ref deterministic (fact-name (atom i)) #f))
  (define (needed-id fp) (let ([i (base-id fp)]) (and i (vector-ref needed? i) i)))
  (define (make-base-guards order)
    ;; the same fact declared twice is two independent events
    (define base-guards (make-vector (gvector-count (ground-atoms g)) #f))
    (define atom-guards (make-hasheqv))     ; id -> its variables' guards
    (for ([fp (in-list (initial-order order g needed goal-ids (filter needed-id base) needed-id
                                      deterministic?))])
      (define i (needed-id fp))
      (hash-update! atom-guards i (lambda (l) (cons (guard-var (cdr fp)) l)) '()))
    (for ([(i gs) (in-hash atom-guards)])
      (vector-set! base-guards i (for/fold ([v (guard-false)]) ([x (in-list (reverse gs))]) (guard-or v x))))
    (for ([s (in-list seeds)])
      (define i (needed-id s))
      (when i (vector-set! base-guards i (guard-true))))
    base-guards)
  (values g goal-ids needed deterministic? make-base-guards))

;; PROBALOG_RACE: configurations `order/reordering`, comma-separated, e.g.
;; `minfill/none,cm/none,minfill/sift`. Each attempt starts a fresh manager
;; and runs until its slice runs out, checked between guard operations;
;; after a round every slice doubles, and the first to finish wins. The
;; slices start at 0.1s, so a race costs at most about three times its
;; winner, and nothing where the first configuration finishes in its slice.
;; Each attempt resets the manager, so a race runs only where the manager
;; holds no guard yet, as at a module's one run-datalog.
(define race-first-slice 100.0)

(struct race-out ())

(define (race configs compile)
  (let round ([slice race-first-slice] [first? #t])
    (or (for/or ([c (in-list configs)] [k (in-naturals)])
          (define deadline (+ (current-inexact-monotonic-milliseconds) slice))
          (unless (and first? (= k 0) (equal? (cdr c) "none"))
            (set-reorder! (cdr c))
            (reset-guards!))
          (set-op-hook! (lambda ()
                          (when (> (current-inexact-monotonic-milliseconds) deadline)
                            (raise (race-out)))))
          ;; CUDD also stops inside an operation, which can run for seconds
          (set-backend-deadline! slice)
          (dynamic-wind
           void
           (lambda ()
             (with-handlers ([race-out? (lambda (_) #f)]
                             [guard-timeout? (lambda (_) #f)])
               (compile (car c))))
           (lambda () (set-op-hook! #f) (set-backend-deadline! #f))))
        (round (* 2 slice) #f))))

(define (race-configs)
  (define spec (getenv "PROBALOG_RACE"))
  (and spec (not (equal? spec ""))
       (for/list ([part (in-list (regexp-split #rx"," spec))])
         (define o+r (regexp-split #rx"/" part))
         (cons (car o+r) (if (pair? (cdr o+r)) (cadr o+r) "none")))))

;; The magic-set program evaluated ground first. Returns the result and
;; the predicate saying which facts it covers: those it holds, and those
;; demanded with no derivation, which are false in every world.
(define (run-ground-first base seeds magic-rules deterministic called kept? goals)
  (define-values (g goal-ids needed deterministic? make-base-guards)
    (ground-only base seeds magic-rules deterministic goals))
  (define ids (ground-ids g))
  (define (atom i) (gvector-ref (ground-atoms g) i))
  (define configs (race-configs))
  (define-values (base-guards guards)
    (cond
      ;; a race resets the manager, so only one that holds no guard yet
      [(and configs (pair? (cdr configs))
            (zero? (cdr (assq 'variables (guard-stats)))))
       (apply values
              (race configs
                    (lambda (order)
                      (define bg (make-base-guards order))
                      (list bg (compile-guards g needed bg deterministic? goal-ids)))))]
      [else
       (define bg (make-base-guards (if configs (caar configs) (or (getenv "PROBALOG_ORDER") "minfill"))))
       (values bg (compile-guards g needed bg deterministic? goal-ids))]))
  ;; a cycle's facts that nothing outside it reads may have no guard; the
  ;; result drops facts whose guard is false, so what was computed is kept
  ;; apart
  (define computed? (make-vector (gvector-count (ground-atoms g)) #f))
  (for ([i (in-list needed)] #:when (or (vector-ref guards i) (not (derivations-of g i))))
    (vector-set! computed? i #t))
  (define result
    (for/sym-set ([i (in-list needed)] #:when (vector-ref computed? i))
      (values (atom i) (or (vector-ref guards i) (vector-ref base-guards i) (guard-false)))))
  ;; only a query outside the result needs it
  (define base-facts (delay (for/hash ([fp (in-list base)]) (values (car fp) #t))))
  (define (covered? f)
    (and (kept? f)
         (or (let ([i (hash-ref ids f #f)]) (and i (vector-ref computed? i)))
             (and (not (hash-ref (force base-facts) f #f))
                  (not (let ([i (hash-ref ids f #f)]) (and i (derivations-of g i))))
                  (let ([ads (hash-ref called (fact-name f) #f)])
                    (or (not ads)
                        (for/or ([ad (in-list ads)]
                                 #:when (= (length ad) (length (fact-args f))))
                          (hash-has-key? ids (magic-atom f ad)))))))))
  (values result covered?))
