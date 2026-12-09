#lang racket/base

;; Inference over guards: a fact's probability given the evidence so far,
;; and observations, which conjoin into the evidence.

(provide (all-defined-out))
(require "run.rkt"
         "../guards.rkt"
         "../pmf.rkt")

;; Roulette cannot see into a BDD, so its `query`/`observe!` are bypassed
;; and the same semantics computed directly: conditioning conjoins
;; evidence, a marginal is P(fact and evidence) / P(evidence).

(define evidence (box (guard-true)))
(define (current-evidence) (unbox evidence))

;; Guards do not survive a reset of the manager, so neither can the
;; evidence built out of them.
(add-reset-hook! (lambda () (set-box! evidence (guard-true))))

;; Whether a guard can hold in some world satisfying the evidence.
(define (satisfiable? g) (not (guard-false? g)))

;; A pmf over #t/#f for a guard, conditioned on the evidence so far, or
;; #f when no world satisfies the evidence at all -- matching what
;; Roulette's `query` returns in that case.
;;
;; An outcome is dropped only when it is impossible, which is what
;; leaves a certain answer as a single-outcome pmf for
;; `query-result->string` to print as #t or #f. An outcome that is
;; merely too unlikely for a double to distinguish from 0 is kept.
(define (guard->pmf g)
  (define ev (current-evidence))
  (define yes (guard-and g ev))
  (define no (guard-and (guard-not g) ev))
  (cond
    [(not (satisfiable? ev)) #f]
    [(not (satisfiable? no)) (for/pmf ([v (in-list '(#t))] [pr (in-list '(1))])
                               (values v pr))]
    [(not (satisfiable? yes)) (for/pmf ([v (in-list '(#f))] [pr (in-list '(1))])
                                (values v pr))]
    [else
     (define p (/ (guard-prob yes) (guard-prob ev)))
     (for/pmf ([value (in-list (list #t #f))]
               [prob (in-list (list p (- 1 p)))])
       (values value prob))]))

;; Condition all later queries on `g` holding.
(define (add-evidence! g)
  (set-box! evidence (guard-and (current-evidence) g)))

(define (query-fact result f #:where [where #f])
  (define pmf (guard->pmf (result-guard 'query-fact where result f)))
  (unless pmf
    (probalog-error
     'query-fact where
     (string-append
      "no possible world remains, so ~a has no probability\n"
      "  the observations made so far cannot all hold at once")
     f))
  pmf)

(define (query-result->string pmf)
  (define outcomes (for/list ([(value prob) (in-pmf pmf)]) value))
  (if (= (length outcomes) 1)
      (format "~a" (car outcomes))
      (format "~a" pmf)))

;; Whether `guard` can still take the given value in some world that
;; satisfies every observation made so far.
(define (possible? guard value)
  (define ev (current-evidence))
  (and (satisfiable? ev)
       (satisfiable? (guard-and (if value guard (guard-not guard)) ev))))

;; Conditioning on something impossible divides by zero, and every
;; later query would silently report nothing rather than fail. So an
;; observation is checked before it is made, while it can still be
;; blamed on the statement that caused it.
(define (check-observable! who where guard value what)
  (unless (possible? guard value)
    (probalog-error
     who where
     (string-append
      "cannot observe ~a: it has probability 0\n"
      "  given the base facts, the rules, and any earlier observations,\n"
      "  there is no possible world in which this holds")
     what)))

;; Condition on the fact being present (or absent); all later queries
;; see the posterior.
(define (observe-fact result f #:where [where #f])
  (define guard (result-guard 'observe-fact where result f))
  (check-observable! 'observe-fact where guard #t f)
  (add-evidence! guard))

(define (observe-not-fact result f #:where [where #f])
  (define guard (result-guard 'observe-not-fact where result f))
  (check-observable! 'observe-not-fact where guard #f
                     (format "the absence of ~a" f))
  (add-evidence! (guard-not guard)))

;; Lower-level: condition on an arbitrary guard formula, e.g. a
;; disjunction of several facts being present.
(define (observe-guard g #:where [where #f])
  (check-observable! 'observe-guard where g #t "this formula")
  (add-evidence! g))
