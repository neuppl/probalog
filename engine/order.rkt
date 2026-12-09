#lang racket/base

;; The BDD variable order: base facts sharing a constant are placed next to
;; each other (Cuthill-McKee over constants).

(provide (all-defined-out))
(require "program.rkt"
         "../hash-set.rkt"
         "../guards.rkt")

;; Put base facts sharing a constant next to each other: this is the BDD
;; variable order, and facts that can meet in a derivation are the ones
;; that want to be adjacent. Breadth-first over constants (Cuthill-McKee),
;; so it is invariant under renaming the data.
(define (order-base-facts base-fact-probs)
  ;; constants that share a fact are adjacent
  (define adj (make-hash))
  (for ([fp base-fact-probs])
    (define as (fact-args (car fp)))
    (for ([a as])
      (unless (hash-has-key? adj a) (hash-set! adj a (make-hash))))
    (for* ([a as] [b as] #:unless (equal? a b))
      (hash-set! (hash-ref adj a) b #t)))
  ;; breadth-first visit order, restarting for each component
  (define idx (make-hash))
  (define counter 0)
  (define (visit! c)
    (unless (hash-has-key? idx c)
      (hash-set! idx c counter)
      (set! counter (add1 counter))))
  (for* ([fp base-fact-probs] [start (fact-args (car fp))])
    (unless (hash-has-key? idx start)
      (visit! start)
      ;; a queue as a front list and a reversed back list
      (let loop ([front (list start)] [back '()])
        (cond
          [(pair? front)
           (define new-back
             (for/fold ([acc back]) ([(nb _) (in-hash (hash-ref adj (car front)))])
               (cond
                 [(hash-has-key? idx nb) acc]
                 [else (visit! nb) (cons nb acc)])))
           (loop (cdr front) new-back)]
          [(pair? back) (loop (reverse back) '())]))))
  ;; a fact sits at its earliest-visited argument; nullary facts, which
  ;; share a constant with nothing, keep their declared order in front
  (define (rank fp)
    (for/fold ([m -1]) ([a (fact-args (car fp))])
      (define i (hash-ref idx a 0))
      (if (or (= m -1) (< i m)) i m)))
  ;; `sort` is stable, so declaration order breaks ties
  (sort base-fact-probs < #:key rank))

;; base-fact-probs : list of (cons fact probability). The only place a
;; base fact's guard is made, hence the only place the variable order is
;; decided.
(define (make-base-set base-fact-probs)
  (for/sym-set ([fp (order-base-facts base-fact-probs)])
    (values (car fp) (guard-var (cdr fp)))))
