#lang racket/base

;; The entry point: run-datalog picks a strategy (rounds, or ground first
;; where recursion is linear) after relevance and magic sets, and
;; result-guard reads a fact's guard, refusing one that was not computed.

(provide (all-defined-out))
(require "program.rkt"
         "order.rkt"
         "rounds.rkt"
         "magic.rkt"
         "ground.rkt"
         "ground-first.rkt"
         "../hash-set.rkt"
         "../guards.rkt")

;; Results computed for particular goals, mapped to a predicate saying
;; which facts they cover, so a query outside them is an error rather
;; than a wrong #f.
(define pruned-results (make-weak-hasheq))

;; With #:goals, only what those facts can depend on is derived: first by
;; predicate, then, with #:magic?, by the constants the goals mention. A
;; pruned base fact is an independent variable no kept guard mentions, so
;; every goal's probability is unchanged. Where the recursion is linear,
;; the magic-set program is ground first (#:ground-first? #f turns it off).
(define (run-datalog base-fact-probs rules #:goals [goals #f] #:magic? [magic? #t]
                     #:ground-first? [ground-first? #t])
  (cond
    [(not goals) (saturate-semi (make-base-set base-fact-probs) rules)]
    [else
     (define keep (relevant-predicates goals rules))
     (define (kept? f) (hash-ref keep (fact-name f) #f))
     (define base (filter (lambda (fp) (kept? (car fp))) base-fact-probs))
     (define kept-rules (filter (lambda (r) (kept? (rule-head r))) rules))
     (cond
       [magic?
        (define-values (magic-rules seeds called) (magic-rewrite goals kept-rules))
        (define deterministic
          (for*/hasheq ([(p ads) (in-hash called)] [ad (in-list ads)])
            (values (magic-name p ad) #t)))
        (define-values (result covered?)
          (cond
            [(and ground-first? (linear-recursion? magic-rules deterministic))
             (run-ground-first base seeds magic-rules deterministic called kept? goals)]
            [else
             (define result
               ;; seeds are certain, so they take no variable, and are kept
               ;; out of the ordering, where their constants would reorder
               ;; the rest
               (saturate-semi (set-union (make-base-set base) (make-base-set seeds))
                              magic-rules deterministic))
             (values result
                     (lambda (f)
                       (and (kept? f)
                            (let ([ads (hash-ref called (fact-name f) #f)])
                              (or (not ads)
                                  (for/or ([ad (in-list ads)]
                                           #:when (= (length ad) (length (fact-args f))))
                                    (guard-true? (set-member? result (magic-atom f ad)))))))))]))
        (hash-set! pruned-results result covered?)
        result]
       [else
        (define result (saturate-semi (make-base-set base) kept-rules))
        (hash-set! pruned-results result kept?)
        result])]))

;; The guard of `f` in `result`.
(define (result-guard who where result f)
  (define covered? (hash-ref pruned-results result #f))
  (when (and covered? (not (covered? f)))
    (probalog-error
     who where
     (string-append
      "~a was not computed\n"
      "  only facts the module's queries and observations depend on are derived")
     f))
  (set-member? result f))

;; Reports a runtime failure the way the parser reports a syntax one:
;; prefixed with the source location of the statement responsible.
;; `where` is that location, already formatted, and is #f when these
;; are called directly from Racket rather than from a statement.
(define (probalog-error who where fmt . args)
  (raise (make-exn:fail (format "~a: ~a" (or where who) (apply format fmt args))
                        (current-continuation-marks))))
