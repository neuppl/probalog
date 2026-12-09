#lang racket/base

;; The rounds-based strategy: semi-naive evaluation that builds guards as
;; it derives, repeating until no guard changes. Used where recursion is
;; not linear, and with #:ground-first? #f.

(provide (all-defined-out))
(require racket/list
         "program.rkt"
         "index.rkt"
         "timing.rkt"
         "../hash-set.rkt"
         "../guards.rkt")

;; Guards are read from `full`. Without `guards?`, every binding keeps
;; the guard true.
(define (find-bindings-prob/at body full full-idx delta-idx delta-pos [guards? #t])
  (for/fold ([worlds (list (cons (hash) (guard-true)))])
            ([ci (in-list (join-order body delta-pos full-idx delta-idx))])
    (define clause (car ci))
    (define idx (if (= (cdr ci) delta-pos) delta-idx full-idx))
    (for*/list ([w worlds]
                [f (candidates-for clause (car w) idx)]
                [b (in-value (match-fact clause f (car w)))]
                #:when b)
      (cons b (if guards? (guard-and (cdr w) (set-member? full f)) (cdr w))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Immediate consequence operator

;; Keys among `keys` whose guard changed; a pointer comparison each.
(define (changed-keys old new keys)
  (for/list ([k keys] #:unless (guard-equiv? (set-member? new k) (set-member? old k))) k))

;; One round. Returns the new set and the facts derived in it, the only
;; ones whose guard can have changed.
(define (immediate-semi full full-idx delta-keys rules [deterministic (hasheq)])
  (define delta-idx
    (time-it! add-index-time! (lambda () (index-add (hash) delta-keys))))
  (for/fold ([acc full] [derived '()]) ([r rules])
    (define body (rule-body r))
    (define guards? (not (hash-ref deterministic (fact-name (rule-head r)) #f)))
    ;; Each clause position in turn draws from the delta; a derivation
    ;; with two changed facts is built twice, and the second is free. A
    ;; position whose predicate has no delta derives nothing new.
    (define bindings
      (time-it! add-find-bindings-time!
                (lambda ()
                  (for*/list ([(clause pos) (in-indexed body)]
                              #:when (hash-ref delta-idx (fact-name clause) #f)
                              [w (find-bindings-prob/at body full full-idx delta-idx pos guards?)])
                    w))))
    (define fresh
      (time-it! add-guard-build-time!
                (lambda ()
                  (for/sym-set ([w bindings])
                    (values (substitute (rule-head r) (car w)) (cdr w))))))
    (values (time-it! add-set-union-time! (lambda () (set-union acc fresh)))
            (for/fold ([derived derived]) ([(k g) fresh]) (cons k derived)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Saturation

;; Semi-naive fixpoint: the delta is the keys whose guard changed, and
;; guards are read from the accumulated set rather than the delta.
;; Predicates in `deterministic` are derived with the guard true.
(define (saturate-semi base rules [deterministic (hasheq)])
  (define base-keys (for/list ([(k g) base]) k))
  (define indexed (make-hash))
  (for ([k base-keys]) (hash-set! indexed k #t))
  (let loop ([full base] [full-idx (index-add (hash) base-keys)] [delta base-keys])
    (define-values (next derived) (immediate-semi full full-idx delta rules deterministic))
    (define changed (changed-keys full next (remove-duplicates derived)))
    (cond
      [(null? changed) full]
      [else
       (define new-keys
         (for/list ([k changed] #:unless (hash-ref indexed k #f))
           (hash-set! indexed k #t)
           k))
       (loop next
             (time-it! add-index-time! (lambda () (index-add full-idx new-keys)))
             changed)])))
