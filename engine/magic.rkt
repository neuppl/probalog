#lang racket/base

;; Relevance: the predicates the goals depend on, and the magic-set
;; rewrite that restricts derivation to tuples the goals can reach.

(provide (all-defined-out))
(require racket/match
         "program.rkt")

;; Predicates the goals can depend on: their own, and those in the body
;; of any rule for one, transitively. Keyed by name alone, so a name used
;; at two arities keeps both.
(define (relevant-predicates goals rules)
  (define keep (make-hasheq))
  (let loop ([todo (map fact-name goals)])
    (unless (null? todo)
      (define p (car todo))
      (cond
        [(hash-ref keep p #f) (loop (cdr todo))]
        [else
         (hash-set! keep p #t)
         (loop (append (for*/list ([r (in-list rules)]
                                   #:when (eq? (fact-name (rule-head r)) p)
                                   [b (in-list (rule-body r))])
                         (fact-name b))
                       (cdr todo)))])))
  keep)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Magic sets
;;
;; Each rule is copied once per binding pattern (adornment) its head is
;; called with, guarded by a magic atom holding the bound arguments, and
;; magic rules pass bindings left to right into the body's derived atoms.
;; Every copy still derives into the original predicate, so a tuple the
;; magic atoms cover gets every derivation it has in the full program.
;;
;; Magic predicates are deterministic: their tuples are relevant in some
;; world, so they hold in all of them. That over-approximates each
;; world's relevant set, while the real body atoms keep their guards, so
;; every covered tuple's guard is exact.

;; An adornment is a list of booleans: #t where the argument is bound.
(define (adornment atom bound)
  (for/list ([a (fact-args atom)])
    (or (not (symbol? a)) (hash-ref bound a #f))))

(define (magic-name p ad)
  (string->symbol
   (format "magic:~a:~a" p (list->string (for/list ([b ad]) (if b #\b #\f))))))

(define (magic-atom atom ad)
  (fact (magic-name (fact-name atom) ad)
        (for/list ([a (fact-args atom)] [b ad] #:when b) a)))

(define (bind-vars bound atom)
  (for/fold ([bound bound]) ([a (fact-args atom)] #:when (symbol? a))
    (hash-set bound a #t)))

;; Returns the rewritten rules, the magic seeds as base facts, and a hash
;; from each derived predicate to the adornments it was called with.
(define (magic-rewrite goals rules)
  (define derived (for/hasheq ([r (in-list rules)]) (values (fact-name (rule-head r)) #t)))
  (define (derived? a) (hash-ref derived (fact-name a) #f))
  (define called (make-hasheq))
  (define todo '())
  (define (call! atom ad)
    (define ads (hash-ref called (fact-name atom) '()))
    (unless (member ad ads)
      (hash-set! called (fact-name atom) (cons ad ads))
      (set! todo (cons (cons (fact-name atom) ad) todo))))
  (define seeds
    (for/list ([g (in-list goals)] #:when (derived? g))
      (define ad (adornment g (hash)))
      (call! g ad)
      (cons (magic-atom g ad) 1)))
  (define out '())
  (let loop ()
    (unless (null? todo)
      (match-define (cons p ad) (car todo))
      (set! todo (cdr todo))
      (for ([r (in-list rules)]
            #:when (and (eq? (fact-name (rule-head r)) p)
                        (= (length (fact-args (rule-head r))) (length ad))))
        (define head (rule-head r))
        (define m (magic-atom head ad))
        (for/fold ([bound (for/fold ([bound (hash)])
                                    ([a (fact-args head)] [b ad] #:when (and b (symbol? a)))
                            (hash-set bound a #t))]
                   [prefix '()])
                  ([atom (in-list (rule-body r))])
          (when (derived? atom)
            (define ad* (adornment atom bound))
            (call! atom ad*)
            (define mh (magic-atom atom ad*))
            (unless (and (null? prefix) (equal? mh m))
              (set! out (cons (rule mh (cons m (reverse prefix))) out))))
          (values (bind-vars bound atom) (cons atom prefix)))
        (set! out (cons (rule head (cons m (rule-body r))) out)))
      (loop)))
  (values (reverse out) seeds called))
