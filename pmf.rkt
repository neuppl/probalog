#lang racket/base

;; Probability mass functions: what a query returns.
;;
;; Almost identical to Roulette's pmfs, copied to remove dependency on roulette.

(provide pmf pmf? pmf-hash pmf-support in-pmf for/pmf)

;; A pmf is callable: applying it to a value gives that value's
;; probability, and 0 for anything outside the support.
(struct pmf (hash)
  #:property prop:procedure
  (λ (self value) (hash-ref (pmf-hash self) value 0))
  ;; as racket/struct's constructor-style printer writes it, which is not
  ;; loaded for this alone: (pmf ...) where print is in expression mode,
  ;; #<pmf: ...> otherwise
  #:methods gen:custom-write
  [(define (write-proc self port mode)
     (define items
       (for/list ([(k v) (in-hash (pmf-hash self))]) (format "[~v ~a]" k v)))
     (if (eqv? mode 0)
         (write-string (format "(pmf~a)" (apply string-append (for/list ([i items]) (string-append " " i)))) port)
         (write-string (format "#<pmf:~a>" (apply string-append (for/list ([i items]) (string-append " " i)))) port)))])

(define (pmf-support p) (hash-keys (pmf-hash p)))

(define (in-pmf p) (in-hash (pmf-hash p)))

(define-syntax-rule (for/pmf (for-clause ...) body-or-break ... body)
  (pmf (for/hash (for-clause ...) body-or-break ... body)))
