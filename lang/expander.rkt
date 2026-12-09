#lang racket/base
(require (for-syntax racket/base racket/path)
         racket/fasl
         probalog/core)

(provide (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [probalog-module-begin #%module-begin])
         (all-from-out probalog/core)
         #%probalog-fact-entry
         #%probalog-fact-table
         #%probalog-rule-entry
         #%probalog-query-entry
         #%probalog-observe-entry
         #%probalog-scaffold)

;; #%module-begin for the probalog language. Facts and rules are
;; collected first (the database must be fully built before anything
;; can be queried or observed). Queries and observations are then
;; emitted in their original source order relative to each other, so
;; queries before the first observation report priors and queries
;; after report posteriors conditioned on all preceding observations.
;;
;; Scaffolds are dead code, produced by the parser, that gives
;; variables and predicate names real binding structure so that Check
;; Syntax can draw arrows between their occurrences: one per rule for
;; its variables, and one for the file's predicate names. They are
;; emitted alongside the statements but never run.
(define-syntax (probalog-module-begin stx)
  (syntax-case stx ()
    [(_ . _)
     (let ()
      ;; The database is bound with the module body's own lexical
      ;; context rather than this macro's, so that `probalog-result`
      ;; typed in the interactions area — or reached by a REPL
      ;; statement, which the parser produces with no context of its
      ;; own — refers to it. A macro-introduced binding would be
      ;; invisible to both.
      (define result-id (datum->syntax stx 'probalog-result))
      ;; First pass: collect facts and rules.
      (define forms (cdr (syntax->list stx)))
      ;; Forms are told apart by their head alone: matching each fact against
      ;; patterns is most of the expansion of a large file.
      (define stmt-forms
        (filter (lambda (f) (memq (head-of f) '(#%probalog-query-entry #%probalog-observe-entry)))
                forms))
      (define table #f)   ; the parser's facts, in fasl form
      (define-values (fact-forms rule-forms scaffolds)
        (for/fold ([facts '()] [rules '()] [scaffolds '()])
                  ([f (in-list forms)])
          (case (head-of f)
            [(#%probalog-fact-entry) (values (cons (fact-row f) facts) rules scaffolds)]
            [(#%probalog-fact-table) (set! table (cadr (syntax-e f))) (values facts rules scaffolds)]
            [(#%probalog-rule-entry)
             (syntax-case f ()
               [(_ rule-expr scaffold-expr)
                (values facts (cons #'rule-expr rules) (cons #'scaffold-expr scaffolds))]
               [(_ rule-expr) (values facts (cons #'rule-expr rules) scaffolds)])]
            [(#%probalog-scaffold)
             (syntax-case f ()
               [(_ scaffold-expr) (values facts rules (cons #'scaffold-expr scaffolds))])]
            [else (values facts rules scaffolds)])))
      ;; Second pass: build the ordered sequence of query/observe
      ;; statements, preserving source order.
      (define ordered-stmts
        (for/list ([f (in-list stmt-forms)])
          (with-syntax ([probalog-result result-id]
                        ;; So a failure at run time — an impossible
                        ;; observation, say — names the statement that
                        ;; caused it, the way a parse error does.
                        [where (where-string f)])
            (syntax-case f ()
              [(_ query-expr)
               (syntax/loc f
                 (printf "~a: ~a\n" query-expr
                         (query-result->string
                          (query-fact probalog-result query-expr #:where where))))]
              [(_ fact-expr negated?)
               (if (syntax-e #'negated?)
                   (syntax/loc f (observe-not-fact probalog-result fact-expr #:where where))
                   (syntax/loc f (observe-fact probalog-result fact-expr #:where where)))]))))
      ;; The atoms the statements ask about. A module with none is only
      ;; queried from the REPL, so everything is derived.
      (define goal-forms
        (for/list ([f (in-list stmt-forms)])
          (syntax-case f () [(_ e . _) #'e])))
      (with-syntax ([goals (if (null? goal-forms) #'#f #`(list #,@goal-forms))]
                    [table (or table #'#"")]
                    [fact-rows (list->vector (reverse fact-forms))]
                     [(rule-e ...)  (reverse rule-forms)]
                     [(scaffold-e ...) (reverse scaffolds)]
                     [(stmt-e ...)  ordered-stmts]
                     [probalog-result result-id])
        #'(#%plain-module-begin
           scaffold-e ...
           (define probalog-result
             (run-datalog (append (table->facts table) (rows->facts 'fact-rows)) (list rule-e ...) #:goals goals))
           (provide probalog-result)
           stmt-e ...)))]))

;; Facts are ground, so each is embedded as a datum, (name prob arg ...),
;; rather than as code: one quoted vector costs the expander and compiler
;; next to nothing, where a call per fact costs seconds at 30K facts.
(define-for-syntax (fact-row entry)
  (define d (syntax->datum entry))
  (define-values (fact-d prob) (values (cadr d) (caddr d)))
  (list* (cadr (cadr fact-d)) prob (cdr (caddr fact-d))))

(define-for-syntax (head-of f)
  (define l (syntax-e f))
  (and (pair? l) (identifier? (car l)) (syntax-e (car l))))

(define (table->facts bs)
  (if (zero? (bytes-length bs)) '() (rows->facts (fasl->s-exp bs))))

(define (rows->facts rows)
  (for/list ([r (in-vector rows)])
    (cons (fact (car r) (cddr r)) (cadr r))))

;; "file.rkt:5:0" for a statement, or #f if it has no location (as
;; when it came from the interactions prompt).
(define-for-syntax (where-string stx)
  (define src (syntax-source stx))
  (define line (syntax-line stx))
  (and src line
       (format "~a:~a:~a"
               (if (path? src) (file-name-from-path src) src)
               line
               (syntax-column stx))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Interactive use

;; At the REPL the parser's output arrives one statement at a time,
;; with no #%module-begin to rewrite it, so the marker forms are bound
;; as macros too. They query and observe against the `probalog-result`
;; of the module being interacted with; `datum->syntax` on the use
;; site is what lets that reference resolve to the module's binding
;; rather than to anything in this module.
;; A query at the prompt displays its result the same way one in a
;; module body does — a concrete outcome as itself, anything else as a
;; distribution — rather than letting the printer show the underlying
;; pmf structure. The fact isn't echoed back, since the user just
;; typed it.
(define-syntax (#%probalog-query-entry stx)
  (syntax-case stx ()
    [(_ query-expr)
     (with-syntax ([result (datum->syntax stx 'probalog-result)])
       (syntax/loc stx
         (displayln (query-result->string (query-fact result query-expr)))))]))

(define-syntax (#%probalog-observe-entry stx)
  (syntax-case stx ()
    [(_ fact-expr negated?)
     (with-syntax ([result (datum->syntax stx 'probalog-result)])
       (if (syntax-e #'negated?)
           (syntax/loc stx (observe-not-fact result fact-expr))
           (syntax/loc stx (observe-fact result fact-expr))))]))

;; Facts and rules can't be added interactively: the database is
;; saturated once, when the module is run, and every query is answered
;; against that fixed result.
(define-syntax (#%probalog-fact-entry stx)
  (raise-syntax-error #f "facts can only be declared in a module body" stx))

(define-syntax (#%probalog-fact-table stx)
  (raise-syntax-error #f "facts can only be declared in a module body" stx))

(define-syntax (#%probalog-rule-entry stx)
  (raise-syntax-error #f "rules can only be declared in a module body" stx))

;; Only meaningful in a module body, where Check Syntax can annotate
;; it; harmless if one reaches the prompt.
(define-syntax (#%probalog-scaffold stx) #'(void))
