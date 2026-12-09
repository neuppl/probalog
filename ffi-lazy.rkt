#lang racket/base

;; Foreign functions bound on first call, so a backend's library is loaded and
;; its types built only if that backend is used.
(require ffi/unsafe (for-syntax racket/base))
(provide define-lazy-definer memo-lib)

;; (define-lazy-definer define-x lib-thunk) makes (define-x name type [#:c-id c]).
(define-syntax-rule (define-lazy-definer definer lib)
  (define-syntax definer
    (syntax-rules ()
      [(_ name type #:c-id cid) (define-lazy lib name 'cid type)]
      [(_ name type) (define-lazy lib name 'name type)])))

(define-syntax-rule (define-lazy lib name csym type)
  (define name
    (lambda args
      (define l (lib))
      (unless l (error 'name "the library providing ~a was not loaded" csym))
      (set! name (get-ffi-obj csym l type))
      (apply name args))))

;; A thunk that opens the library once; #f if it isn't there.
(define (memo-lib open)
  (define l 'unopened)
  (lambda ()
    (when (eq? l 'unopened) (set! l (open)))
    l))
