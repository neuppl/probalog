#lang racket/base

;; The growable vectors and the binary heap the engine needs, in place of
;; data/gvector and data/heap: loading those, with the contract system
;; they bring, was about a third of the engine's startup.
(provide make-gvector gvector-add! gvector-ref gvector-set! gvector-count
         make-heap heap-add! heap-min heap-remove-min! heap-count)

(struct gvector ([items #:mutable] [count #:mutable]))

(define (make-gvector) (gvector (make-vector 16 #f) 0))

(define (gvector-add! g v)
  (define n (gvector-count g))
  (when (= n (vector-length (gvector-items g)))
    (define bigger (make-vector (* 2 n) #f))
    (vector-copy! bigger 0 (gvector-items g))
    (set-gvector-items! g bigger))
  (vector-set! (gvector-items g) n v)
  (set-gvector-count! g (add1 n)))

(define (check-index who g i)
  (unless (< -1 i (gvector-count g))
    (raise-range-error who "gvector" "" i g 0 (sub1 (gvector-count g)))))

(define (gvector-ref g i)
  (check-index 'gvector-ref g i)
  (vector-ref (gvector-items g) i))

(define (gvector-set! g i v)
  (check-index 'gvector-set! g i)
  (vector-set! (gvector-items g) i v))

;; A min-heap under `<=?`, in a growable vector.
(struct heap (<=? items))

(define (make-heap <=?) (heap <=? (make-gvector)))
(define (heap-count h) (gvector-count (heap-items h)))
(define (heap-min h) (gvector-ref (heap-items h) 0))

(define (heap-add! h v)
  (define items (heap-items h))
  (define <=? (heap-<=? h))
  (gvector-add! items v)
  (let up ([i (sub1 (gvector-count items))])
    (define parent (quotient (sub1 i) 2))
    (when (and (> i 0) (not (<=? (gvector-ref items parent) (gvector-ref items i))))
      (swap! items i parent)
      (up parent))))

(define (heap-remove-min! h)
  (define items (heap-items h))
  (define <=? (heap-<=? h))
  (define n (sub1 (gvector-count items)))
  (swap! items 0 n)
  (set-gvector-count! items n)
  (vector-set! (gvector-items items) n #f)
  (let down ([i 0])
    (define l (+ (* 2 i) 1))
    (define r (+ l 1))
    (define smallest
      (let* ([s i]
             [s (if (and (< l n) (not (<=? (gvector-ref items s) (gvector-ref items l)))) l s)]
             [s (if (and (< r n) (not (<=? (gvector-ref items s) (gvector-ref items r)))) r s)])
        s))
    (unless (= smallest i)
      (swap! items i smallest)
      (down smallest))))

(define (swap! g i j)
  (define v (gvector-ref g i))
  (gvector-set! g i (gvector-ref g j))
  (gvector-set! g j v))
