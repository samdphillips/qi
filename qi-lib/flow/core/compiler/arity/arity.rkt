#lang racket/base

(require (only-in racket/math nonnegative-integer?))

(provide arity?
         arity-exact?
         arity-min?

         make-arity-min
         arity-min-value

         check-arity
         check-arity-min

         best-arity)

(define ((check pred? s) who v)
  (unless (pred? v)
    (error who (format "expected ~a: ~~a" s) v)))

(define (arity-min? v)
  (and (list? v)
       (= 2 (length v))
       (eq? '>= (car v))
       (nonnegative-integer? (cadr v))))

(define check-nonnegative-integer
  (check nonnegative-integer? 'nonnegative-integer))

(define check-arity-min (check arity-min? 'arity-min))

(define (make-arity-min n)
  (check-nonnegative-integer 'make-arity-min n)
  (list '>= n))

(define (arity-min-value v)
  (check-arity-min 'arity-min-value v)
  (cadr v))

(define (arity? v)
  (or (arity-exact? v)
      (arity-min? v)))

(define check-arity (check arity? "arity"))

(define (arity-exact? v)
  (nonnegative-integer? v))

(define (best-arity a b)
  (check-arity 'best-arity a)
  (check-arity 'best-arity b)
  (cond
    [(equal? a b) a]
    [(and (nonnegative-integer? a)
          (nonnegative-integer? b)) #f]
    [(and (arity-min? a) (arity-min? b))
     (make-arity-min (max (arity-min-value a) (arity-min-value b)))]
    [(nonnegative-integer? a) (best-arity b a)]
    [else (and (>= b (arity-min-value a)) b)]))
