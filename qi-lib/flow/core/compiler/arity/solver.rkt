#lang racket/base

(require racket/match
         racket/set
         "arity.rkt")

#|

Constraints are statements relating logic variables to arity values and other
logic variables.  There are two kinds of constraints this system works with.

 * `has-arity` constraints relate variables to arities or other variables.
   Informally a constraint `(has-arity a b)` could be read `a == b` or
   "the arity of `a` is the same as the arity of `b`."

 * `arity-sum` constraints relate variables to values that sum to some
   arity value.  Informally a constraint `(arity-sum a b c 42)` could be read
   `a = b + c + 42` or "`a` is the sum of the arities of `b`, `c`, and the
   number 42."

|#

(struct var ())

(define (constraint-simplify cst)
  (let do-simplify ([cst cst])
    (define next
      (match cst
        [`(arity-sum ,s)         `(has-arity ,s 0)]
        [`(arity-sum ,s ,v)      `(has-arity ,s ,v)]
        [`(arity-sum ,s 0 . ,v*) `(arity-sum ,s . ,v*)]
        [_ cst]))
    (if (equal? cst next) cst (do-simplify next))))

(define (constraints-add cst* . c*)
  (for/fold ([cst* cst*]) ([c (in-list c*)])
    (set-add cst* (constraint-simplify c))))

(define (update-subst subst v target)
  (unless (var? v)
    (error 'update-subst
           "lhs of update is not a var: ~a" v))
  (hash-set subst v target))

(define (resolve subst v)
  (cond
    [(var? v)
     (let walk ([var v])
       (match (hash-ref subst var #f)
         [(? var? var^) (walk var^)]
         [val (values var val)]))]
    [else
     (values #f v)]))

(define (apply-constraint/has-arity subst u v)
  ;; XXX: generate a better compile-time error. Saving the source syntax in
  ;; the constraint rule and using it in the error could help.
  (define (do-error)
    (error 'apply-constraint/has-arity
           "cannot unify ~a = ~a" u v))
  (define (do-update s t) (update-subst subst s t))
  (define (do-update-with-best v s t)
    (match (best-arity s t)
      [#f (do-error)]
      [a (do-update v a)]))

  (define-values (u^ uv) (resolve subst u))
  (define-values (v^ vv) (resolve subst v))
  (match* (u^ v^ uv vv)
    [(#f #f  u  v) (if (best-arity u v)
                       subst
                       (do-error))]

    [(#f v^  u #f) (do-update v^ u)]
    [(u^ #f #f  v) (do-update u^ v)]
    [(#f v^  u  v) (do-update-with-best v^ v u)]
    [(u^ #f  u  v) (do-update-with-best u^ u v)]

    [(u^ v^ #f #f) (if (eq? u^ v^) subst (do-update u^ v^))]
    [(u^ v^ #f  v) (do-update u^ v^)]
    [(u^ v^  u #f) (do-update v^ u^)]
    [(u^ v^  u  v) (update-subst (do-update-with-best v^ v u) u^ v^)]))

#;
(define (apply-constraint subst defer-csts* cst)
  (match cst
    [`(has-arity ,u ,v)
     (values (apply-constraint/has-arity subst u v)
             defer-csts*)]
    [`(arity-sum ,lhs . ,rhs*)
     (values subst
             (apply-constraint/arity-sum substs defer-csts* lhs rhs*))]))
