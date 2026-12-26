#lang racket

(require "../rival-racket/main.rkt" math/bigfloat rackunit)

(define machine (rival-compile '((+ x y)) '(x y) (list flonum-discretization)))

;; The vector creates x on demand, so only the marshaler can keep it alive
;; while the next argument is fetched.
(define (check-lifetime call wrap [second 4])
  (define weak #f)
  (define args
    (impersonate-vector
     (vector 0 0)
     (lambda (_ i _value)
       (cond
         [(zero? i)
          (define x (bf 123))
          (set! weak (make-weak-box x))
          (wrap x)]
         [else
          (collect-garbage)
          (unless (weak-box-value weak)
            (error 'check-lifetime "input collected before native call"))
          (wrap second)]))
     (lambda (_ _i value) value)))
  (define result (with-handlers ([exn:fail:contract? values]) (call machine args)))
  (collect-garbage)
  (check-false (weak-box-value weak))
  result)

(check-equal? (check-lifetime rival-apply values "4") #(127.0))
(check-true (exn:fail:contract? (check-lifetime rival-apply values 'invalid)))
(check-equal? (check-lifetime rival-analyze (lambda (x) (ival x x))) (ival #f #f))
