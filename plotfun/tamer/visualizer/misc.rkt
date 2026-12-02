#lang typed/racket/base

(require geofun/vector)
(require plotfun/cartesian)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define |Σ1/(x+n)| : (-> Real (Option Real))
  (lambda [x]
    (+ (/ 1 (+ x 1))
       (/ 1 (+ x 2))
       (/ 1 (+ x 3)))))

(define x^3-3x^2 : (-> Real (Option Real))
  (lambda [x]
    (- (* x x x)
       (* 3 x x))))

(define (x|x|+x+b [b : Real]) : (-> Real (Option Real))
  (procedure-rename
   (λ [[x : Real]] (+ (* x (abs x)) x b))
   (string->symbol (format "x|x|+x+~a" b))))

(define bineq-f : (-> Positive-Byte (-> Real (Option Real)))
  (lambda [co]
    (procedure-rename
     (λ [[x : Real]]
       (and (not (zero? (floor (* (abs (- x 1/2)) 100.0))))
            (+ (/ 1 (- (* 2 x) 1))
               (/ co (- 2 x)))))
     (string->symbol (format "~a/b" co)))))

(define (|f(x)=f(x-2)| [x : Real]) : Real
  (if (< x 0)
      (- (+ (* x x) (* 2 x) 0))
      (|f(x)=f(x-2)| (- x 2))))

(define (segmented-function [x : Real]) : Real
  (if (>= x 0)
      (abs (+  (/ -2 x) 3))
      (+ (* x x) (* 4 x) 3)))
  
(define (|(x-1)²e^(1-x)| [x : Real]) : Real
  (* (expt (- x 1) 2)
     (exp (- 1 x))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(plot-cartesian
 #:x-range (cons -8 8)
 #:y-range (cons -80 80)
 #:height 400.0
 (function |Σ1/(x+n)|   -7 3)
 (function x^3-3x^2 -4 6)
 (function (bineq-f 32))
 (function (bineq-f  2) 1/2 2)
 (function (x|x|+x+b 10)))

(plot-cartesian
 #:width 400.0
 #:x-range (cons -6 14)
 #:y-range (cons -3 09)
 (function segmented-function)
 (function |(x-1)²e^(1-x)|)
 (function |f(x)=f(x-2)|))
