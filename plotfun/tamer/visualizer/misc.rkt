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

(define (|e^(1-x)| [x : Real]) : Real
  (exp (- 1 x)))

(define (|(x-1)²| [x : Real]) : Real
  (expt (- x 1) 2))

(define (|x^(ln(a/x))| [a : Real]) : (Values (-> Real Number) (-> Real Number) (-> Real Number))
  (values (procedure-rename
           (λ [[x : Real]] (expt x (log (/ a x))))
           (string->symbol (format "x^(ln(~a/x))" a)))

          (procedure-rename
           (λ [[x : Real]] (let ([lnx (log x)]) (+ (* -1.0 lnx lnx) (* (log a) lnx))))
           (string->symbol (format "-t^2+(ln~a)x" a)))
          
          (procedure-rename
           (λ [[t : Real]] (+ (* -1.0 t t) (* (log a) t)))
           (string->symbol (format "-t^2+(ln~a)x" a)))))

(define (|e^lnx(ln(a/x))| [a : Real]) : (-> Real Number)
  (procedure-rename
   (λ [[x : Real]] (exp (* (log x) (log (/ a x)))))
   (string->symbol (format "e^lnx(ln(~a/x))" a))))
  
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

(define-values (|e^ln(e^4/x)| y=e^2)
  (let* ([mathfont (desc-font #:family 'math)]
         [e^4 (geo-pin* 1.2 0.0 0.0 0.75
                        (geo-text "e" mathfont #:ink? #true)
                        (geo-scale (geo-text "4" #:ink? #true) 7/10))])
    (values (geo-scale (geo-pin* 1.25 0.0 0.0 0.4
                                 (geo-text "x" mathfont)
                                 (geo-scale (geo-hc-append #:gapsize 2.0
                                                           (geo-text "ln")
                                                           (geo-vc-append e^4
                                                                          (geo-hline 16.0 8.0)
                                                                          (geo-text "x" mathfont #:ink? #true)))
                                            0.618))
                       2.0)
            (geo-scale e^4 1.618))))

|e^ln(e^4/x)|
(geo-hb-append
 (plot-cartesian
  #:width 400.0
  #:x-range (cons -10 30)
  #:y-range (cons -30 10)
  (let-values ([(fx flnx ft) (|x^(ln(a/x))| (exp 4))])
    (list (function ft #:label #false)
          (function flnx #:label #false))))

 (plot-cartesian
  #:width 400.0
  #:x-range (cons 0 80)
  #:y-range (cons 0 80)
  (let-values ([(fx flnx ft) (|x^(ln(a/x))| (exp 4))])
    (list (function fx #:label |e^ln(e^4/x)|)
          (f:= (fx (exp 2)) #:label y=e^2)))))
 