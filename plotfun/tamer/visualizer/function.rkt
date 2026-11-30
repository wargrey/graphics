#lang typed/racket

(require geofun/markup)
(require plotfun/cartesian)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define discrete-floor : (-> Real (Option Real))
  (lambda [x]
    (define sx (* (- x (round x)) 100.0))

    (and (not (zero? (floor sx)))
         (floor x))))

(define discrete-ceiling : (-> Real (Option Real))
  (lambda [x]
    (define sx (* (- x (round x)) 100.0))

    (and (not (zero? (floor sx)))
         (ceiling x))))

(define normal-dist : (-> Real (Option Real))
  (lambda [x]
    (/ (exp (/ (sqr x) -2.0))
       (sqrt 2pi))))

(define -1/x : (-> Real (Option Real))
  (lambda [x]
    (/ -1 x)))

(define clover : (-> Real (Option Real))
  (lambda [theta]
    (+ (abs (cos theta))
       (abs (sin theta)))))

(define (sin+n [n : Integer]) : (-> Real (Option Real))
  (procedure-rename
   (λ [[x : Real]] (sin (+ x (* n 0.4))))
   (string->symbol (format "sin(φ+~a)" (* n 4/10)))))

(define (sin.deg [deg : Real]) : Real (sin (~rad deg 'deg)))
(define (cos.deg [deg : Real]) : Real (cos (~rad deg 'deg)))
(define (tan.deg [deg : Real]) : Real (tan (~rad deg 'deg)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define vtree : (Listof Plot-Visualizer)
  (list (function #:color grey #:dash 'long-dash values #:label #false)
        (function discrete-floor -3.0 #:label "floor(x)")
        (function discrete-ceiling    #:label "ceiling(x)")
        (function sqr  -2    +2       #:label (<span> null "x" (<sup> "2")))
        (function sqrt -3    +4)
        (function log  +1/16 #f)
        (function exp  -3    +1.4     #:label (<span> null "e" (<sup> "x")))
        (function tan  -3    -1.8)
        (function -1/x +0    +4       #:label "1/x" #:fast-range (λ [[xmin : Real] [xmax : Real]] (cons xmin xmax)))
        (function normal-dist         #:label "N(x)")
        (polar clover                 #:label (<span> null "x" (<sup> "2") " + y" (<sup> "2") " = |x| + |y|"))))

(define white-cart (plot-cartesian #:frame white vtree))
(define  grey-cart (plot-cartesian #:frame grey  #:x-grid-style #false vtree))
(define black-cart (plot-cartesian #:frame black #:x-grid-style #false vtree))

(define carts (geo-hb-append #:gapsize 32.0 white-cart grey-cart black-cart))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(module+ main
  carts

  (plot-cartesian
   #:x-ticks (plot-symbol-ticks* -3/2 3/2 1/2 1)
   #:y-ticks (plot-real-ticks*)
   #:x-label "φ"
   #:y-label "ψ"
   (for/list : (Listof Plot-Visualizer) ([i (in-range 10)])
     (function (sin+n i) #false #false -1 +1)))

  (plot-cartesian
   #:y-ticks (plot-real-ticks*)
   #:y-range (cons 0 1)
   #:height 300.0
   #:x-label "x"
   #:y-label "y"
   (function sin.deg 0 90)
   (function cos.deg)
   (function tan.deg 1 45))

  (plot-cartesian #:x-range (cons -1.5 1.5)
                  #:y-range (cons -1.5 1.5)
                  (polar #:label-position (random)
                         #:label-placement 'right
                         #:label (<span> null
                                         "x" (<sup> "2")
                                         " + "
                                         "y" (<sup> "2")
                                         " = |x| + |y|")
                         clover)))
