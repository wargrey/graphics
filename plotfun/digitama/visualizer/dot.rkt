#lang typed/racket/base

(provide (all-defined-out))

(require digimon/flonum)
(require geofun/digitama/geometry/dot)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define ~y-bounds : (case-> [(-> Real (Option Number)) (Listof Real) -> (Pairof Real Real)]
                            [(Listof Complex) Real Real -> (Pairof Real Real)])
  (case-lambda
    [(f xs)
     (for/fold ([ymin : Real +inf.0]
                [ymax : Real -inf.0]
                #:result (cons ymin ymax))
               ([x (in-list xs)])
       (define y (f x))
       (if (rational? y)
           (values (min ymin y) (max ymax y))
           (values ymin         ymax)))]
    [(pts xmin xmax)
     (let bound ([ymin : Real +inf.0]
                 [ymax : Real -inf.0]
                 [pts : (Listof Complex) pts])
       (if (pair? pts)
           (let*-values ([(pt rest) (values (car pts) (cdr pts))]
                         [(flx y) (values (real-part pt) (imag-part pt))])
             (cond [(> flx xmax)  (cons ymin ymax)]
                   [(< flx xmin)  (bound ymin ymax rest)]
                   [(rational? y) (bound (min ymin y) (max ymax y) rest)]
                   [else          (bound ymin         ymax rest)]))
           (cons ymin ymax)))]))

(define ~cartesian2ds : (case-> [(-> Real (Option Number)) (Listof Real) Real Real (-> Flonum Flonum Float-Complex)
                                                           -> (Values (Listof Float-Complex) (Option Real) (Option Real)
                                                                      Flonum Flonum Nonnegative-Flonum Nonnegative-Flonum)]
                                [(Listof Complex) Real Real Real Real (-> Flonum Flonum Float-Complex)
                                                  -> (Values (Listof Float-Complex) Flonum Flonum Nonnegative-Flonum Nonnegative-Flonum)])
  (case-lambda
    [(f xs ymin ymax transform)
     (let ([flmin (real->double-flonum ymin)]
           [flmax (real->double-flonum ymax)])
       (let normalize ([xs : (Listof Real) xs]
                       [stod : (Listof Float-Complex) null]
                       [xmin : (Option Real) #false]
                       [xmax : (Option Real) #false]
                       [lx : Flonum +inf.0]
                       [ty : Flonum +inf.0]
                       [rx : Flonum -inf.0]
                       [by : Flonum -inf.0])
         (if (pair? xs)
             (let*-values ([(flx rest) (values (car xs) (cdr xs))]
                           [(y) (f flx)]
                           [(fly) (if (rational? y) (real->double-flonum y) +nan.0)])
               (if (sfl<= flmin fly flmax)
                   (let*-values ([(dot) (transform (real->double-flonum flx) fly)]
                                 [(scr-x scr-y) (values (real-part dot) (imag-part dot))])
                     (normalize rest (cons dot stod)
                                (or xmin flx) flx
                                (min lx scr-x) (min ty scr-y)
                                (max rx scr-x) (max by scr-y)))
                   (normalize rest (point2ds-nan-cons stod) xmin xmax lx ty rx by)))
             (let-values ([(dots x y w h) (point2ds-rational-reverse stod lx ty rx by)])
               (values dots xmin xmax x y w h)))))]
    [(pts xmin xmax ymin ymax transform)
     (let ([xflmin (real->double-flonum xmin)]
           [xflmax (real->double-flonum xmax)]
           [yflmin (real->double-flonum ymin)]
           [yflmax (real->double-flonum ymax)])
       (let normalize ([pts : (Listof Complex) pts]
                       [stod : (Listof Float-Complex) null]
                       [lx : Flonum +inf.0]
                       [ty : Flonum +inf.0]
                       [rx : Flonum -inf.0]
                       [by : Flonum -inf.0])
         (if (pair? pts)
             (let*-values ([(self rest) (values (car pts) (cdr pts))]
                           [(flx) (real->double-flonum (real-part self))]
                           [(fly) (real->double-flonum (imag-part self))])
               (if (and (sfl<= xflmin flx xflmax) (sfl<= yflmin fly yflmax))
                   (let*-values ([(dot) (transform flx fly)]
                                 [(scr-x scr-y) (values (real-part dot) (imag-part dot))])
                     (normalize rest (cons dot stod)
                                (min lx scr-x) (min ty scr-y)
                                (max rx scr-x) (max by scr-y)))
                   (normalize rest (point2ds-nan-cons stod) lx ty rx by)))
               (point2ds-rational-reverse stod lx ty rx by))))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define ~polar2ds : (-> (-> Real Real) Real Real Positive-Index (Values (Listof Float-Complex) Flonum Flonum Flonum Flonum))
  (lambda [rθ θmin θmax density]
    (define delta : Exact-Rational (/ 1 density))
    
    (let polar->pts ([theta : Real θmin]
                     [stp : (Listof Float-Complex) null]
                     [lx : Flonum +inf.0] [ty : Flonum +inf.0]
                     [rx : Flonum -inf.0] [by : Flonum -inf.0])
      (if (< theta θmax)
          (let ([theta++ (+ theta delta)]
                [r (rθ theta)])
            (cond [(rational? r)
                   (let* ([pt (make-polar r theta)]
                          [x (real->double-flonum (real-part pt))]
                          [y (real->double-flonum (imag-part pt))])
                     (polar->pts theta++ (cons (make-rectangular x y) stp)
                                 (min lx x) (min ty y)
                                 (max rx x) (max by y)))]
                  ; TODO: r is infinity or multple-valued
                  [else (polar->pts theta++ (point2ds-nan-cons stp) lx ty rx by)]))
          (point2ds-rational-reverse stp lx ty rx by)))))

(define ~parametric2ds : (-> (-> Real Real) (-> Real Real) Real Real Positive-Index (Values (Listof Float-Complex) Flonum Flonum Flonum Flonum))
  (lambda [xt yt tmin tmax density]
    (define delta : Exact-Rational (/ 1 density))
    
    (let polar->pts ([t : Real tmin]
                     [stp : (Listof Float-Complex) null]
                     [lx : Flonum +inf.0] [ty : Flonum +inf.0]
                     [rx : Flonum -inf.0] [by : Flonum -inf.0])
      (if (<= t tmax)
          (let ([t++ (+ t delta)]
                [x (real->double-flonum (xt t))]
                [y (real->double-flonum (yt t))])
            (cond [(and (rational? x) (rational? y))
                   (polar->pts t++ (cons (make-rectangular x y) stp)
                               (min lx x) (min ty y)
                               (max rx x) (max by y))]
                  [else (polar->pts t++ (point2ds-nan-cons stp) lx ty rx by)]))
          (point2ds-rational-reverse stp lx ty rx by)))))
