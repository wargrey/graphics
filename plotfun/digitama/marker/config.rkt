#lang typed/racket/base

(provide (all-defined-out))

(require geofun/font)
(require geofun/color)

(require geofun/digitama/paint/self)

(require "style.rkt")
(require "guard.rkt")
(require "anchor.rkt")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define plot-mark-visual-values : (case-> [(Option Plot-Mark-Style) Font Pen (-> FlRGBA FlRGBA) -> (Values Pen Font (Option FlRGBA) Plot-Mark-Auto-Anchor)]
                                          [(Option Plot-Mark-Style) Font Pen -> (Values Pen Font (Option Color) Plot-Mark-Auto-Anchor)])
  (case-lambda
    [(self fallback-font fallback-pen)
     (if (or self)
         (values (or (plot-mark-style-pin-pen self) fallback-pen)
                 (or (plot-mark-style-font self) fallback-font)
                 (plot-mark-style-color self)
                 (plot-mark-style-anchor self))
         (plot-mark-visual-values (default-plot-mark-style) fallback-font fallback-pen))]
    [(self fallback-font fallback-pen adjust)
     (if (or self)
         (values (let ([pen (plot-mark-style-pin-pen self)])
                   (if (and pen)
                       (pen-adjust-color pen adjust)
                       fallback-pen))
                 (or (plot-mark-style-font self) fallback-font)
                 (let ([c (plot-mark-style-color self)])
                   (and c (adjust (rgb* c))))
                 (plot-mark-style-anchor self))
         (plot-mark-visual-values (default-plot-mark-style) fallback-font fallback-pen adjust))]))

(define plot-mark-vector-values : (-> (Option Plot-Mark-Style) Plot-Mark-Fallback-Angle Plot-Mark-Fallback-Angle
                                      (Values (Option Plot-Mark-Fallback-Vector) (Option Plot-Mark-Fallback-Vector)))
  (lambda [self pin-angle gap-angle]
    (if (or self)
        (values (plot-mark-fallback-vector-guard (plot-mark-style-pin-length self)
                                                 (or (plot-mark-style-pin-angle self)
                                                     (plot-mark-style-gap-angle self)
                                                     +nan.0)
                                                 pin-angle)
                (plot-mark-fallback-vector-guard (plot-mark-style-gap-length self)
                                                 (or (plot-mark-style-gap-angle self)
                                                     (plot-mark-style-pin-angle self)
                                                     +nan.0)
                                                 gap-angle))
        (plot-mark-vector-values (default-plot-mark-style) pin-angle gap-angle))))
