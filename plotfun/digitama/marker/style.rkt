#lang typed/racket/base

(provide (all-defined-out))

(require digimon/measure)
(require digimon/struct)

(require geofun/color)
(require geofun/font)

(require geofun/digitama/paint/self)

(require "anchor.rkt")
(require "../presets.rkt")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-struct/parameter plot-mark-style : Plot-Mark-Style
  ([font : (Option Font) plot-preset-marker-font]
   [color : (Option Color) #false]
   [pin-pen : (Option Pen) plot-preset-marker-pin-pen]
   [pin-length : Length+% (&% 100)]
   [pin-angle : (Option Real) #false]
   [gap-length : Length+% (&: 1/3)]
   [gap-angle : (Option Real) #false]
   [anchor : Plot-Mark-Auto-Anchor plot-mark-auto-anchor]))
