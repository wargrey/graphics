#lang typed/racket/base

(provide (all-defined-out))
(provide (all-from-out "visualizer/interface.rkt"))
(provide Plot-Visualizer-Tree Plot-Visualizer Geo-Visualizer plot-visualizer?)

(provide Plot:Curve plot:curve?)
(provide Plot:Lines plot:lines? lines)
(provide function polar parametric)
(provide f:linear f:const f:kx+b f:= y=)
(provide Plot:Scatter plot:scatter? points)
(provide sticker)

(require "visualizer/self.rkt")
(require "visualizer/interface.rkt")

(require "visualizer/plot/polyline.rkt")
(require "visualizer/plot/function.rkt")
(require "visualizer/plot/polar.rkt")
(require "visualizer/plot/parametric.rkt")
(require "visualizer/plot/scatter.rkt")
(require "visualizer/plot/sticker.rkt")
