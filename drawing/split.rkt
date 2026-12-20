#lang racket/gui

(provide split-panel%)

(define least-height 320)

(define split-panel%
  (class panel%
    (init-field left-width narrowest-left narrowest-right)
    (inherit container-flow-modified)
    (super-new)

    (define/public (get-left-width) left-width)
    (define/public (resize! width)
      (set! left-width (exact-round width))
      (container-flow-modified))
    (define/public (place-left width height) (list (list 0 0 width height)))
    (define/public (place-right left width height) (list (list left 0 width height)))

    (define/override (container-size _)
      (values (+ narrowest-left narrowest-right) least-height))
    (define/override (place-children info width height)
      (define left (max narrowest-left (min left-width (- width narrowest-right))))
      (take (append (place-left left height) (place-right left (- width left) height))
            (length info)))))
