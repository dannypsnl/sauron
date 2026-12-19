#lang racket/gui

(provide make-painter
         make-pane-canvas)

(require (only-in skia canvas-save! canvas-scale! canvas-restore! skia-check!)
         skia/gpu
         skia/gpu-gui
         sauron/version-control/painter)

(define wheel-step 12)
(define double-click-time (send (new keymap%) get-double-click-interval))

(define (make-painter)
  (skia-check!)
  (new painter%))

(define (make-pane-canvas parent pane get-painter #:on-error on-error
                          #:on-double-click [double-click void] #:on-right-click [right-click void])
  (new pane-canvas% [parent parent] [pane pane] [get-painter get-painter] [on-error on-error]
       [double-click double-click] [right-click right-click]))

(define (present frame pane painter)
  (define canvas (gpu-frame-canvas frame))
  (canvas-save! canvas)
  (canvas-scale! canvas (gpu-frame-scale-x frame) (gpu-frame-scale-y frame))
  (send painter paint! canvas
        (send pane items (send painter get-type)
              (gpu-frame-logical-width frame) (gpu-frame-logical-height frame)
              (current-inexact-milliseconds)))
  (canvas-restore! canvas))

(define pane-canvas%
  (class gpu-canvas%
    (init-field pane get-painter double-click right-click)
    (inherit request-gpu-render focus set-cursor wheel-event-mode)
    (super-new [render (λ (frame)
                         (present frame pane (get-painter))
                         (when (send pane settling?)
                           (request-gpu-render)))])
    (wheel-event-mode 'fraction)

    (define last-press #f)
    (define (double? event)
      (define press (list (send event get-time-stamp) (send event get-x) (send event get-y)))
      (begin0
        (match* (last-press press)
          [((list before x y) (list now new-x new-y))
           (and (< (- now before) double-click-time) (< (abs (- new-x x)) 4) (< (abs (- new-y y)) 4))]
          [(_ _) #f])
        (set! last-press press)))

    (define/override (on-event event)
      (define-values (x y) (values (send event get-x) (send event get-y)))
      (case (send event get-event-type)
        [(motion enter) (send pane point! x y)]
        [(leave) (send pane leave!)]
        [(left-down)
         (focus)
         (send pane press! x y)
         (when (double? event) (double-click x y))]
        [(left-up) (send pane release! x y)]
        [(right-down) (right-click x y)])
      (set-cursor (and (eq? (get-field hovered pane) 'divider) divider-cursor)))

    (define/override (on-char event)
      (define distance (* wheel-step (send event get-wheel-steps)))
      (case (send event get-key-code)
        [(wheel-up) (send pane scroll-by! 0 (- distance))]
        [(wheel-down) (send pane scroll-by! 0 distance)]
        [(wheel-left) (send pane scroll-by! (- distance) 0)]
        [(wheel-right) (send pane scroll-by! distance 0)]
        [else (super on-char event)]))))

(define divider-cursor (make-object cursor% 'size-e/w))
