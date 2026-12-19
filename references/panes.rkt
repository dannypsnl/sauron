#lang racket/base

(provide list-pane%
         code-header-pane%)

(require racket/class
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "group.rkt"
         "model.rkt"
         "views.rkt")

(define list-pane%
  (class pane%
    (init-field model resize)
    (inherit-field redraw type width height hovered pressed scroll shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define/override (viewport+content)
      (list-extent type (get-field groups model) height))

    (define/override (view)
      (list-view type width height
                 #:title (get-field title model) #:detail (get-field detail model)
                 #:groups (get-field groups model) #:note (get-field note model)
                 #:selected (get-field selected model) #:hovered hovered #:scroll (round shown-scroll)))

    (define/public (show-from-start!)
      (when type
        (scroll-to! 0 #:at-once? #t)))

    (define/public (move! steps)
      (send model move! steps)
      (define selected (get-field selected model))
      (when (and type selected)
        (scroll-to! (offset-to-show type (get-field groups model) selected height scroll)))
      (redraw))

    (define/override (press! x y)
      (super press! x y)
      (when (reference? pressed)
        (send model select! pressed)))

    (define/override (drag! value x)
      (when (eq? value 'divider) (resize x)))))

(define code-header-pane%
  (class pane%
    (init-field model)
    (inherit-field type width)
    (super-new)
    (define/override (viewport+content) (values 0 0))
    (define/override (view) (code-header-view type width (get-field shown model)))))
