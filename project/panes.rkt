#lang racket/base

(provide list-pane%
         form-pane%
         fixed-pane%)

(require racket/class
         racket/list
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "new-project.rkt"
         "projects.rkt"
         "templates.rkt"
         "views.rkt")

(define rows-pane%
  (class pane%
    (inherit-field type scroll)
    (inherit scroll-to! viewport+content)
    (super-new)
    (abstract selected-index)
    (define/public (show-selected!)
      (define index (selected-index))
      (when (and type index)
        (define-values (viewport _content) (viewport+content))
        (scroll-to! (offset-to-show type index viewport scroll))))))

(define list-pane%
  (class rows-pane%
    (init-field model open! open-folder! new-project!)
    (inherit-field type width height hovered shown-scroll)
    (super-new)

    (define/override (viewport+content)
      (list-extent type (get-field found model) height))
    (define/override (selected-index)
      (index-of (get-field found model) (get-field selected model)))
    (define/override (view)
      (list-view type width height
                 #:found (get-field found model) #:selected (get-field selected model)
                 #:missing (get-field missing model) #:typed (get-field typed model)
                 #:hovered hovered #:scroll (round shown-scroll)))

    (define/public (project-at x y)
      (define value (and type (target-at (view) x y)))
      (cond
        [(project? value) value]
        [(removal? value) (removal-project value)]
        [else #f]))

    (define/override (activate! value)
      (cond
        [(project? value) (open! value)]
        [(removal? value) (send model remove! (removal-project value))]
        [(eq? value 'open-folder) (open-folder!)]
        [(eq? value 'new-project) (new-project!)]))))

(define form-pane%
  (class rows-pane%
    (init-field model)
    (inherit-field type width height hovered shown-scroll)
    (super-new)

    (define/override (viewport+content)
      (form-extent type (get-field templates model) (send model current-status) width height))
    (define/override (selected-index)
      (index-of (get-field templates model) (get-field selected model)))
    (define/override (view)
      (form-view type width height
                 #:templates (get-field templates model) #:selected (get-field selected model)
                 #:status (send model current-status) #:ready? (send model ready?)
                 #:hovered hovered #:scroll (round shown-scroll)))

    (define/override (activate! value)
      (cond
        [(template? value) (send model select! value)]
        [(eq? value 'create) (send model create!)]))))

(define fixed-pane%
  (class pane%
    (init-field draw [press! void])
    (inherit-field type width hovered)
    (super-new)
    (define/override (viewport+content) (values 0 0))
    (define/override (view) (draw type width hovered))
    (define/override (activate! _value) (press!))))
