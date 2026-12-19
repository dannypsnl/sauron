#lang racket/base

(provide pane%)

(require racket/class
         racket/match
         "layout.rkt")

(define settling-time 30)

(define pane%
  (class object%
    (init-field redraw)
    (super-new)

    (field [type #f] [width 0] [height 0] [hovered #f] [pressed #f] [scroll 0] [shown-scroll 0])
    (define thumb-grab #f)
    (define last-frame-time #f)

    (abstract view viewport+content)
    (define/public (activate! value) (void))
    (define/public (drag! value x) (void))

    (define/public (items new-type new-width new-height now)
      (set!-values (type width height) (values new-type new-width new-height))
      (scroll-to! scroll)
      (settle! now)
      (cons (fill 0 0 width height 0 'background) (view)))

    (define/public (forget-drawing!)
      (set!-values (type hovered pressed thumb-grab) (values #f #f #f #f)))

    (define/private (furthest)
      (define-values (viewport content) (viewport+content))
      (max 0 (- content viewport)))

    (define/public (scroll-to! offset #:at-once? [at-once? #f])
      (set! scroll (max 0 (min offset (furthest))))
      (set! shown-scroll (if at-once? scroll (min shown-scroll (furthest)))))

    (define/public (scroll-by! _distance-x distance-y)
      (when type
        (scroll-to! (+ scroll distance-y))
        (redraw)))

    (define/public (settling?) (not (= scroll shown-scroll)))

    (define/private (settle! now)
      (define elapsed (if last-frame-time (min 100 (- now last-frame-time)) 16))
      (define distance (* (- scroll shown-scroll) (exp (- (/ elapsed settling-time)))))
      (set! shown-scroll (if (< (abs distance) 0.5) scroll (- scroll distance)))
      (set! last-frame-time (and (settling?) now)))

    (define/private (value-at x y)
      (and type (target-at (view) x y)))

    (define/public (point! x y)
      (cond
        [thumb-grab
         (match-define (cons grabbed-y grabbed-scroll) thumb-grab)
         (define-values (viewport content) (viewport+content))
         (scroll-to! (+ grabbed-scroll (* (- y grabbed-y) (scrollbar-step viewport content))) #:at-once? #t)
         (redraw)]
        [pressed (drag! pressed x)]
        [else (hover! (value-at x y))]))

    (define/public (tip-under x y)
      (and type (not pressed) (tip-at (view) x y)))

    (define/public (leave!)
      (unless pressed (hover! #f)))

    (define/private (hover! value)
      (unless (equal? value hovered)
        (set! hovered value)
        (redraw)))

    (define/public (press! x y)
      (set! pressed (value-at x y))
      (when (eq? pressed 'thumb)
        (set! thumb-grab (cons y shown-scroll))))

    (define/public (release! x y)
      (when (and pressed (equal? pressed (value-at x y)))
        (activate! pressed))
      (set! pressed #f)
      (set! thumb-grab #f)
      (hover! (value-at x y)))))
