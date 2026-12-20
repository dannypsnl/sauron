#lang racket/gui

(provide search-button%)

(require "keys.rkt"
         "../drawing/layout.rkt"
         "../drawing/tips.rkt"
         "../overlay.rkt")

(define size 24)

(define search-button%
  (class canvas%
    (init-field open? toggle!)
    (super-new [style '(transparent no-focus)] [min-width size] [min-height size]
               [stretchable-width #f] [stretchable-height #f])
    (inherit get-dc get-top-level-window refresh)

    (define tips (new tips% [parent (get-top-level-window)]))
    (define hovered? #f)
    (define pressed? #f)

    (define/override (on-event event)
      (case (send event get-event-type)
        [(enter)
         (set! hovered? #t)
         (send tips point-at! this (tipped 0 0 size size (tip "Find" find-key)))]
        [(leave)
         (set!-values (hovered? pressed?) (values #f #f))
         (send tips point-at! this #f)]
        [(left-down)
         (set! pressed? #t)
         (send tips dismiss!)]
        [(left-up)
         (define clicked? pressed?)
         (set! pressed? #f)
         (when clicked? (toggle!))])
      (refresh))

    (define/override (on-paint)
      (define dc (get-dc))
      (define color (get-label-foreground-color))
      (send dc set-smoothing 'smoothed)
      (when hovered?
        (send dc set-pen "black" 1 'transparent)
        (send dc set-brush (make-color (send color red) (send color green) (send color blue) (if pressed? 0.2 0.1)) 'solid)
        (send dc draw-rounded-rectangle 1 1 (- size 2) (- size 2) 4))
      (define line
        (if (open?) highlight-tint (make-color (send color red) (send color green) (send color blue) 0.8)))
      (send dc set-pen (new pen% [color line] [width 1.6] [cap 'round]))
      (send dc set-brush "black" 'transparent)
      (send dc draw-ellipse 6 6 9 9)
      (send dc draw-line 14 14 18 18))))
