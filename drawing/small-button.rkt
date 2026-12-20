#lang racket/gui

(provide small-button%
         small-button-size)

(require "layout.rkt"
         "tips.rkt"
         "../overlay.rkt")

(define small-button-size 24)

(define small-button%
  (class canvas%
    (init-field label key lines act! [possible? (λ () #t)] [lit? (λ () #f)])
    (super-new [style '(transparent no-focus)]
               [min-width small-button-size] [min-height small-button-size]
               [stretchable-width #f] [stretchable-height #f])
    (inherit get-dc get-top-level-window refresh)

    (define tips (new tips% [parent (get-top-level-window)]))
    (define/public (get-tip-label) (if (procedure? label) (label) label))
    (define/public (get-tip-key) (if (procedure? key) (key) key))
    (define hovered? #f)
    (define pressed? #f)

    (define/override (on-event event)
      (case (send event get-event-type)
        [(enter)
         (set! hovered? #t)
         (send tips point-at! this (tipped 0 0 small-button-size small-button-size (tip (get-tip-label) (get-tip-key))))]
        [(leave)
         (set!-values (hovered? pressed?) (values #f #f))
         (send tips point-at! this #f)]
        [(left-down)
         (set! pressed? #t)
         (send tips dismiss!)]
        [(left-up)
         (define clicked? pressed?)
         (set! pressed? #f)
         (when (and clicked? (possible?))
           (act!))])
      (refresh))

    (define/override (on-paint) (paint (get-dc)))
    (define/public (paint dc)
      (define color (get-label-foreground-color))
      (define (faded alpha)
        (make-color (send color red) (send color green) (send color blue) alpha))
      (send dc set-smoothing 'smoothed)
      (when (and hovered? (possible?))
        (send dc set-pen "black" 1 'transparent)
        (send dc set-brush (faded (if pressed? 0.2 0.1)) 'solid)
        (send dc draw-rounded-rectangle 1 1 (- small-button-size 2) (- small-button-size 2) 4))
      (send dc set-pen (new pen% [color (if (lit?) highlight-tint (faded (if (possible?) 0.8 0.25)))] [width 1.6] [cap 'round]))
      (for ([line (in-list lines)])
        (send dc draw-lines line)))))

(module+ test
  (require rackunit)

  (define clicks 0)
  (define possible? #t)
  (define button
    (new small-button% [parent (new frame% [label ""])] [label "Act"] [key #f] [lines '()]
         [act! (λ () (set! clicks (add1 clicks)))] [possible? (λ () possible?)]))
  (define (clicks-after . kinds)
    (set! clicks 0)
    (for ([kind (in-list kinds)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12])))
    clicks)

  (test-case "a click acts once, leaving before the release cancels it"
    (check-equal? (clicks-after 'enter 'left-down 'left-up 'leave) 1)
    (check-equal? (clicks-after 'enter 'left-down 'leave 'enter 'left-up) 0))

  (test-case "a click does nothing while the act is impossible"
    (set! possible? #f)
    (check-equal? (clicks-after 'enter 'left-down 'left-up) 0)))
