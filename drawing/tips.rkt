#lang racket/gui

(provide tips%
         place-of-tip)

(require "layout.rkt"
         "screens.rkt"
         "shortcut.rkt"
         "../overlay.rkt")

(define delay-before-tip 500)
(define distance 5)
(define-values (padding-x padding-y between) (values 10 6 14))

(define (place-of-tip left top bottom width height screens)
  (define (on? s) (and (<= (screen-left s) left (+ (screen-left s) (screen-width s)))
                       (<= (screen-top s) top (+ (screen-top s) (screen-height s)))))
  (match (findf on? screens)
    [(screen screen-left screen-top screen-width screen-height)
     (define below (+ bottom distance))
     (values (max screen-left (min left (- (+ screen-left screen-width) width)))
             (if (<= (+ below height) (+ screen-top screen-height)) below (- top distance height)))]
    [#f (values left (+ bottom distance))]))

(define tips%
  (class object%
    (init-field parent)
    (super-new)

    (define pointed #f)
    (define pointed-canvas #f)
    (define window #f)
    (define timer (new timer% [notify-callback (λ () (open!))]))

    (define/public (get-shown) (and window pointed (tipped-tip pointed)))

    (define/public (point-at! canvas found)
      (unless (equal? found pointed)
        (dismiss!)
        (set!-values (pointed-canvas pointed) (values canvas found))
        (when found
          (send timer start delay-before-tip #t))))

    (define/public (dismiss!)
      (send timer stop)
      (when window
        (send window show #f)
        (set! window #f)))

    (define/public (open!)
      (match-define (tipped left top _ height shown) pointed)
      (define-values (screen-left screen-top)
        (send pointed-canvas client->screen (exact-round left) (exact-round top)))
      (define-values (inset-left inset-top) (get-display-left-top-inset))
      (set! window (new tip-window% [parent parent] [shown shown]))
      (define-values (x y)
        (place-of-tip (- screen-left inset-left) (- screen-top inset-top)
                      (+ (- screen-top inset-top) (exact-round height))
                      (send window get-width) (send window get-height) (current-screens)))
      (send window move x y)
      (send window show #t))))

(define tip-window%
  (class frame%
    (init-field shown)
    (define label (tip-text shown))
    (define keys (if (tip-shortcut shown) (shortcut-label (tip-shortcut shown)) ""))
    (define (measure text)
      (define-values (width height descent _space)
        (send (new bitmap-dc% [bitmap (make-bitmap 1 1)]) get-text-extent text normal-control-font #t))
      (values (exact-ceiling width) (exact-ceiling height) (- height descent)))
    (define-values (label-width height label-baseline) (measure label))
    (define-values (keys-width _height keys-baseline) (measure keys))
    (define full-width
      (+ (* 2 padding-x) label-width (if (zero? keys-width) 0 (+ between keys-width))))
    (define full-height (+ (* 2 padding-y) height))
    (super-new [label ""] [width full-width] [height full-height]
               [style '(no-resize-border no-caption float fullscreen-aux)])

    (define/public (paint dc)
      (send dc set-smoothing 'aligned)
      (send dc set-font normal-control-font)
      (send dc set-pen (popup-border-color) 1 'solid)
      (send dc set-brush (popup-background-color) 'solid)
      (send dc draw-rectangle 0 0 full-width full-height)
      (send dc set-text-foreground (text-color))
      (send dc draw-text label padding-x padding-y #t)
      (send dc set-text-foreground (mix (background-color) (text-color) 0.65))
      (send dc draw-text keys (- full-width padding-x keys-width) (+ padding-y (- label-baseline keys-baseline)) #t))
    (new canvas% [parent this] [style '(no-focus)] [paint-callback (λ (_canvas dc) (paint dc))]
         [min-width full-width] [min-height full-height])))

(module+ test
  (require rackunit)

  (test-case "a tip is below its button, above it at the bottom of the screen, and never past the side"
    (define screens (list (screen 0 0 1000 800)))
    (define (place left top)
      (call-with-values (λ () (place-of-tip left top (+ top 24) 200 30 screens)) list))
    (check-equal? (place 100 100) '(100 129))
    (check-equal? (place 900 100) '(800 129))
    (check-equal? (place 100 760) '(100 725))))
