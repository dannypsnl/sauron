#lang racket/gui

(provide drawn-frame%)

(require "mixin.rkt"
         "shortcut.rkt")

(define close-window (shortcut #\w #:command? #t))
(define escape (shortcut 'escape))

(define drawn-frame%
  (class (drawing-mixin frame%)
    (super-new)
    (inherit show iconize is-iconized? close-drawing! get-tips)

    (define/override (open-drawing!)
      (super open-drawing!)
      (when (is-iconized?)
        (iconize #f)))

    (define/augment (on-close)
      (inner (void) on-close)
      (close-drawing!))
    (define/public (dismiss!)
      (send this on-close)
      (show #f))

    (define/public (press-key! _receiver _event) #f)
    (define/override (on-subwindow-char receiver event)
      (send (get-tips) dismiss!)
      (cond
        [(press-key! receiver event) #t]
        [(or (pressed? escape event) (pressed? close-window event)) (dismiss!) #t]
        [else (super on-subwindow-char receiver event)]))
    (define/override (on-activate active?)
      (super on-activate active?)
      (unless active?
        (send (get-tips) dismiss!)))))
