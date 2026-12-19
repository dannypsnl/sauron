#lang racket/gui

(provide current-screens
         (struct-out screen))

(struct screen (left top width height))

(define (current-screens)
  (for*/list ([monitor (in-range (get-display-count))])
    (define-values (left top) (get-display-left-top-inset #:monitor monitor))
    (define-values (width height) (get-display-size #:monitor monitor))
    (screen (- left) (- top) width height)))
