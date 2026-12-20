#lang racket/gui

(provide tab-row%)

(require "controls.rkt")

(define tab-row%
  (class horizontal-panel%
    (super-new [stretchable-height #f] [alignment '(left bottom)])

    (define arrows #f)
    (set! arrows (add-history-buttons! this))

    (define/override (change-children choose)
      (super change-children
             (λ (children)
               (define chosen (choose children))
               (if arrows (cons arrows (remq arrows chosen)) chosen))))

    (define/public (take-tabs! panel)
      (for ([child (in-list (send panel get-children))] #:when (is-a? child tab-panel%))
        (send child reparent this)))))

(module+ test
  (require rackunit)

  (define frame (new frame% [label ""]))
  (define row (new tab-row% [parent frame]))
  (define code (new vertical-panel% [parent frame]))
  (define tabs (new tab-panel% [parent code] [choices '("a" "b")] [style '(no-border)] [stretchable-height #f]))
  (define canvas (new canvas% [parent code]))
  (define arrows (first (send row get-children)))

  (test-case "the arrows are there without tabs"
    (check-equal? (send row get-children) (list arrows)))

  (test-case "the tabs move to the right of the arrows, the code stays below"
    (send row take-tabs! code)
    (check-equal? (send row get-children) (list arrows tabs))
    (check-equal? (send code get-children) (list canvas)))

  (test-case "hiding the tabs and showing them first keeps the arrows first"
    (send (send tabs get-parent) change-children (λ (children) (remq tabs children)))
    (check-equal? (send row get-children) (list arrows))
    (send row change-children (λ (children) (cons tabs children)))
    (check-equal? (send row get-children) (list arrows tabs))))
