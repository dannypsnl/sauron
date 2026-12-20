#lang racket/gui

(provide tab-row%)

(require "controls.rkt"
         "shortcuts.rkt"
         "../drawing/small-button.rkt")

(define tab-row%
  (class horizontal-panel%
    (init-field toggle-side-panel!)
    (super-new [stretchable-height #f] [alignment '(left bottom)])

    (define buttons #f)
    (define end #f)
    (set! buttons (new horizontal-pane% [parent this] [stretchable-width #f] [stretchable-height #f]))
    (new small-button% [parent buttons] [label "Show/Hide Side Panel"] [key side-panel-key]
         [lines '(((6 . 7) (18 . 7)) ((6 . 12) (18 . 12)) ((6 . 17) (18 . 17)))]
         [act! toggle-side-panel!])
    (add-history-buttons! buttons)
    (set! end (new horizontal-pane% [parent this] [alignment '(right bottom)] [stretchable-height #f]))
    (define/public (get-end) end)

    (define/override (change-children choose)
      (super change-children
             (λ (children)
               (define chosen (choose children))
               (if end (in-order chosen) chosen))))
    (define/private (in-order children)
      (define tabs (remq* (list buttons end) children))
      (send end stretchable-width (null? tabs))
      (append (list buttons) tabs (list end)))

    (define/public (take-tabs! panel)
      (for ([child (in-list (send panel get-children))])
        (cond
          [(is-a? child tab-panel%) (send child reparent this)]
          [(is-a? child area-container<%>) (take-tabs! child)]))
      (change-children values))))

(module+ test
  (require rackunit)

  (define toggled 0)
  (define frame (new frame% [label ""]))
  (define row (new tab-row% [parent frame] [toggle-side-panel! (λ () (set! toggled (add1 toggled)))]))
  (define below (new vertical-panel% [parent frame]))
  (define code (new vertical-panel% [parent below]))
  (define tabs (new tab-panel% [parent code] [choices '("a" "b")] [style '(no-border)] [stretchable-height #f]))
  (define canvas (new canvas% [parent code]))
  (match-define (list buttons end) (send row get-children))

  (test-case "without tabs the buttons are at the left and the rest reaches the right side"
    (check-equal? (send row get-children) (list buttons end))
    (check-true (send end stretchable-width)))

  (test-case "the tabs move between the buttons and the right end, also from a panel inside another, the code stays below"
    (send row take-tabs! below)
    (check-equal? (send row get-children) (list buttons tabs end))
    (check-false (send end stretchable-width))
    (check-equal? (send code get-children) (list canvas)))

  (test-case "hiding the tabs and showing them first keeps the order"
    (send (send tabs get-parent) change-children (λ (children) (remq tabs children)))
    (check-equal? (send row get-children) (list buttons end))
    (send row change-children (λ (children) (cons tabs children)))
    (check-equal? (send row get-children) (list buttons tabs end)))

  (test-case "a click on the three lines shows or hides the side panel"
    (define lines (first (send buttons get-children)))
    (for ([kind '(enter left-down left-up leave)])
      (send lines on-event (new mouse-event% [event-type kind] [x 12] [y 12])))
    (check-equal? toggled 1)))
