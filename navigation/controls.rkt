#lang racket/gui

(provide add-navigation-items!
         add-history-buttons!)

(require "history.rkt"
         "shortcuts.rkt"
         "window.rkt"
         "../drawing/layout.rkt"
         "../drawing/shortcut.rkt"
         "../drawing/tips.rkt")

(struct way (label key points possible? go!))
(define back (way "Back" back-key '((11 . 7) (6 . 12) (11 . 17)) can-go-back? go-back!))
(define forward (way "Forward" forward-key '((13 . 7) (18 . 12) (13 . 17)) can-go-forward? go-forward!))

(define size 24)

(define (add-item! menu label key act! #:class [item% menu-item%])
  (define-values (shortcut prefix) (menu-shortcut key))
  (new item% [parent menu] [label label] [callback (λ (_item _event) (act!))]
       [shortcut shortcut] [shortcut-prefix prefix]))

(define (add-navigation-items! menu)
  (add-item! menu "Go to Definition or File…" toggle-window-key show-navigation-window)
  (for ([to (in-list (list back forward))])
    (define way-item%
      (class menu-item%
        (super-new)
        (inherit enable)
        (define/public (history-changed!) (enable ((way-possible? to))))
        (history-changed!)
        (watch-history! this)))
    (add-item! menu (way-label to) (way-key to) (way-go! to) #:class way-item%)))

(define (add-history-buttons! toolbar)
  (define buttons
    (new horizontal-pane% [parent toolbar] [stretchable-width #f] [stretchable-height #f]))
  (define tips (new tips% [parent (send toolbar get-top-level-window)]))
  (for ([to (in-list (list back forward))])
    (new way-button% [parent buttons] [to to] [tips tips]))
  (send toolbar change-children (λ (children) (cons buttons (remq buttons children)))))

(define way-button%
  (class canvas%
    (init-field to tips)
    (super-new [style '(transparent no-focus)] [min-width size] [min-height size]
               [stretchable-width #f] [stretchable-height #f])
    (inherit get-dc refresh)

    (define hovered? #f)
    (define pressed? #f)
    (define/private (possible?) ((way-possible? to)))
    (define/public (history-changed!) (refresh))
    (watch-history! this)

    (define/override (on-event event)
      (case (send event get-event-type)
        [(enter)
         (set! hovered? #t)
         (send tips point-at! this (tipped 0 0 size size (tip (way-label to) (way-key to))))]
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
           ((way-go! to)))])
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
        (send dc draw-rounded-rectangle 1 1 (- size 2) (- size 2) 4))
      (send dc set-pen (new pen% [color (faded (if (possible?) 0.8 0.25))] [width 1.6] [cap 'round]))
      (match-define (list start (and tip-of-arrow (cons tip-x tip-y)) end) (way-points to))
      (send dc draw-lines (list start tip-of-arrow))
      (send dc draw-lines (list tip-of-arrow end))
      (send dc draw-line tip-x tip-y (- size tip-x) tip-y))))

(module+ test
  (require framework
           rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)
  (preferences:set-default 'current-project #f (λ (_) #t))

  (define code (new text%))
  (send code insert (make-string 100 #\x))
  (define tab
    (new (class object%
           (super-new)
           (define/public (get-defs) code))))
  (define frame
    (new (class frame:text%
           (super-new)
           (define/override (show on?) (void))
           (define/public (get-current-tab) tab)
           (define/public (get-tabs) (list tab))
           (define/public (change-to-tab _tab) (void)))))
  (send (group:get-the-frame-group) set-active-frame frame)
  (define (caret) (send code get-start-position))
  (define (jump! position)
    (remembering-place (λ () (send code set-position position))))

  (define menu (new menu% [parent (send frame get-menu-bar)] [label "View"]))
  (add-navigation-items! menu)
  (match-define (list window-item back-item forward-item) (send menu get-items))
  (define toolbar (new horizontal-panel% [parent (send frame get-area-container)]))
  (define save-button (new button% [parent toolbar] [label "Save"]))
  (add-history-buttons! toolbar)
  (match-define (list back-button forward-button) (send (first (send toolbar get-children)) get-children))

  (define (choose! item) (send item command (new control-event% [event-type 'menu])))
  (define (click! button)
    (for ([kind '(enter left-down left-up leave)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12]))))
  (define (darkest button)
    (define bitmap (make-bitmap size size #f))
    (send button paint (new bitmap-dc% [bitmap bitmap]))
    (define pixels (make-bytes (* 4 size size)))
    (send bitmap get-argb-pixels 0 0 size size pixels)
    (for/fold ([darkest 255]) ([red (in-bytes pixels 1 #f 4)]) (min darkest red)))
  (define (greyed-out? button) (> (darkest button) 128))
  (define (usable)
    (for/list ([name '(back forward)] [button (list back-button forward-button)] [item (list back-item forward-item)]
               #:when (begin
                        (check-equal? (greyed-out? button) (not (send item is-enabled?)))
                        (send item is-enabled?)))
      name))

  (test-case "the buttons and the menu go where the jumps were"
    (for ([go-back (list (λ () (click! back-button)) (λ () (choose! back-item)))]
          [go-forward (list (λ () (click! forward-button)) (λ () (choose! forward-item)))])
      (send code set-position 5)
      (jump! 40)
      (jump! 80)
      (go-back)
      (check-equal? (caret) 40)
      (go-back)
      (check-equal? (caret) 5)
      (go-forward)
      (go-forward)
      (check-equal? (caret) 80)
      (go-back)
      (go-back)))

  (test-case "the buttons and the menu are greyed out when there is nowhere to go"
    (let empty-history! ()
      (when (can-go-back?) (go-back!) (empty-history!)))
    (jump! 10)
    (jump! 20)
    (go-back!)
    (check-equal? (usable) '(back forward))
    (go-back!)
    (check-equal? (usable) '(forward))
    (define before (caret))
    (click! back-button)
    (check-equal? (caret) before)
    (go-forward!)
    (go-forward!)
    (check-equal? (usable) '(back)))

  (test-case "the buttons are the first in the toolbar"
    (check-eq? (last (send toolbar get-children)) save-button))

  (test-case "the menu shows the keys"
    (define command (if (eq? (system-type 'os) 'macosx) 'cmd 'ctl))
    (check-equal? (for/list ([item (send menu get-items)])
                    (list (send item get-label) (send item get-shortcut) (send item get-shortcut-prefix)))
                  `(("Go to Definition or File…" #\b (,command))
                    ("Back" #\b (shift ,command))
                    ("Forward" #\j (shift ,command)))))

  (test-case "the menu opens the window to go to a definition or a file"
    (define (opened)
      (findf (λ (window) (equal? (send window get-label) "Go to Definition or File")) (get-top-level-windows)))
    (check-false (opened))
    (choose! window-item)
    (define window (opened))
    (check-not-false window)
    (send window dismiss!)
    (send window close-canvases!))

  (send (group:get-the-frame-group) remove-frame frame))
