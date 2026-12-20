#lang racket/gui

(provide add-history-items!
         add-history-buttons!)

(require "history.rkt"
         "shortcuts.rkt"
         "../drawing/shortcut.rkt"
         "../drawing/small-button.rkt")

(struct way (label key points possible? go!))
(define back (way "Back" back-key '((11 . 7) (6 . 12) (11 . 17)) can-go-back? go-back!))
(define forward (way "Forward" forward-key '((13 . 7) (18 . 12) (13 . 17)) can-go-forward? go-forward!))

(define (add-history-items! menu)
  (for ([to (in-list (list back forward))])
    (new way-item% [parent menu] [to to])))

(define (add-history-buttons! row)
  (define buttons
    (new horizontal-pane% [parent row] [stretchable-width #f] [stretchable-height #f]))
  (for ([to (in-list (list back forward))])
    (new way-button% [parent buttons] [to to]))
  buttons)

(define way-item%
  (class menu-item%
    (init-field to)
    (define-values (key prefix) (menu-shortcut (way-key to)))
    (super-new [label (way-label to)] [callback (λ (_item _event) ((way-go! to)))]
               [shortcut key] [shortcut-prefix prefix])
    (inherit enable)
    (define/public (history-changed!) (enable ((way-possible? to))))
    (history-changed!)
    (watch-history! this)))

(define way-button%
  (class small-button%
    (init to)
    (match-define (way label key points possible? go!) to)
    (match-define (list start (and point (cons x y)) end) points)
    (super-new [label label] [key key] [possible? possible?] [act! go!]
               [lines (list (list start point) (list point end) (list point (cons (- small-button-size x) y)))])
    (inherit refresh)
    (define/public (history-changed!) (refresh))
    (watch-history! this)))

(module+ test
  (require framework
           rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define code (new text%))
  (send code insert (string-append* (make-list 50 "x ")))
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
  (add-history-items! menu)
  (match-define (list back-item forward-item) (send menu get-items))
  (match-define (list back-button forward-button)
    (send (add-history-buttons! (new horizontal-panel% [parent (send frame get-area-container)])) get-children))

  (define (choose! item) (send item command (new control-event% [event-type 'menu])))
  (define (click! button)
    (for ([kind '(enter left-down left-up leave)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12]))))
  (define (darkest button)
    (define bitmap (make-bitmap small-button-size small-button-size #f))
    (send button paint (new bitmap-dc% [bitmap bitmap]))
    (define pixels (make-bytes (* 4 small-button-size small-button-size)))
    (send bitmap get-argb-pixels 0 0 small-button-size small-button-size pixels)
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
      (send code set-position 6)
      (jump! 40)
      (jump! 80)
      (go-back)
      (check-equal? (caret) 40)
      (go-back)
      (check-equal? (caret) 6)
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

  (test-case "the menu shows the keys"
    (define command (if (eq? (system-type 'os) 'macosx) 'cmd 'ctl))
    (check-equal? (for/list ([item (send menu get-items)])
                    (list (send item get-label) (send item get-shortcut) (send item get-shortcut-prefix)))
                  `(("Back" #\b (shift ,command))
                    ("Forward" #\j (shift ,command)))))

  (send (group:get-the-frame-group) remove-frame frame))
