#lang racket/gui

(provide terminal-frame-mixin)

(require framework
         "button.rkt"
         "panel.rkt")

(define share-key 'sauron:terminal-share)
(preferences:set-default share-key 1/3 (λ (share) (and (rational? share) (< 0 share 1))))

(define code-above-terminal%
  (class panel:vertical-dragable%
    (inherit get-percentages)
    (super-new)
    (define/augment (get-default-percentages count)
      (define share (preferences:get share-key))
      (if (= count 2) (list (- 1 share) share) (build-list count (λ (_) (/ count)))))
    (define/augment (after-percentage-change)
      (define shares (get-percentages))
      (when (= (length shares) 2)
        (preferences:set share-key (second shares)))
      (inner (void) after-percentage-change))))

(define (terminal-frame-mixin frame% #:panel% [terminal-panel% terminal-panel%])
  (class frame%
    (inherit get-show-menu)
    (define area #f)
    (define code #f)
    (define terminal #f)
    (super-new)

    (define/public (get-terminal) terminal)
    (define/public (add-terminal-button! parent)
      (new terminal-button% [parent parent] [toggle! (λ () (toggle-terminal!))]))

    (define/private (shown?)
      (and terminal (memq terminal (send area get-children)) #t))
    (define/private (show-terminal!)
      (unless terminal
        (set! terminal
              (new terminal-panel% [parent area] [style '(deleted)] [leave! (λ () (hide-terminal!))])))
      (send area change-children (λ (_) (list code terminal)))
      (send terminal open!))
    (define/private (hide-terminal!)
      (when (shown?)
        (send terminal rest!)
        (send area change-children (λ (_) (list code)))
        (send this focus-code!)))
    (define/public (toggle-terminal!)
      (if (shown?) (hide-terminal!) (show-terminal!)))

    (define/override (on-subwindow-char receiver event)
      (or (and (shown?) (send terminal press-key! receiver event))
          (super on-subwindow-char receiver event)))
    (define/augment (on-close)
      (inner (void) on-close)
      (when terminal
        (send terminal close!)))

    (define/override (get-definitions/interactions-panel-parent)
      (set! area (new code-above-terminal% [parent (super get-definitions/interactions-panel-parent)]))
      (set! code (new vertical-panel% [parent area]))
      (add-terminal-items! (get-show-menu) this #:toggle! (λ () (toggle-terminal!)) #:shown? (λ () (shown?)))
      code)))

(module+ test
  (require rackunit
           "../test-preferences.rkt")
  (call-with-isolated-preferences
   (λ ()
     (define calls '())
     (define (note! call) (set! calls (append calls (list call))))
     (define (calls-of act!)
       (set! calls '())
       (act!)
       calls)

     (define noting-panel%
       (class vertical-panel%
         (init-field leave!)
         (super-new)
         (define/public (open!) (note! 'open))
         (define/public (rest!) (note! 'rest))
         (define/public (close!) (note! 'close))
         (define/public (press-key! _receiver event) (eqv? (send event get-key-code) #\a))))
     (define frame
       (new (terminal-frame-mixin
             #:panel% noting-panel%
             (class frame%
               (super-new [label ""])
               (define view (new menu% [label "View"] [parent (new menu-bar% [parent this])]))
               (define/public (get-show-menu) view)
               (define/public (get-definitions/interactions-panel-parent) (new vertical-panel% [parent this]))
               (define/public (focus-code!) (note! 'code))
               (define/override (on-subwindow-char _receiver _event) (note! 'frame) #t)
               (send this get-definitions/interactions-panel-parent)))))
     (define (press! key) (send frame on-subwindow-char frame (new key-event% [key-code key])))

     (test-case "the terminal opens below the code and hides again, hidden it gets no keys"
       (check-false (send frame get-terminal))
       (check-equal? (calls-of (λ () (send frame toggle-terminal!) (press! #\a) (press! #\b))) '(open frame))
       (define terminal (send frame get-terminal))
       (check-true (send terminal is-shown?))
       (check-equal? (calls-of (λ () (send frame toggle-terminal!) (press! #\a))) '(rest code frame))
       (check-false (send terminal is-shown?))
       (send frame toggle-terminal!)
       (check-eq? (send frame get-terminal) terminal))

     (test-case "the terminal hides when its shell ends, and is closed with the window"
       (check-equal? (calls-of (get-field leave! (send frame get-terminal))) '(rest code))
       (check-equal? (calls-of (λ () (send frame on-close))) '(close))))))
