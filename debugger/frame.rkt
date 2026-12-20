#lang racket/gui

(provide debugger-frame-mixin)

(require framework
         "drracket-session.rkt"
         "panel.rkt")

(define shown-key 'sauron:debugger-shown?)
(define share-key 'sauron:debugger-share)
(preferences:set-default shown-key #f boolean?)
(preferences:set-default share-key 1/4 (λ (share) (and (rational? share) (< 0 share 1))))

(define one-above-other%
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

(define ((debugger-frame-mixin in-module-language?) frame%)
  (if (has-debugger? frame%) (with-panel frame% in-module-language?) frame%))

(define (with-panel frame% in-module-language?)
  (class frame%
    (inherit get-current-tab get-show-menu)
    (define area #f)
    (define editors #f)
    (define panel #f)
    (define item #f)
    (super-new)

    (define/public (get-debugger-panel) panel)
    (define (shown?) (and panel (memq panel (send area get-children)) #t))

    (define/override (get-definitions/interactions-panel-parent)
      (set! area (new one-above-other% [parent (super get-definitions/interactions-panel-parent)]))
      (set! editors (new vertical-panel% [parent area]))
      (set! item
            (new checkable-menu-item% [parent (get-show-menu)] [label "Debugger"]
                 [callback (λ (_item _event) (if (shown?) (hide-debugger!) (show-debugger!)))]))
      (set! panel
            (new debugger-panel% [parent area] [style '(deleted)]
                 [session (new drracket-session% [frame this] [in-module-language? in-module-language?])]))
      editors)

    (define/public (show-debugger!)
      (preferences:set shown-key #t)
      (send this hide-debug)
      (send area change-children (λ (_) (list editors panel)))
      (send item check #t)
      (send panel open!))
    (define/public (hide-debugger!)
      (preferences:set shown-key #f)
      (send panel rest!)
      (send area change-children (λ (_) (list editors)))
      (send item check #f)
      (when (send (get-current-tab) debug?)
        (send this show-debug)
        (show-selected-call!)))

    (define (show-selected-call!)
      (define tab (get-current-tab))
      (when (pair? (send tab get-stack-frames))
        (send this register-stack-frames (send tab get-stack-frames) #f)
        (send this register-vars (list-ref (send tab get-stack-frames) (send tab get-frame-num)))))
    (define/override (show-debug)
      (unless (shown?) (super show-debug)))
    (define/override (register-vars mark)
      (unless (shown?) (super register-vars mark)))

    (define/override (show on?)
      (super show on?)
      (when on?
        (queue-callback (λ () (open-if-chosen!)) #f)))
    (define (open-if-chosen!)
      (when (and (preferences:get shown-key) (send this is-shown?) (not (shown?)))
        (show-debugger!)))
    (define/augment (on-close)
      (inner (void) on-close)
      (send panel close!))))

(module+ test
  (require rackunit
           "../test-preferences.rkt")
  (isolate-preferences!)

  (define own-view-shown? #f)
  (define tab
    (new (class object%
           (super-new)
           (define/public (debug?) #t)
           (define/public (get-break-status) #f)
           (define/public (get-stack-frames) #f)
           (define/public (is-running?) #f)
           (define/public (get-breakpoints) (make-hash))
           (define/public (get-defs) definitions))))
  (define definitions (new text%))
  (define plain-frame%
    (class frame%
      (super-new [label ""] [width 800] [height 500])
      (define view (new menu% [label "View"] [parent (new menu-bar% [parent this])]))
      (define/public (get-show-menu) view)
      (define/public (get-definitions/interactions-panel-parent) (new vertical-panel% [parent this]))
      (define/public (get-current-tab) tab)
      (define/public (get-tabs) (list tab))
      (define button (new button% [label "Debug"] [parent this]))
      (define/public (get-debug-button) button)
      (define/public (get-step-button) button)
      (define/public (show-debug) (set! own-view-shown? #t))
      (define/public (hide-debug) (set! own-view-shown? #f))
      (define/public (register-vars _mark) (void))
      (get-definitions/interactions-panel-parent)))
  (define (call-with-frame use)
    (define frame (new ((debugger-frame-mixin (λ (_) #t)) plain-frame%)))
    (define item (first (send (send frame get-show-menu) get-items)))
    (send frame show #t)
    (dynamic-wind void
                  (λ () (use frame (send frame get-debugger-panel) (λ () (send item command (new control-event% [event-type 'menu])))))
                  (λ ()
                    (send frame on-close)
                    (send frame show #f))))

  (test-case "View | Debugger opens and hides the panel, DrRacket's own view takes its place"
    (call-with-frame
     (λ (frame panel choose!)
       (check-false (send panel is-shown?))
       (choose!)
       (check-true (send panel is-shown?))
       (send frame show-debug)
       (check-false own-view-shown?)
       (choose!)
       (check-false (send panel is-shown?))
       (check-true own-view-shown?))))

  (test-case "a hidden panel stays hidden when DrRacket brings its window to the front"
    (call-with-frame
     (λ (frame panel choose!)
       (choose!)
       (send frame show #t)
       (choose!)
       (sleep/yield 0.2)
       (check-false (send panel is-shown?)))))

  (test-case "an open panel is open again in the next window"
    (call-with-frame (λ (_frame _panel choose!) (choose!)))
    (call-with-frame
     (λ (_frame panel _choose!)
       (sleep/yield 0.3)
       (check-true (send panel is-shown?)))))

  (test-case "a DrRacket without its debugger keeps its frame"
    (check-eq? ((debugger-frame-mixin (λ (_) #t)) frame%) frame%)))
