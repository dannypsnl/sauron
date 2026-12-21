#lang racket/gui

(provide drawing-mixin)

(require framework
         racket/lazy-require
         "tips.rkt"
         "../theme.rkt")
(lazy-require ["pane-canvas.rkt" (make-painter make-pane-canvas)])

(define unavailable
  "This is drawn by Skia on the GPU, which does not work here.\n\n~a")

(define theme-preferences
  '(framework:standard-style-list:font-size framework:standard-style-list:font-name))
(define theme-colors
  '(framework:basic-canvas-background framework:default-text-color))

(define drawing-mixin
  (mixin (area-container-window<%>) ()
    (super-new)
    (inherit change-children get-top-level-window)

    (define painter #f)
    (define canvases '())
    (define panes '())
    (define tips (new tips% [parent (get-top-level-window)]))
    (define/public (get-tips) tips)
    (define/public (get-painter) painter)

    (abstract get-content add-canvases!)

    (define/public (open-drawing!)
      (unless painter
        (define content (get-content))
        (change-children (λ (_) (list content)))
        (with-handlers ([exn:fail? (λ (e) (show-unavailable! (exn-message e)))])
          (set! painter (make-painter))
          (when (null? canvases)
            (add-canvases!)))))

    (define/public (add-canvas! parent pane #:takes-focus? [takes-focus? #t]
                                #:on-double-click [double-click void] #:on-right-click [right-click void])
      (define canvas
        (make-pane-canvas parent pane (λ () painter) tips #:takes-focus? takes-focus?
                          #:on-error (λ (e) (queue-callback (λ () (show-unavailable! (exn-message e)))))
                          #:on-double-click double-click #:on-right-click right-click))
      (set! canvases (cons canvas canvases))
      (set! panes (cons pane panes))
      canvas)

    (define/public (redraw! canvas)
      (when (memq canvas canvases)
        (send canvas request-gpu-render)))
    (define/public (redraw-all!) (for-each (λ (canvas) (redraw! canvas)) canvases))
    (define/public (focus-on! canvas)
      (when (memq canvas canvases)
        (send canvas focus)))

    (define/public (close-drawing!)
      (send tips point-at! #f #f)
      (for ([pane (in-list panes)])
        (send pane forget-drawing!))
      (when painter
        (send painter close!))
      (set! painter #f))
    (define/public (close-canvases!)
      (for ([canvas (in-list canvases)])
        (send canvas close)
        (send (send canvas get-parent) change-children (λ (children) (remq canvas children))))
      (close-drawing!)
      (set!-values (canvases panes) (values '() '())))

    (define/public (show-unavailable! reason)
      (close-canvases!)
      (define explanation (new text:standard-style-list%))
      (send explanation auto-wrap #t)
      (send explanation insert (format unavailable reason))
      (send explanation lock #t)
      (change-children (λ (_) '()))
      (new themed-editor-canvas% [parent this] [editor explanation]
           [style '(no-border no-hscroll auto-vscroll)] [horizontal-inset 16] [vertical-inset 16]))

    (define (recolor! . _)
      (queue-callback
       (λ ()
         (when painter
           (close-drawing!)
           (set! painter (make-painter))
           (redraw-all!)))))
    (for ([name (in-list theme-colors)])
      (color-prefs:register-color-scheme-entry-change-callback name recolor! #t))
    (for ([name (in-list theme-preferences)])
      (preferences:add-callback name recolor! #t))))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "pane.rkt")

  (call-with-isolated-preferences
   (λ ()
     (define empty-pane%
       (class pane%
         (super-new [redraw void])
         (define/override (view) '())
         (define/override (viewport+content) (values 0 0))))

     (define drawn-panel%
       (class (drawing-mixin vertical-panel%)
         (super-new)
         (inherit add-canvas!)
         (define content (new vertical-panel% [parent this]))
         (define/override (get-content) content)
         (define/override (add-canvases!) (add-canvas! content (new empty-pane%)))))

     (test-case "a panel is drawn next to other widgets, a failure is told inside the panel"
       (define frame (new frame% [label ""]))
       (define panel (new drawn-panel% [parent frame]))
       (define neighbor (new message% [parent frame] [label "neighbor"]))
       (define content (send panel get-children))
       (check-false (send panel get-painter))
       (send panel open-drawing!)
       (check-not-false (send panel get-painter))
       (check-eq? (get-field parent (send panel get-tips)) frame)
       (send panel show-unavailable! "no Metal device")
       (check-false (send panel get-painter))
       (check-regexp-match #rx"no Metal device$" (send (send (first (send panel get-children)) get-editor) get-text))
       (check-equal? (send frame get-children) (list panel neighbor))
       (send panel open-drawing!)
       (check-equal? (send panel get-children) content)
       (send panel close-canvases!)
       (check-false (send panel get-painter))))))
