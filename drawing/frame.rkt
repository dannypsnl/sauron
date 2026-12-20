#lang racket/gui

(provide drawn-frame%)

(require framework
         racket/lazy-require
         "shortcut.rkt"
         "tips.rkt"
         "../theme.rkt")
(lazy-require ["pane-canvas.rkt" (make-painter make-pane-canvas)])

(define unavailable
  "This window is drawn by Skia on the GPU, which does not work here.\n\n~a")

(define theme-preferences
  '(framework:standard-style-list:font-size framework:standard-style-list:font-name))
(define theme-colors
  '(framework:basic-canvas-background framework:default-text-color))

(define close-window (shortcut #\w #:command? #t))
(define escape (shortcut 'escape))

(define drawn-frame%
  (class frame%
    (super-new)
    (inherit show iconize is-iconized? change-children)

    (define painter #f)
    (define canvases '())
    (define panes '())
    (define tips (new tips% [parent this]))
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
            (add-canvases!))))
      (when (is-iconized?)
        (iconize #f)))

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

    (define (close-painter!)
      (send tips point-at! #f #f)
      (for ([pane (in-list panes)])
        (send pane forget-drawing!))
      (when painter
        (send painter close!))
      (set! painter #f))
    (define/public (close-canvases!)
      (for ([canvas (in-list canvases)])
        (send canvas close)
        (send (send canvas get-parent) delete-child canvas))
      (close-painter!)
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
           (close-painter!)
           (set! painter (make-painter))
           (redraw-all!)))))
    (for ([name (in-list theme-colors)])
      (color-prefs:register-color-scheme-entry-change-callback name recolor! #t))
    (for ([name (in-list theme-preferences)])
      (preferences:add-callback name recolor! #t))

    (define/augment (on-close)
      (inner (void) on-close)
      (close-painter!))
    (define/public (dismiss!)
      (send this on-close)
      (show #f))

    (define/public (press-key! _receiver _event) #f)
    (define/override (on-subwindow-char receiver event)
      (send tips dismiss!)
      (cond
        [(press-key! receiver event) #t]
        [(or (pressed? escape event) (pressed? close-window event)) (dismiss!) #t]
        [else (super on-subwindow-char receiver event)]))
    (define/override (on-activate active?)
      (super on-activate active?)
      (unless active?
        (send tips dismiss!)))))
