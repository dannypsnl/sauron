#lang racket/gui

(provide field-editor%
         field-canvas%
         boxed-text-left)

(require framework
         "../overlay.rkt"
         "../theme.rkt"
         "text-editor.rkt")

(define-values (box-margin box-top box-padding box-radius) (values 12 6 9 5))
(define boxed-text-left (+ box-margin box-padding))

(define (control-style-delta)
  (define delta (make-object style-delta% 'change-size (send normal-control-font get-point-size)))
  (send delta set-size-in-pixels-on (send normal-control-font get-size-in-pixels))
  (send delta set-delta-face (send normal-control-font get-face) (send normal-control-font get-family))
  (send delta set-delta-foreground (text-color))
  delta)

(define (line-height)
  (define-values (_width height _descent _space)
    (send (new bitmap-dc% [bitmap (make-bitmap 1 1)]) get-text-extent "Ag" normal-control-font))
  (exact-ceiling height))

(define field-editor%
  (class text-editor%
    (inherit auto-wrap default-style-name erase get-text insert last-position set-position set-style-list)
    (super-new)
    (auto-wrap #f)

    (define styles (new style-list%))
    (define style (send styles new-named-style (default-style-name) (send styles basic-style)))
    (define (recolor! . _) (send style set-delta (control-style-delta)))
    (recolor!)
    (set-style-list styles)
    (color-prefs:register-color-scheme-entry-change-callback
     'framework:default-text-color (λ _ (queue-callback recolor!)))

    (define/public (get-line) (string-trim (get-text)))
    (define/public (fill! text)
      (erase)
      (insert text)
      (set-position (last-position)))

    (define/public (insert-line! text start)
      (insert (string-normalize-spaces text #px"[\r\n]+") start))
    (define/override (do-paste start time)
      (insert-line! (send the-clipboard get-clipboard-string time) start))
    (define/override (do-paste-x-selection start time)
      (insert-line! (send the-x-selection-clipboard get-clipboard-string time) start))))

(define field-canvas%
  (class themed-editor-canvas%
    (init field-height)
    (init-field [boxed? #f] [on-blur void])
    (inherit get-dc get-client-size get-top-level-window has-focus? refresh)
    (super-new [style '(no-border hide-hscroll no-vscroll)]
               [horizontal-inset (if boxed? boxed-text-left box-margin)]
               [vertical-inset (quotient (- field-height (line-height)) 2)])

    (define/override (on-focus on?)
      (super on-focus on?)
      (when boxed? (refresh))
      (unless on?
        (queue-callback
         (λ () (unless (memq (send (get-top-level-window) get-focus-window) (list #f this)) (on-blur))))))

    (define/override (on-paint)
      (super on-paint)
      (define-values (client-width client-height) (get-client-size))
      (define-values (width height) (values (- client-width (* 2 box-margin)) (- client-height (* 2 box-top))))
      (define laid-out? (and (positive? width) (positive? height)))
      (when (and boxed? laid-out?)
        (define dc (get-dc))
        (send dc set-smoothing 'smoothed)
        (send dc set-brush "black" 'transparent)
        (send dc set-pen (if (has-focus?) highlight-tint (mix (background-color) (text-color) 0.2)) 1 'solid)
        (send dc draw-rounded-rectangle box-margin box-top width height box-radius)))))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "../test-screen.rkt")

  (isolate-preferences!)

  (test-case "pasted text stays in one line"
    (define field (new field-editor% [placeholder ""] [on-edit void]))
    (send field set-admin (new test-screen%))
    (send field fill! "~/")
    (send field insert-line! "two\nlines\r\n" 2)
    (check-equal? (send field get-text) "~/two lines"))

  (test-case "a field is told when another part of the window is used, not when another window is"
    (define focused #f)
    (define blurs 0)
    (define frame (new (class frame% (super-new [label ""]) (define/override (get-focus-window) focused))))
    (define canvas
      (new field-canvas% [parent frame] [editor (new field-editor% [placeholder ""] [on-edit void])] [field-height 30]
           [on-blur (λ () (set! blurs (add1 blurs)))]))
    (define (leave-for! window)
      (set! focused window)
      (send canvas on-focus #f)
      (let handle-events () (when (yield) (handle-events))))
    (leave-for! #f)
    (leave-for! canvas)
    (check-equal? blurs 0)
    (leave-for! (new canvas% [parent frame]))
    (check-equal? blurs 1)))
