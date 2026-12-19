#lang racket/gui

(provide message-editor%)

(require framework
         "../overlay.rkt")

(define placeholder "Commit message…")

(define message-editor%
  (class (text:foreground-color-mixin text:keymap%)
    (init-field on-edit)
    (inherit last-position auto-wrap set-max-undo-history on-default-char get-style-list)
    (super-new)
    (auto-wrap #t)
    (set-max-undo-history 'forever)

    (define/override (on-char event)
      (if (plain-character? event)
          (on-default-char event)
          (super on-char event)))

    (define/augment (after-insert start length)
      (inner (void) after-insert start length)
      (on-edit))
    (define/augment (after-delete start length)
      (inner (void) after-delete start length)
      (on-edit))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and before? (zero? (last-position)))
        (define-values (font color) (values (send dc get-font) (send dc get-text-foreground)))
        (send dc set-font (send (send (get-style-list) find-named-style "Standard") get-font))
        (send dc set-text-foreground (mix (background-color) (text-color) 0.4))
        (send dc draw-text placeholder dx dy #t)
        (send dc set-font font)
        (send dc set-text-foreground color)))))

(module+ test
  (require rackunit
           "../test-screen.rkt")

  (define (open-editor #:on-edit [on-edit void])
    (define editor (new message-editor% [on-edit on-edit]))
    (send editor set-admin (new test-screen%))
    editor)
  (define (type! editor text)
    (for ([char text]) (send editor on-char (new key-event% [key-code char]))))

  (test-case "prose is kept as typed, whatever keys are bound to for code"
    (define user-keys (new keymap%))
    (for ([key '("(" "\"" "space")])
      (send user-keys add-function key void)
      (send user-keys map-function key key))
    (define editor (open-editor))
    (send (send editor get-keymap) chain-to-keymap user-keys #t)
    (type! editor "don't (stop) \"now\" 中文")
    (check-equal? (send editor get-text) "don't (stop) \"now\" 中文")))
