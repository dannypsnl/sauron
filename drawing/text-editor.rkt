#lang racket/gui

(provide text-editor%)

(require framework
         "../overlay.rkt"
         "shortcut.rkt")

(define select-all-key (shortcut #\a #:command? #t))
(define undo-key (shortcut #\z #:command? #t))
(define redo-key (shortcut #\z #:command? #t #:shift? #t))
(define cut-key (shortcut #\x #:command? #t))
(define copy-key (shortcut #\c #:command? #t))
(define paste-key (shortcut #\v #:command? #t))

(define text-editor%
  (class (text:foreground-color-mixin text:keymap%)
    (init-field placeholder on-edit)
    (inherit last-position auto-wrap set-max-undo-history get-style-list default-style-name
             invalidate-bitmap-cache select-all undo redo cut copy paste)
    (super-new)
    (auto-wrap #t)
    (set-max-undo-history 'forever)

    (define/override (on-char event)
      (cond
        [(pressed? select-all-key event) (select-all)]
        [(pressed? undo-key event) (undo)]
        [(pressed? redo-key event) (redo)]
        [(pressed? cut-key event) (cut)]
        [(pressed? copy-key event) (copy)]
        [(pressed? paste-key event) (paste)]
        [(plain-character? event) (on-default-char event)]
        [else (super on-char event)]))

    (define/override (on-default-char event)
      (define key (send event get-key-code))
      (unless (and (char? key) (char-graphic? key) (not (plain-character? event)))
        (super on-default-char event)))

    (define/augment (after-insert start length)
      (inner (void) after-insert start length)
      (when (= length (last-position))
        (invalidate-bitmap-cache 0 0 'display-end 'display-end))
      (on-edit))
    (define/augment (after-delete start length)
      (inner (void) after-delete start length)
      (on-edit))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and before? (zero? (last-position)))
        (define-values (font color mode)
          (values (send dc get-font) (send dc get-text-foreground) (send dc get-text-mode)))
        (send dc set-text-mode 'transparent)
        (send dc set-font (send (send (get-style-list) find-named-style (default-style-name)) get-font))
        (send dc set-text-foreground (mix (background-color) (text-color) 0.4))
        (send dc draw-text placeholder dx dy #t)
        (send dc set-text-mode mode)
        (send dc set-font font)
        (send dc set-text-foreground color)))))

(module+ test
  (require rackunit
           "../test-screen.rkt")

  (define (open-editor #:on-edit [on-edit void])
    (define editor (new text-editor% [placeholder "Commit message…"] [on-edit on-edit]))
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
    (check-equal? (send editor get-text) "don't (stop) \"now\" 中文"))

  (test-case "cmd+a selects all, cmd+shift+z redoes, other shortcuts type nothing"
    (define editor (open-editor))
    (define mac? (eq? (system-type 'os) 'macosx))
    (define (press! key #:shift? [shift? #f])
      (send editor on-char
            (new key-event% [key-code key] [shift-down shift?] [meta-down mac?] [control-down (not mac?)])))
    (type! editor "one")
    (press! #\z)
    (check-equal? (send editor get-text) "")
    (press! #\z #:shift? #t)
    (press! #\5)
    (check-equal? (send editor get-text) "one")
    (press! #\a)
    (check-equal? (list (send editor get-start-position) (send editor get-end-position)) '(0 3))))
