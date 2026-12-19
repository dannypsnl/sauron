#lang racket/gui
(provide completion-menu-mixin)
(require framework
         "overlay.rkt")

(define completion-menu-mixin
  (mixin (text:autocomplete<%> text:basic<%>) ()
    (super-new)

    (define/override (get-autocomplete-border-color) (popup-border-color))
    (define/override (get-autocomplete-background-color) (popup-background-color))
    (define/override (get-autocomplete-selected-color) (popup-selected-color))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (define foreground (send dc get-text-foreground))
      (unless before?
        (send dc set-text-foreground (text-color)))
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (send dc set-text-foreground foreground))))

(module+ test
  (require rackunit
           "test-screen.rkt")

  (define lines-beyond-the-window (make-string 40 #\newline))
  (define (painted-menu)
    (define editor
      (new (class (completion-menu-mixin racket:text%)
             (super-new)
             (define/override (get-all-words) '("string-append" "string-copy")))))
    (define code "(string-")
    (send editor insert (string-append code lines-beyond-the-window))
    (send editor set-admin (new test-screen%))
    (let wait-for-coloring ()
      (unless (send editor is-lexer-valid?)
        (sleep/yield 0.01)
        (wait-for-coloring)))
    (send editor set-position (string-length code))
    (send editor auto-complete)
    (send editor refresh 0 0 400 300 'no-caret (background-color))
    (define-values (width height) (values 200 80))
    (define pixels (make-bytes (* 4 width height)))
    (send (send (send editor get-dc) get-bitmap) get-argb-pixels 0 0 width height pixels)
    pixels)
  (define (contains-color? pixels color)
    (define wanted (bytes 255 (send color red) (send color green) (send color blue)))
    (for/or ([i (in-range 0 (bytes-length pixels) 4)])
      (equal? (subbytes pixels i (+ i 4)) wanted)))

  (test-case "the menu uses the colors of sauron's popups"
    (define menu (painted-menu))
    (for ([color (list (popup-border-color) (popup-background-color) (popup-selected-color))])
      (check-true (contains-color? menu color))))

  (test-case "the text in the menu has the color of plain text, not of the code"
    (check-true (contains-color? (painted-menu) (text-color)))))
