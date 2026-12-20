#lang racket/gui
(provide preview%)
(require framework
         "model.rkt"
         "../overlay.rkt")

(define-values (left-of-number right-of-number) (values 12 14))

(define preview%
  (class racket:text%
    (define loading? #f)
    (define shown "")
    (define marks '())
    (define selected #f)
    (inherit erase insert begin-edit-sequence end-edit-sequence set-position get-start-position
             position-line line-location position-location get-admin scroll-editor-to
             get-padding set-padding get-visible-line-range last-line invalidate-bitmap-cache set-max-undo-history auto-wrap hide-caret)
    (super-new)
    (set-max-undo-history 0)
    (auto-wrap #f)
    (hide-caret #t)

    (define/override (get-keymaps) (list (keymap:get-editor)))
    (define/augment (can-insert? start length)
      (and loading? (inner #t can-insert? start length)))
    (define/augment (can-delete? start length)
      (and loading? (inner #t can-delete? start length)))

    (define/public (show! new)
      (define text (if new (code-text new) ""))
      (begin-edit-sequence #f #f)
      (unless (string=? text shown)
        (set! shown text)
        (set! loading? #t)
        (erase)
        (insert text 0)
        (set! loading? #f))
      (set-padding (if new (+ left-of-number (width-of (add1 (last-line))) right-of-number) 0) 0 0 0)
      (set! marks (if new (filter mark-end (code-marks new)) '()))
      (set! selected (and new (code-selected new)))
      (set-position (if selected (mark-start selected) 0))
      (end-edit-sequence)
      (center!)
      (repaint!))

    (define/augment (on-display-size)
      (inner (void) on-display-size)
      (center!))
    (define/private (center!)
      (when (get-admin)
        (define-values (width height) (values (box 0) (box 0)))
        (send (get-admin) get-view #f #f width height)
        (define-values (view-width view-height) (values (unbox width) (unbox height)))
        (define start (get-start-position))
        (define line (position-line start))
        (define middle (/ (+ (line-location line) (line-location line #f)) 2))
        (define right (position-x (or (and selected (mark-end selected)) start)))
        (define-values (padding-left _top _right _bottom) (get-padding))
        (scroll-editor-to (+ padding-left (if (< right view-width) 0 (- right (* 3/4 view-width))))
                          (max 0 (- middle (/ view-height 2)))
                          view-width view-height #t 'start)))
    (define/private (position-x position)
      (define x (box 0))
      (position-location position x #f)
      (unbox x))

    (define/private (width-of number)
      (define-values (width _height _descent _space)
        (send (new bitmap-dc% [bitmap (make-bitmap 1 1)]) get-text-extent (number->string number) (editor-font)))
      width)
    (define/private (paint-numbers dc dx dy top bottom)
      (define-values (room _top _right _bottom) (get-padding))
      (define left (+ dx (view-left)))
      (send dc set-pen "black" 1 'transparent)
      (send dc set-brush (background-color) 'solid)
      (send dc draw-rectangle left (+ dy top) (- room (/ right-of-number 2)) (- bottom top))
      (send dc set-font (editor-font))
      (send dc set-text-mode 'transparent)
      (define-values (first-line last-line) (values (box 0) (box 0)))
      (get-visible-line-range first-line last-line #f)
      (for ([line (in-range (unbox first-line) (add1 (unbox last-line)))])
        (define number (add1 line))
        (send dc set-text-foreground
              (if (= line (position-line (mark-start selected))) (text-color) (dimmed-text-color)))
        (send dc draw-text (number->string number)
              (+ left (- room right-of-number (width-of number))) (+ dy (line-location line)))))
    (define/private (view-left)
      (define x (box 0))
      (send (get-admin) get-view x #f #f #f)
      (unbox x))
    (define/private (repaint!)
      (when (get-admin)
        (define-values (x y width height) (values (box 0) (box 0) (box 0) (box 0)))
        (send (get-admin) get-view x y width height)
        (invalidate-bitmap-cache (unbox x) (unbox y) (unbox width) (unbox height))))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when selected
        (call-restoring-dc dc (λ () (if before?
                                        (paint-marks dc left right dx dy)
                                        (paint-numbers dc dx dy top bottom))))))
    (define/private (paint-marks dc left right dx dy)
      (define (top-of position) (line-location (position-line position)))
      (define (height-of position) (- (line-location (position-line position) #f) (top-of position)))
      (send dc set-smoothing 'aligned)
      (send dc set-pen "black" 1 'transparent)
      (define line (mark-start selected))
      (send dc set-brush (mix (background-color) highlight-tint 0.08) 'solid)
      (send dc draw-rectangle (+ left dx) (+ (top-of line) dy) (- right left) (height-of line))
      (for ([marked (in-list marks)])
        (match-define (mark start end) marked)
        (send dc set-brush (if (equal? marked selected) (match-color) (other-match-color)) 'solid)
        (send dc draw-rounded-rectangle (+ (position-x start) dx) (+ (top-of start) dy)
              (- (position-x end) (position-x start)) (height-of start) 3)))))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "../test-screen.rkt")

  (isolate-preferences!)

  (define source
    (string-append* (for/list ([line (in-range 200)]) (format "(define name-~a \"中文\")\n" line))))
  (define (position-of needle [text source])
    (caar (regexp-match-positions (regexp-quote needle) text)))
  (define (show! preview text start end)
    (define chosen (mark start end))
    (send preview show! (code "a.rkt" text (list chosen) chosen #f)))
  (define (open-preview)
    (define preview (new preview%))
    (define screen (new test-screen%))
    (send preview set-admin screen)
    (values preview screen))

  (test-case "the marked line is in the middle, as far as the file allows"
    (define-values (preview screen) (open-preview))
    (define start (position-of "name-100"))
    (show! preview source start (+ start 8))
    (define line-top (send preview line-location 100))
    (check-within (- line-top (get-field scrolled-to-y screen)) 150 20)
    (define first-name (position-of "name-0"))
    (show! preview source first-name (+ first-name 6))
    (check-true (<= (get-field scrolled-to-y screen) 0)))

  (test-case "a name far to the right is scrolled to"
    (define-values (preview screen) (open-preview))
    (define long-line (string-append "(f \"" (make-string 300 #\x) "\" name)"))
    (define start (position-of "name" long-line))
    (show! preview long-line 1 2)
    (check-equal? (get-field scrolled-to-x screen) 0.0)
    (show! preview long-line start (+ start 4))
    (define right (box 0))
    (send preview position-location (+ start 4) right #f)
    (check-true (< (get-field scrolled-to-x screen) (unbox right) (+ 400 (get-field scrolled-to-x screen)))))

  (test-case "another file replaces the marks of the last one"
    (define preview (new preview%))
    (define repainting-screen%
      (class test-screen%
        (super-new)
        (define/override (needs-update x y width height)
          (send preview refresh x y width height 'no-caret #f))))
    (send preview set-admin (new repainting-screen%))
    (show! preview "(define (f x) x)\n" 9 10)
    (check-not-exn (λ () (show! preview "a\nb\nc\nd\ne\nf\ng\nh\n" 0 1))))

  (test-case "the preview cannot be edited"
    (define-values (preview _screen) (open-preview))
    (show! preview source 0 #f)
    (send preview insert "x" 0)
    (send preview delete 0 5)
    (for ([key (list #\x #\return #\backspace)])
      (send preview on-char (new key-event% [key-code key])))
    (check-equal? (send preview get-text) source))

  (test-case "the preview is syntax-colored"
    (define-values (preview _screen) (open-preview))
    (show! preview source 0 #f)
    (for ([_ (in-range 200)]
          #:break (eq? (send preview classify-position (position-of "中文")) 'string))
      (sleep/yield 0.01))
    (check-eq? (send preview classify-position (position-of "中文")) 'string)
    (define (color-at position)
      (define color (send (send (send preview find-snip position 'after) get-style) get-foreground))
      (list (send color red) (send color green) (send color blue)))
    (check-not-equal? (color-at (position-of "中文")) (color-at (position-of "define")))))
