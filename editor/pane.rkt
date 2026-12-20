#lang racket/base

(provide code-pane%)

(require racket/class
         racket/list
         "line-layout.rkt"
         "parentheses.rkt"
         "text.rkt"
         "view.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt")

(define coloring-at-once 4)
(define coloring-later 8)

(define code-pane%
  (class pane%
    (init-field document post [marks-between (λ (_first-line _end-line) '())])
    (inherit-field type width height redraw scroll shown-scroll pressed hovered)
    (inherit scroll-to!)
    (super-new)

    (define scroll-x 0)
    (define unfinished #f)
    (define dragged-from #f)
    (define coloring-planned? #f)

    (define/private (source) (send document get-text))
    (define/private (shown)
      (look (source) (send document get-colors) unfinished
            (λ (first-line end-line) (append (pair-marks) (marks-between first-line end-line)))))
    (define-values (paired-text paired-colors) (values #f #f))
    (define pair #f)
    (define/private (pair-marks)
      (define-values (text colors) (values (source) (send document get-colors)))
      (unless (and (eq? text paired-text) (eq? colors paired-colors))
        (set!-values (paired-text paired-colors) (values text colors))
        (set! pair (matching-pair text colors)))
      (for/list ([place (in-list (or pair '()))])
        (list place (spot (spot-line place) (add1 (spot-column place))) 'border)))
    (define/private (left) (code-left type (line-count (source))))
    (define/private (first-visible)
      (if type
          (let-values ([(first-line _end) (visible-lines type height (line-count (source)) shown-scroll)]) first-line)
          0))

    (define/override (viewport+content)
      (values height (* (line-count (source)) (code-line-height type))))
    (define/override (view)
      (code-view type width height (shown) #:scroll shown-scroll #:scroll-x scroll-x #:hovered hovered))

    (define/override (scroll-by! distance-x distance-y)
      (when (and type (not (zero? distance-x)))
        (set! scroll-x
              (max 0 (min (+ scroll-x distance-x)
                          (max scroll-x (furthest-x type (shown) width height shown-scroll))))))
      (super scroll-by! distance-x distance-y))

    (define/public (lines-in-page)
      (if type (max 1 (sub1 (quotient (inexact->exact (floor height)) (code-line-height type)))) 1))

    (define/public (do! action)
      (action document)
      (changed!))
    (define/public (changed!)
      (color! coloring-at-once)
      (reveal!)
      (redraw))

    (define/public (color! [milliseconds coloring-later])
      (unless (send document color-for! milliseconds (first-visible))
        (unless coloring-planned?
          (set! coloring-planned? #t)
          (post (λ ()
                  (set! coloring-planned? #f)
                  (color!)
                  (redraw))))))

    (define/private (reveal!)
      (when type
        (define-values (x y _width line-height) (caret-place scroll))
        (cond
          [(< y 0) (scroll-to! (+ scroll y))]
          [(> (+ y line-height) height) (scroll-to! (+ scroll (- (+ y line-height) height)))])
        (define-values (nearest furthest) (values (left) (- width (* 3 margin))))
        (set! scroll-x
              (max 0 (cond
                       [(< x nearest) (- scroll-x (- nearest x))]
                       [(> x furthest) (+ scroll-x (- x furthest))]
                       [else scroll-x])))))

    (define/private (caret-place scroll)
      (define place (selection-caret (main-selection (source))))
      (define runs (runs-of type (shown) (spot-line place)))
      (define line-height (code-line-height type))
      (define x
        (if unfinished
            (x-in-marked type runs unfinished (marked-from unfinished))
            (x-of-column type runs (spot-column place))))
      (values (+ (left) (- scroll-x) x) (- (* (spot-line place) line-height) scroll) 1 line-height))
    (define/public (caret-rectangle)
      (if type (call-with-values (λ () (caret-place shown-scroll)) list) (list 0 0 1 1)))

    (define/public (show-unfinished! string from length)
      (define place (selection-caret (main-selection (source))))
      (set! unfinished (and (not (string=? string "")) (marked (spot-column place) string from length)))
      (reveal!)
      (redraw))
    (define/public (composing?) (and unfinished #t))

    (define/private (place-at x y)
      (define index (inexact->exact (floor (/ (+ y shown-scroll) (code-line-height type)))))
      (define line (max 0 (min index (sub1 (line-count (source))))))
      (spot line (column-at type (runs-of type (shown) line) (- (+ x scroll-x) (left)))))

    (define/override (press! x y #:times [times 1] #:extend? [extend? #f] #:add? [add? #f])
      (super press! x y)
      (when (and type (not pressed))
        (define place (place-at x y))
        (define (around place)
          (case times
            [(1) (selection place place #f)]
            [(2) (word-around (source) place)]
            [else (line-around (source) place)]))
        (define chosen (around place))
        (cond
          [extend?
           (define anchor (selection-anchor (main-selection (source))))
           (set! dragged-from (λ (place) (selection anchor place #f)))
           (send document select! reselect-main (dragged-from place))]
          [else
           (set! dragged-from (λ (place) (reach-over chosen (around place))))
           (send document select! (if add? select-also select-only) chosen)])
        (redraw)))

    (define/override (point! x y)
      (cond
        [dragged-from
         (send document select! reselect-main (dragged-from (place-at x y)))
         (reveal!)
         (redraw)]
        [else (super point! x y)]))
    (define/override (release! x y)
      (set! dragged-from #f)
      (super release! x y))))

(define (reach-over chosen reached)
  (cond
    [(spot<? (selection-start reached) (selection-start chosen))
     (selection (selection-end chosen) (selection-start reached) #f)]
    [(spot<? (selection-end chosen) (selection-end reached))
     (selection (selection-start chosen) (selection-end reached) #f)]
    [else chosen]))

(module+ test
  (require rackunit
           "document.rkt")

  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 20)))
  (define now 0)
  (define (open content)
    (define document (new document% [content content]))
    (define pane (new code-pane% [document document] [post void] [redraw void]))
    (draw! pane)
    (values document pane))
  (define (draw! pane)
    (set! now (+ now 16))
    (send pane items fixed 300 200 now))
  (define (settle! pane)
    (for ([_ 200]) (draw! pane)))
  (define left (code-left fixed 1))
  (define (selected document)
    (for/list ([chosen (text-selections (send document get-text))])
      (define (pair place) (list (spot-line place) (spot-column place)))
      (list (pair (selection-anchor chosen)) (pair (selection-caret chosen)))))
  (define (press! pane line column . modifiers)
    (send pane press! (+ left (* 10 column)) (+ 5 (* 20 line))
          #:extend? (and (memq 'extend modifiers) #t) #:add? (and (memq 'add modifiers) #t)
          #:times (or (findf number? modifiers) 1)))
  (define (drag! pane line column)
    (send pane point! (+ left (* 10 column)) (+ 5 (* 20 line))))

  (test-case "pressing places the caret, dragging selects"
    (define-values (document pane) (open "hello\nworld"))
    (press! pane 1 2)
    (check-equal? (selected document) '(((1 2) (1 2))))
    (drag! pane 0 1)
    (check-equal? (selected document) '(((1 2) (0 1))))
    (send pane release! 0 0)
    (drag! pane 1 1)
    (check-equal? (selected document) '(((1 2) (0 1)))))

  (test-case "shift reaches from the caret, option adds another caret"
    (define-values (document pane) (open "hello\nworld"))
    (press! pane 0 1)
    (press! pane 1 1 'extend)
    (check-equal? (selected document) '(((0 1) (1 1))))
    (press! pane 1 3 'add)
    (check-equal? (selected document) '(((0 1) (1 1)) ((1 3) (1 3)))))

  (test-case "two presses take a word, dragging on takes whole words"
    (define-values (document pane) (open "(one two three)"))
    (press! pane 0 6 2)
    (check-equal? (selected document) '(((0 5) (0 8))))
    (drag! pane 0 10)
    (check-equal? (selected document) '(((0 5) (0 14))))
    (drag! pane 0 2)
    (check-equal? (selected document) '(((0 8) (0 1)))))

  (test-case "three presses take the line"
    (define-values (document pane) (open "one\ntwo"))
    (press! pane 0 1 3)
    (check-equal? (selected document) '(((0 0) (1 0)))))

  (test-case "pressing below the text places the caret in the last line"
    (define-values (document pane) (open "one\ntwo"))
    (press! pane 9 1)
    (check-equal? (selected document) '(((1 1) (1 1)))))

  (test-case "the view follows the caret"
    (define-values (document pane) (open (apply string-append (for/list ([i 100]) "line\n"))))
    (send pane do! (λ (document) (send document select! move 'document-end)))
    (settle! pane)
    (check-equal? (get-field shown-scroll pane) (- (* 101 20) 200))
    (check-equal? (second (send pane caret-rectangle)) 180)
    (send pane do! (λ (document) (send document type! (make-string 50 #\x))))
    (settle! pane)
    (check-true (<= left (first (send pane caret-rectangle)) 300)))

  (test-case "scrolling sideways stops after the longest line on the screen"
    (define-values (_document pane) (open (string-append "short\n" (make-string 50 #\x))))
    (send pane scroll-by! 10000 0)
    (check-equal? (first (send pane caret-rectangle)) (- 300 500 40))
    (send pane scroll-by! -10000 0)
    (check-equal? (first (send pane caret-rectangle)) left))

  (test-case "unfinished text does not change the document"
    (define-values (document pane) (open "ab"))
    (send pane show-unfinished! "xy" 2 0)
    (check-true (send pane composing?))
    (check-equal? (first (send pane caret-rectangle)) (+ left 20))
    (check-equal? (send document get-string) "ab")
    (send pane show-unfinished! "" 0 0)
    (check-false (send pane composing?)))

  (test-case "events before the first drawing are ignored"
    (define pane (new code-pane% [document (new document%)] [post void] [redraw void]))
    (send pane scroll-by! 10 10)
    (send pane press! 10 10)
    (send pane point! 10 10)
    (send pane release! 10 10)
    (send pane changed!)))
