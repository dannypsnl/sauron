#lang racket/base

(provide terminal-pane%)

(require racket/class
         racket/list
         racket/math
         "screen.rkt"
         "view.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt")

(define word-ends (string->list " \"'`()[]{}<>|;,"))

(define terminal-pane%
  (class pane%
    (init-field call-with-emulator fit! send-arrows! get-colors focused?)
    (inherit-field type width height pressed hovered scroll shown-scroll redraw)
    (inherit scroll-to!)
    (super-new)

    (define cell #f)
    (define-values (columns rows) (values 0 0))
    (define-values (line-count first-line full-screen?) (values 0 0 #f))
    (define following? #t)
    (define left-over 0)
    (define-values (anchor selected selecting?) (values #f #f #f))

    (define (content-height) (* line-count (cells-height cell)))
    (define (viewport-height) (* rows (cells-height cell)))
    (define/override (viewport+content)
      (if cell (values (viewport-height) (content-height)) (values 0 0)))

    (define/override (items new-type new-width new-height now)
      (set! cell (cells-of new-type))
      (define-values (new-columns new-rows)
        (values (max 2 (exact-floor (/ (- new-width (* 2 padding)) (cells-width cell))))
                (max 1 (exact-floor (/ (- new-height (* 2 padding)) (cells-height cell))))))
      (unless (and (= columns new-columns) (= rows new-rows))
        (set!-values (columns rows) (values new-columns new-rows))
        (forget-selection!))
      (fit! columns rows)
      (call-with-emulator (λ (emulator) (keep-up! (send emulator get-screen))))
      (super items new-type new-width new-height now))

    (define (keep-up! screen)
      (define-values (first-before full-before) (values first-line full-screen?))
      (set! line-count (send screen line-count))
      (set! first-line (send screen first-line-number))
      (set! full-screen? (send screen alternate?))
      (unless (eq? full-screen? full-before)
        (follow!)
        (forget-selection!))
      (scroll-to! (if following? (content-height) (- scroll (* (- first-line first-before) (cells-height cell))))
                  #:at-once? (or following? (not (= first-line first-before)))))

    (define/public (follow!)
      (set! following? #t))
    (define (notice-scroll!)
      (set! following? (>= scroll (- (content-height) (viewport-height) 1/2))))

    (define/override (view)
      (define-values (background foreground) (get-colors))
      (define drawn
        (call-with-emulator
         (λ (emulator)
           (screen-view (send emulator get-screen) cell padding padding (viewport-height) (round shown-scroll)
                        #:background background #:foreground foreground #:dark? (< (apply + background) 384)
                        #:selected selected
                        #:cursor (and (get-field cursor-visible? emulator) (if (focused?) 'block 'outline))))))
      (append (list (clip 0 0 width (+ padding (viewport-height)) (or drawn '())))
              (scrollbar width padding (viewport-height) (content-height) shown-scroll 'thumb hovered)))

    (define/override (scroll-by! distance-x distance-y)
      (cond
        [(not cell) (void)]
        [full-screen?
         (define distance (+ left-over distance-y))
         (define steps (exact-truncate (/ distance (cells-height cell))))
         (set! left-over (- distance (* steps (cells-height cell))))
         (unless (zero? steps) (send-arrows! steps))]
        [else
         (super scroll-by! distance-x distance-y)
         (notice-scroll!)]))

    (define (line-at y)
      (define index (exact-floor (/ (+ (- y padding) shown-scroll) (cells-height cell))))
      (+ first-line (max 0 (min index (sub1 line-count)))))
    (define (column-at x #:round [round exact-round])
      (max 0 (min (round (/ (- x padding) (cells-width cell))) columns)))
    (define (place-at x y) (list (line-at y) (column-at x)))
    (define (before? place other)
      (or (< (first place) (first other))
          (and (= (first place) (first other)) (< (second place) (second other)))))
    (define (select! place other)
      (set! selected
            (cond [(before? place other) (append place other)]
                  [(before? other place) (append other place)]
                  [else #f]))
      (redraw))

    (define/override (press! x y)
      (super press! x y)
      (when (and cell (not (eq? pressed 'thumb)))
        (set! selecting? #t)
        (set! anchor (place-at x y))
        (select! anchor anchor)))
    (define/override (point! x y)
      (cond
        [selecting? (select! anchor (place-at x y))]
        [else
         (super point! x y)
         (when (eq? pressed 'thumb) (notice-scroll!))]))
    (define/override (release! x y)
      (set! selecting? #f)
      (super release! x y))

    (define/public (select-word! x y)
      (when cell
        (define line (line-at y))
        (define column (min (sub1 columns) (column-at x #:round exact-floor)))
        (define glyphs
          (call-with-emulator
           (λ (emulator) (row-glyphs (send (send emulator get-screen) line (- line first-line))))))
        (when glyphs
          (define (in-word? column)
            (and (< -1 column (min columns (vector-length glyphs)))
                 (not (memv (vector-ref glyphs column) word-ends))))
          (define (end-of-word from step)
            (if (in-word? from) (end-of-word (+ from step) step) from))
          (set! selecting? #f)
          (when (in-word? column)
            (select! (list line (add1 (end-of-word column -1))) (list line (end-of-word column 1)))))))

    (define/public (forget-selection!)
      (set!-values (selected selecting?) (values #f #f)))
    (define/public (selected-text)
      (and selected
           (call-with-emulator
            (λ (emulator) (send/apply (send emulator get-screen) text-between selected)))))))

(module+ test
  (require rackunit
           racket/string
           "emulator.rkt")

  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 20)))
  (define-values (pane-width pane-height) (values (+ (* 2 padding) 200) (+ (* 2 padding) 100)))

  (define (call-with-pane use #:text [text ""])
    (define emulator (new emulator% [columns 20] [rows 5] [reply void]))
    (define fitted '())
    (define arrows '())
    (define pane
      (new terminal-pane% [redraw void] [focused? (λ () #t)]
           [call-with-emulator (λ (use) (use emulator))]
           [fit! (λ (columns rows)
                   (set! fitted (list columns rows))
                   (send emulator resize! columns rows))]
           [send-arrows! (λ (steps) (set! arrows (append arrows (list steps))))]
           [get-colors (λ () (values '(255 255 255) '(0 0 0)))]))
    (define (print! text) (send emulator feed! (string->bytes/utf-8 text)))
    (define now 0)
    (define (shown #:width [width pane-width] #:height [height pane-height])
      (define drawn
        (for/last ([_ 60])
          (set! now (+ now 100))
          (send pane items fixed width height now)))
      (for*/list ([item drawn] #:when (clip? item) [text (clip-items item)]
                  #:when (and (words? text) (not (eq? 'on-accent (words-color text)))
                              (<= padding (words-middle text) (+ padding 100))))
        (string-trim (words-text text) #:left? #f)))
    (print! text)
    (shown)
    (use pane print! shown (λ () fitted) (λ () (begin0 arrows (set! arrows '())))))
  (define (numbered from to)
    (string-join (for/list ([number (in-range from to)]) (number->string number)) "\r\n"))
  (define (x-of column) (+ padding (* 10 column)))
  (define (y-of row) (+ padding 10 (* 20 row)))

  (test-case "the screen is as large as the pane allows"
    (call-with-pane
     (λ (_pane _print! shown fitted _arrows)
       (check-equal? (fitted) '(20 5))
       (shown #:width 120 #:height 60)
       (check-equal? (fitted) '(10 2))
       (shown #:width 1 #:height 1)
       (check-equal? (fitted) '(2 1)))))

  (test-case "new output is followed, unless the user scrolled up"
    (call-with-pane #:text (numbered 0 10)
      (λ (pane print! shown _fitted _arrows)
        (check-equal? (shown) '("5" "6" "7" "8" "9"))
        (print! "\r\n10")
        (check-equal? (shown) '("6" "7" "8" "9" "10"))
        (send pane scroll-by! 0 -60)
        (check-equal? (shown) '("3" "4" "5" "6" "7"))
        (print! "\r\n11")
        (check-equal? (shown) '("3" "4" "5" "6" "7"))
        (send pane scroll-by! 0 1000)
        (print! "\r\n12")
        (check-equal? (shown) '("8" "9" "10" "11" "12")))))

  (test-case "what the user reads stays in place when the oldest lines are dropped"
    (call-with-pane #:text (numbered 0 (+ most-history 5))
      (λ (pane print! shown _fitted _arrows)
        (send pane scroll-by! 0 -100)
        (define reading (shown))
        (print! (string-append "\r\n" (numbered 0 50)))
        (check-equal? (shown) reading))))

  (test-case "the wheel moves a full-screen program by lines"
    (call-with-pane #:text "\e[?1049h"
      (λ (pane _print! shown _fitted arrows)
        (shown)
        (for ([distance '(12 12 -30 -60)]) (send pane scroll-by! 0 distance))
        (check-equal? (arrows) '(1 -1 -3)))))

  (test-case "dragging selects text, in both directions, a click forgets it"
    (call-with-pane #:text "hello world\r\nsecond line"
      (λ (pane _print! _shown _fitted _arrows)
        (define (drag! . places)
          (send/apply pane press! (first places))
          (for ([place (rest places)]) (send/apply pane point! place))
          (send/apply pane release! (last places)))
        (drag! (list (x-of 6) (y-of 0)) (list (x-of 6) (y-of 1)))
        (check-equal? (send pane selected-text) "world\nsecond")
        (drag! (list (x-of 6) (y-of 1)) (list (x-of 6) (y-of 0)))
        (check-equal? (send pane selected-text) "world\nsecond")
        (drag! (list (x-of 6) (y-of 1)))
        (check-false (send pane selected-text)))))

  (test-case "a word is selected at once"
    (call-with-pane #:text "see (/tmp/中文.txt) now"
      (λ (pane _print! _shown _fitted _arrows)
        (for ([column '(5 10 11 15)])
          (send pane select-word! (x-of column) (y-of 0))
          (check-equal? (send pane selected-text) "/tmp/中文.txt" (format "column ~a" column))))))

  (test-case "the mouse on an empty terminal does nothing"
    (define pane
      (new terminal-pane% [redraw void] [focused? (λ () #f)] [call-with-emulator (λ (_) #f)] [fit! void]
           [send-arrows! void] [get-colors (λ () (values '(0 0 0) '(255 255 255)))]))
    (define (use!)
      (send pane press! 5 5)
      (send pane point! 50 50)
      (send pane release! 50 50)
      (send pane select-word! 5 5)
      (send pane scroll-by! 0 -20)
      (send pane selected-text))
    (check-false (use!))
    (send pane items fixed 200 100 0)
    (check-false (use!))))
