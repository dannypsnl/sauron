#lang racket/gui

(provide searched-text-mixin
         search-host<%>)

(require "pattern.rkt"
         "../overlay.rkt")

(define search-host<%> (interface () focus-moved-to!))
(define corner 2)
(define (range-color) (mix (background-color) (text-color) 0.07))

(define searched-text-mixin
  (mixin ((class->interface text%)) ()
    (inherit find-line get-canvas invalidate-bitmap-cache line-location position-line position-location
             line-start-position line-end-position)
    (define search #f)
    (super-new)

    (define/public (show-matches-of! new-search)
      (set! search new-search)
      (matches-changed!))
    (define/public (matches-changed!)
      (invalidate-bitmap-cache 0 0 'display-end 'display-end))

    (define/augment (after-insert start length)
      (inner (void) after-insert start length)
      (when search (send search edited! start length)))
    (define/augment (after-delete start length)
      (inner (void) after-delete start length)
      (when search (send search edited! start (- length))))
    (define/augment (after-set-position)
      (inner (void) after-set-position)
      (when search (send search caret-moved!)))

    (define/override (on-focus on?)
      (super on-focus on?)
      (define canvas (get-canvas))
      (define frame (and on? canvas (send canvas get-top-level-window)))
      (when (is-a? frame search-host<%>)
        (send frame focus-moved-to! this)))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and before? search)
        (call-restoring-dc dc (λ () (paint-matches dc top bottom dx dy))))
      (super on-paint before? dc left top right bottom dx dy draw-caret))

    (define/private (paint-matches dc top bottom dx dy)
      (define matches (send search get-matches))
      (define current (send search get-index))
      (define range (send search get-range))
      (define-values (first-shown last-shown)
        (values (line-start-position (find-line top)) (line-end-position (find-line bottom))))
      (send dc set-smoothing 'smoothed)
      (send dc set-pen "black" 1 'transparent)
      (when (and range (< (car range) last-shown) (> (cdr range) first-shown))
        (send dc set-brush (range-color) 'solid)
        (paint-range dc (max first-shown (car range)) (min last-shown (cdr range)) dx dy))
      (when current
        (let paint-from ([index (if (> (cdr (vector-ref matches 0)) first-shown) 0 (match-at-or-after matches first-shown))])
          (when (< index (vector-length matches))
            (match-define (cons start end) (vector-ref matches index))
            (when (< first-shown end (add1 last-shown))
              (send dc set-brush (if (= index current) (match-color) (other-match-color)) 'solid)
              (paint-range dc start end dx dy)
              (paint-from (add1 index)))))))

    (define/private (paint-range dc start end dx dy)
      (for ([line (in-range (position-line start) (add1 (position-line end #t)))])
        (define-values (from to) (values (max start (line-start-position line)) (min end (line-end-position line))))
        (when (< from to)
          (define-values (left right top) (values (box 0) (box 0) (line-location line #t)))
          (position-location from left #f)
          (position-location to right #f #t #t)
          (send dc draw-rounded-rectangle (+ dx (unbox left)) (+ dy top)
                (- (unbox right) (unbox left)) (- (line-location line #f) top) corner))))))

(module+ test
  (require framework
           rackunit
           "../test-preferences.rkt"
           "../test-screen.rkt")

  (isolate-preferences!)

  (define (marked-columns matches current #:range [range #f]
                          #:in [content "one two one\nand one"] #:at [positions '(0 4 8 12 16)])
    (define text (new (searched-text-mixin text:basic%)))
    (send text set-admin (new test-screen%))
    (send text insert content)
    (send text show-matches-of!
          (new (class object%
                 (super-new)
                 (define/public (get-matches) matches)
                 (define/public (get-index) current)
                 (define/public (get-range) range)
                 (define/public (edited! _start _change) (void))
                 (define/public (caret-moved!) (void)))))
    (define bitmap (make-bitmap 400 100 #f))
    (define dc (new bitmap-dc% [bitmap bitmap]))
    (send dc set-background (background-color))
    (send dc clear)
    (send text on-paint #t dc 0 0 400 100 0 0 'no-caret)
    (define (color-at position)
      (define-values (x y pixel) (values (box 0) (box 0) (make-bytes 4)))
      (send text position-location position x y)
      (send bitmap get-argb-pixels (+ 4 (exact-round (unbox x))) (+ 6 (exact-round (unbox y))) 1 1 pixel)
      (rest (bytes->list pixel)))
    (define (channels color) (list (send color red) (send color green) (send color blue)))
    (for/list ([position positions])
      (define seen (color-at position))
      (cond
        [(equal? seen (channels (match-color))) 'current]
        [(equal? seen (channels (other-match-color))) 'other]
        [(equal? seen (channels (range-color))) 'range]
        [(equal? seen (channels (background-color))) 'none]
        [else seen])))

  (test-case "every match is marked, the current one stronger, nothing else"
    (check-equal? (marked-columns (vector '(0 . 3) '(8 . 11) '(16 . 19)) 1) '(other none current none other))
    (check-equal? (marked-columns (vector) #f) '(none none none none none)))

  (test-case "the range that is searched is marked below its matches"
    (check-equal? (marked-columns (vector '(8 . 11)) 0 #:range '(4 . 15)) '(none range current range none)))

  (test-case "a range with empty lines in it is marked too"
    (check-equal? (marked-columns (vector) #f #:range '(0 . 9) #:in "one\n\n\ntwo" #:at '(0 6)) '(range range))))
