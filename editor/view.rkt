#lang racket/base

(provide code-view
         code-line-height
         code-left
         visible-lines
         furthest-x
         runs-of
         (struct-out look))

(require racket/list
         racket/match
         "coloring.rkt"
         "line-layout.rkt"
         "text.rkt"
         "../drawing/layout.rkt")

(struct look (text colors unfinished marks-between))

(define caret-width 2)
(define room-after-line 40)

(define (code-line-height type) ((type-line-height type) 'code))
(define (code-left type count)
  (+ (* 2 margin) ((type-measure type) 'code (make-string (max 3 (string-length (number->string count))) #\0))))

(define (visible-lines type height count scroll)
  (define line-height (code-line-height type))
  (values (min (sub1 count) (max 0 (exact-floor* (/ scroll line-height))))
          (min count (exact-ceiling* (/ (+ scroll height) line-height)))))
(define (exact-floor* number) (inexact->exact (floor number)))
(define (exact-ceiling* number) (inexact->exact (ceiling number)))

(define (runs-of type shown index)
  (define-values (source unfinished) (values (look-text shown) (look-unfinished shown)))
  (define here? (and unfinished (= index (spot-line (selection-caret (main-selection source))))))
  (line-runs type (line-at source index) (spans-at (look-colors shown) index) (and here? unfinished)))

(define (furthest-x type shown width height scroll)
  (define count (line-count (look-text shown)))
  (define-values (first-line end-line) (visible-lines type height count scroll))
  (define widest
    (for/fold ([widest 0]) ([index (in-range first-line end-line)])
      (max widest (runs-width (runs-of type shown index)))))
  (max 0 (- (+ widest room-after-line) (- width (code-left type count)))))

(struct row (index top runs))

(define (code-view type width height shown #:scroll scroll #:scroll-x scroll-x #:hovered hovered)
  (define source (look-text shown))
  (define count (line-count source))
  (define line-height (code-line-height type))
  (define left (code-left type count))
  (define-values (first-line end-line) (visible-lines type height count scroll))
  (define rows
    (for/list ([index (in-range first-line end-line)])
      (row index (- (* index line-height) scroll) (runs-of type shown index))))
  (define selections
    (filter (λ (chosen) (and (>= (spot-line (selection-end chosen)) first-line)
                             (< (spot-line (selection-start chosen)) end-line)))
            (text-selections source)))
  (define origin (- left scroll-x))
  (append (list (clip (- left 2) 0 (- width left -2) height
                      (append (append-map (λ (row) (backings row origin line-height (- width origin))) rows)
                              (append-map (λ (row) (selected type source row selections origin line-height)) rows)
                              (marked-places type rows ((look-marks-between shown) first-line end-line) origin line-height)
                              (append-map (λ (row) (letters row origin line-height (- left origin) (- width origin))) rows)
                              (append-map (λ (row) (carets type shown row selections origin line-height)) rows))))
          (line-numbers type rows left line-height (map (λ (chosen) (spot-line (selection-caret chosen))) selections))
          (scrollbar width 0 height (* count line-height) scroll 'thumb hovered)))

(define (line-numbers type rows left line-height current)
  (for/list ([shown (in-list rows)])
    (define number (number->string (add1 (row-index shown))))
    (words (- left margin ((type-measure type) 'code number)) (+ (row-top shown) (/ line-height 2)) number 'code
           (if (memv (row-index shown) current) 'dim 'faint))))

(define (backings shown origin line-height furthest)
  (for*/list ([part (in-list (row-runs shown))]
              #:when (< (run-left part) furthest)
              [color (in-value (backing-of (run-kind part)))]
              #:when color)
    (fill (+ origin (run-left part)) (row-top shown) (run-width part) line-height 0 color)))

(define (letters shown origin line-height nearest furthest)
  (for/list ([part (in-list (row-runs shown))]
             #:when (and (< (run-left part) furthest) (> (+ (run-left part) (run-width part)) nearest))
             #:unless (blank? (run-text part)))
    (words (+ origin (run-left part)) (+ (row-top shown) (/ line-height 2)) (run-text part) 'code
           (if (eq? (run-kind part) 'marked) 'text (run-kind part)))))
(define (blank? string)
  (for/and ([char (in-string string)]) (memv char '(#\space #\tab))))

(define (selected type source shown selections origin line-height)
  (match-define (row index top runs) shown)
  (define end-of-line ((type-measure type) 'code " "))
  (for*/list ([chosen (in-list selections)]
              #:unless (selection-empty? chosen)
              [start (in-value (selection-start chosen))]
              [end (in-value (selection-end chosen))]
              #:when (<= (spot-line start) index (spot-line end)))
    (define from (if (= (spot-line start) index) (x-of-column type runs (spot-column start)) 0))
    (define to
      (if (= (spot-line end) index)
          (x-of-column type runs (spot-column end))
          (+ (runs-width runs) end-of-line)))
    (fill (+ origin from) top (- to from) line-height 0 'selected)))

(define (marked-places type rows marks origin line-height)
  (for*/list ([place (in-list marks)] [shown (in-list rows)]
              #:when (<= (spot-line (first place)) (row-index shown) (spot-line (second place))))
    (match-define (list start end color) place)
    (match-define (row index top runs) shown)
    (define from (if (= (spot-line start) index) (x-of-column type runs (spot-column start)) 0))
    (define to (if (= (spot-line end) index) (x-of-column type runs (spot-column end)) (runs-width runs)))
    (fill (+ origin from) top (- to from) line-height 2 color)))

(define (carets type shown drawn selections origin line-height)
  (match-define (row index top runs) drawn)
  (define-values (main unfinished) (values (main-selection (look-text shown)) (look-unfinished shown)))
  (define (caret x) (fill (+ origin x -1) (+ top 1) caret-width (- line-height 2) 0 'accent))
  (for*/list ([chosen (in-list selections)]
              [place (in-value (selection-caret chosen))]
              #:when (= (spot-line place) index)
              [item (in-list (if (and unfinished (eq? chosen main))
                                 (append (underlines type runs unfinished origin (+ top line-height))
                                         (list (caret (x-in-marked type runs unfinished (marked-from unfinished)))))
                                 (list (caret (x-of-column type runs (spot-column place))))))])
    item))

(define (underlines type runs unfinished origin bottom)
  (define (line from to height)
    (define-values (left right) (values (x-in-marked type runs unfinished from) (x-in-marked type runs unfinished to)))
    (fill (+ origin left) (- bottom height) (- right left) height 0 'text))
  (match-define (marked _ string from length) unfinished)
  (list (line 0 (string-length string) 1)
        (line from (+ from length) 2)))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 20)))
  (define (view source #:scroll [scroll 0] #:unfinished [unfinished #f] #:height [height 100])
    (code-view fixed 400 height (look source (uncolored (line-count source)) unfinished (λ (_first _end) '()))
               #:scroll scroll #:scroll-x 0 #:hovered #f))
  (define (code items) (clip-items (first items)))
  (define (fills items color) (filter (λ (item) (and (fill? item) (eq? (fill-color item) color))) items))
  (define left (code-left fixed 10))

  (define long (string->text (apply string-append (for/list ([i 1000]) (format "line ~a\n" i)))))

  (test-case "only the lines on the screen are laid out"
    (define shown (map words-text (filter words? (code (view long #:scroll 2005.5)))))
    (check-equal? shown (for/list ([i (in-range 100 106)]) (format "line ~a" i))))

  (test-case "the last lines are shown at the end of the scrolling"
    (check-not-exn (λ () (view long #:scroll (- (* 1001 20) 100)))))

  (test-case "a selection of several lines covers the ends of its lines"
    (define source (select-only (string->text "ab\n\ncd") (selection (spot 0 1) (spot 2 1) #f)))
    (check-equal? (for/list ([shown (fills (code (view source)) 'selected)])
                    (list (- (fill-x shown) left) (fill-y shown) (fill-width shown)))
                  '((10 0 20) (0 20 10) (0 40 10))))

  (test-case "every selection has its caret"
    (define source (add-caret (add-caret (string->text "a\nb\nc") 1) 1))
    (check-equal? (length (fills (code (view source)) 'accent)) 3))

  (test-case "unfinished text is underlined and the caret stands in it"
    (define shown (code (view (string->text "ab") #:unfinished (marked 0 "xyz" 1 2))))
    (check-equal? (map words-text (filter words? shown)) '("xyz" "ab"))
    (check-equal? (for/list ([line (fills shown 'text)]) (list (- (fill-x line) left) (fill-width line))) '((0 30) (10 20)))
    (check-equal? (map (λ (caret) (- (fill-x caret) left)) (fills shown 'accent)) '(9))))
