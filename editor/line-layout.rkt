#lang racket/base

(provide (struct-out run)
         (struct-out marked)
         line-runs
         runs-width
         x-of-column
         column-at
         x-in-marked)

(require racket/list
         racket/string
         "coloring.rkt"
         "text.rkt"
         "../drawing/layout.rkt")

(struct run (start end left width text kind) #:transparent)
(struct marked (column string from length) #:transparent)

(define (line-runs type line spans unfinished)
  (define pieces (pieces-of line (reverse spans)))
  (define shown (if unfinished (with-unfinished pieces unfinished) pieces))
  (for/fold ([runs '()] [left 0] #:result (reverse runs)) ([piece (in-list (append-map split-tabs shown))])
    (define width (piece-width type (run-text piece) left))
    (values (cons (struct-copy run piece [left left] [width width]) runs) (+ left width))))

(define (pieces-of line spans)
  (define (piece start end kind) (run start end 0 0 (substring line start end) kind))
  (define (gap start end) (if (< start end) (list (piece start end 'text)) '()))
  (define end (string-length line))
  (let loop ([column 0] [spans spans])
    (cond
      [(or (null? spans) (>= (span-start (car spans)) end)) (gap column end)]
      [else
       (define-values (from to) (values (max column (span-start (car spans))) (min end (span-end (car spans)))))
       (append (gap column from)
               (if (< from to) (list (piece from to (span-kind (car spans)))) '())
               (loop (max column to) (cdr spans)))])))

(define (with-unfinished pieces unfinished)
  (define column (marked-column unfinished))
  (define typed (run column column 0 0 (marked-string unfinished) 'marked))
  (define-values (before after) (splitf-at pieces (λ (piece) (< (run-end piece) column))))
  (cond
    [(null? after) (append before (list typed))]
    [else
     (define-values (left right) (cut (car after) column))
     (append before left (list typed) right (cdr after))]))

(define (cut piece column)
  (define at (- column (run-start piece)))
  (define (part from to)
    (if (< from to)
        (list (struct-copy run piece
                           [start (+ (run-start piece) from)] [end (+ (run-start piece) to)]
                           [text (substring (run-text piece) from to)]))
        '()))
  (values (part 0 at) (part at (string-length (run-text piece)))))

(define (split-tabs piece)
  (define text (run-text piece))
  (cond
    [(not (string-contains? text "\t")) (list piece)]
    [else
     (for/list ([found (in-list (regexp-match-positions* #rx"\t|[^\t]+" text))])
       (struct-copy run piece
                    [start (+ (run-start piece) (car found))] [end (+ (run-start piece) (cdr found))]
                    [text (substring text (car found) (cdr found))]))]))

(define (piece-width type text left)
  (cond
    [(string=? text "\t")
     (define stop ((type-measure type) 'code "        "))
     (- (* stop (add1 (floor (+ 1/1000 (/ left stop))))) left)]
    [else ((type-measure type) 'code text)]))

(define (runs-width runs)
  (if (null? runs) 0 (+ (run-left (last runs)) (run-width (last runs)))))

(define (x-of-column type runs column)
  (define found
    (findf (λ (shown) (and (not (eq? (run-kind shown) 'marked)) (<= (run-start shown) column (run-end shown)))) runs))
  (cond
    [(not found) (runs-width runs)]
    [(= column (run-end found)) (+ (run-left found) (run-width found))]
    [else (+ (run-left found) (width-until type found (- column (run-start found))))]))
(define (width-until type shown count)
  (if (zero? count) 0 ((type-measure type) 'code (substring (run-text shown) 0 count))))

(define (x-in-marked type runs unfinished offset)
  (define shown (findf (λ (shown) (eq? (run-kind shown) 'marked)) runs))
  (+ (run-left shown) (width-until type shown (min offset (string-length (run-text shown))))))

(define (column-at type runs x)
  (define found (findf (λ (shown) (< x (+ (run-left shown) (run-width shown)))) runs))
  (cond
    [(null? runs) 0]
    [(not found) (run-end (last runs))]
    [(eq? (run-kind found) 'marked) (run-start found)]
    [else (+ (run-start found) (nearest type found (- x (run-left found))))]))
(define (nearest type shown x)
  (define text (run-text shown))
  (let loop ([at 0] [left 0])
    (define next (next-grapheme text at))
    (define right (if (= next (string-length text)) (run-width shown) (width-until type shown next)))
    (cond
      [(<= x (/ (+ left right) 2)) at]
      [(= next (string-length text)) next]
      [else (loop next right)])))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 10 (visual-column text (string-length text)))) (λ (font) 16)))
  (define (texts runs) (map (λ (shown) (list (run-left shown) (run-text shown) (run-kind shown))) runs))
  (define spans (list (span 3 4 'code-constant) (span 0 2 'code-symbol)))

  (test-case "a line is cut where its color changes"
    (check-equal? (texts (line-runs fixed "ab 1c" spans #f))
                  '((0 "ab" code-symbol) (20 " " text) (30 "1" code-constant) (40 "c" text))))

  (test-case "colors that reach over the end of a line are cut off"
    (check-equal? (texts (line-runs fixed "a" spans #f)) '((0 "a" code-symbol)))
    (check-equal? (texts (line-runs fixed "" spans #f)) '()))

  (test-case "a tab reaches to the next stop"
    (check-equal? (texts (line-runs fixed "a\tb" '() #f)) '((0 "a" text) (10 "\t" text) (80 "b" text))))

  (test-case "unfinished text is shown at the caret and moves the rest"
    (define runs (line-runs fixed "ab 1" spans (marked 1 "中" 0 1)))
    (check-equal? (texts runs) '((0 "a" code-symbol) (10 "中" marked) (30 "b" code-symbol) (40 " " text) (50 "1" code-constant)))
    (check-equal? (x-of-column fixed runs 3) 50)
    (check-equal? (x-in-marked fixed runs (marked 1 "中" 0 1) 1) 30)
    (check-equal? (texts (line-runs fixed "" '() (marked 0 "x" 0 1))) '((0 "x" marked))))

  (test-case "a place on the screen is the nearest side of a character"
    (define runs (line-runs fixed "a中文\tb" '() #f))
    (check-equal? (for/list ([x '(0 4 6 19 21 49 51 70 200)]) (column-at fixed runs x)) '(0 0 1 1 2 3 3 4 5))
    (for ([column 6])
      (check-equal? (column-at fixed runs (x-of-column fixed runs column)) column))))
