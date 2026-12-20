#lang racket/base

(provide screen-view
         (struct-out cells)
         cells-of
         padding)

(require racket/class
         racket/match
         "box.rkt"
         "palette.rkt"
         "screen.rkt"
         "width.rkt"
         "../drawing/layout.rkt")

(struct cells (width height) #:transparent)

(define padding 8)
(define faintness 0.45)

(define (cells-of type)
  (cells (/ ((type-measure type) 'code (make-string 64 #\0)) 64)
         ((type-line-height type) 'code)))

(define (screen-view screen cell left top height scroll
                     #:background background #:foreground foreground #:dark? dark?
                     #:selected [selected #f] #:cursor [cursor #f])
  (match-define (cells cell-width cell-height) cell)
  (define first-line (inexact->exact (floor (/ scroll cell-height))))
  (define last-line (min (sub1 (send screen line-count))
                         (inexact->exact (floor (/ (+ scroll height -1) cell-height)))))
  (define columns (send screen get-columns))
  (define first-number (send screen first-line-number))
  (define (look-colors look)
    (define (rgb color default)
      (cond [(not color) default] [(pair? color) color] [else (rgb-of color dark?)]))
    (define plain-text (rgb (style-foreground look) foreground))
    (define behind (rgb (style-background look) background))
    (define text (if (style-faint? look) (mixed plain-text behind faintness) plain-text))
    (if (style-inverse? look) (values behind text) (values text behind)))

  (define (x-of column) (+ left (* column cell-width)))
  (define (band from to y color)
    (define-values (start end) (values (round (x-of from)) (round (x-of to))))
    (fill start y (- end start) cell-height 0 color))

  (define (line-items index)
    (define line (send screen line index))
    (define y (+ top (- (* index cell-height) scroll)))
    (define-values (glyphs styles) (values (row-glyphs line) (row-styles line)))
    (define end (min columns (vector-length glyphs)))
    (define-values (behinds texts)
      (for/fold ([behinds '()] [texts '()] [start 0] #:result (values behinds texts))
                ([_ (in-naturals)] #:break (>= start end))
        (define look (vector-ref styles start))
        (define stop
          (let search ([column start])
            (if (and (< column end) (eq? (vector-ref styles column) look)) (search (add1 column)) column)))
        (define-values (text-color behind) (look-colors look))
        (values (if (equal? behind background)
                    behinds
                    (cons (band start stop y behind) behinds))
                (append (if (style-underline? look)
                            (list (fill (x-of start) (+ y cell-height -2) (* (- stop start) cell-width) 1 0 text-color))
                            '())
                        (run-items glyphs start stop (if (style-bold? look) 'code-bold 'code) text-color y)
                        texts)
                stop)))
    (append behinds (selection-items index y end) texts))

  (define (run-items glyphs start stop font color y)
    (define middle (+ y (/ cell-height 2)))
    (let next ([column start] [items '()])
      (cond
        [(>= column stop) items]
        [(simple? (vector-ref glyphs column))
         (define after
           (let search ([column column])
             (if (and (< column stop) (simple? (vector-ref glyphs column))) (search (add1 column)) column)))
         (define text (build-string (- after column) (λ (index) (vector-ref glyphs (+ column index)))))
         (next after (if (blank? text) items (cons (words (x-of column) middle text font color) items)))]
        [(vector-ref glyphs column)
         => (λ (glyph)
              (next (add1 column)
                    (append (or (box-items glyph (x-of column) y cell-width cell-height color)
                                (list (words (x-of column) middle (if (char? glyph) (string glyph) glyph) font color)))
                            items)))]
        [else (next (add1 column) items)])))

  (define (selection-items index y end)
    (match selected
      [(list from-line from-column to-line to-column)
       (define number (+ first-number index))
       (define from (cond [(< number from-line) columns] [(= number from-line) from-column] [else 0]))
       (define to (cond [(> number to-line) 0] [(= number to-line) to-column] [else columns]))
       (if (< from to)
           (list (band from to y 'selected))
           '())]
      [#f '()]))

  (define (cursor-items)
    (define column (send screen cursor-column))
    (define index (send screen cursor-line))
    (define glyph (vector-ref (row-glyphs (send screen line index)) column))
    (define x (x-of column))
    (define y (+ top (- (* index cell-height) scroll)))
    (define width (* cell-width (if (and (char? glyph) (= 2 (char-columns glyph))) 2 1)))
    (case cursor
      [(block)
       (cons (fill x y width cell-height 0 'accent)
             (if glyph
                 (list (words x (+ y (/ cell-height 2)) (if (char? glyph) (string glyph) glyph) 'code 'on-accent))
                 '()))]
      [else
       (list (fill x y width 1 0 'accent) (fill x (+ y cell-height -1) width 1 0 'accent)
             (fill x y 1 cell-height 0 'accent) (fill (+ x width -1) y 1 cell-height 0 'accent))]))

  (define lines
    (for/fold ([items '()]) ([index (in-range last-line (sub1 first-line) -1)])
      (append (line-items index) items)))
  (if (and cursor (<= first-line (send screen cursor-line) last-line))
      (append lines (cursor-items))
      lines))

(define (simple? glyph) (and (char? glyph) (char<? glyph #\rubout)))
(define (blank? text) (for/and ([char (in-string text)]) (char=? char #\space)))

(module+ test
  (require rackunit
           racket/list
           "emulator.rkt")

  (define cell (cells 10 20))
  (define (items-of text #:selected [selected #f] #:cursor [cursor #f] #:scroll [scroll 0] #:height [height 60])
    (define emulator (new emulator% [columns 20] [rows 3] [reply void]))
    (send emulator feed! (string->bytes/utf-8 text))
    (screen-view (send emulator get-screen) cell 0 0 height scroll
                 #:background '(255 255 255) #:foreground '(0 0 0) #:dark? #f
                 #:selected selected #:cursor cursor))
  (define (texts items)
    (for/list ([item items] #:when (words? item)) (list (words-x item) (words-middle item) (words-text item))))

  (test-case "text is drawn at its column, also after wide characters"
    (check-equal? (sort (texts (items-of "ab 中x\r\ny")) < #:key (λ (text) (+ (* 100 (cadr text)) (car text))))
                  '((0 10 "ab ") (30 10 "中") (50 10 "x              ") (0 30 "y                   "))))

  (test-case "text that is inverse has its colors exchanged"
    (define items (items-of "\e[31;42;7mx"))
    (define shown (findf words? items))
    (check-equal? (words-color shown) (rgb-of 2 #f))
    (check-equal? (map fill-color (filter fill? items)) (list (rgb-of 1 #f))))

  (test-case "neighboring backgrounds meet on whole pixels"
    (define emulator (new emulator% [columns 20] [rows 1] [reply void]))
    (send emulator feed! #"\e[41ma\e[42mbc\e[43md")
    (define fills
      (sort (filter fill? (screen-view (send emulator get-screen) (cells 7.3 20) 8 0 20 0 #:dark? #f
                                       #:background '(255 255 255) #:foreground '(0 0 0)))
            < #:key fill-x))
    (check-equal? (length fills) 3)
    (for ([before fills] [after (rest fills)])
      (check-equal? (+ (fill-x before) (fill-width before)) (fill-x after))
      (check-true (integer? (fill-x after)))))

  (test-case "bold, underlined and faint text looks different"
    (check-equal? (words-font (findf words? (items-of "\e[1mx"))) 'code-bold)
    (check-equal? (count fill? (items-of "\e[4mx")) 1)
    (check-equal? (words-color (findf words? (items-of "\e[2mx"))) '(115 115 115)))

  (test-case "only the lines in sight are drawn"
    (check-equal? (remove-duplicates (map cadr (texts (items-of "1\r\n2\r\n3\r\n4\r\n5" #:scroll 30)))) '(0 20 40 60)))

  (test-case "the selection spans lines"
    (check-equal? (for/list ([item (items-of "1\r\n2\r\n3" #:selected '(0 5 2 1))] #:when (fill? item))
                    (list (fill-x item) (fill-y item) (fill-width item)))
                  '((50 0 150) (0 20 200) (0 40 10))))

  (test-case "the cursor covers a wide character"
    (define (cursor-width text) (fill-width (findf fill? (items-of text #:cursor 'block))))
    (check-equal? (cursor-width "a") 10)
    (check-equal? (cursor-width "中\e[1G") 20)))
