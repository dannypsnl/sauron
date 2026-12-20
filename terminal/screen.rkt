#lang racket/base

(provide screen%
         plain
         (struct-out style)
         (struct-out row)
         most-history)

(require racket/class
         racket/string
         "width.rkt")

(struct style (foreground background bold? faint? underline? inverse?) #:transparent)
(struct row (glyphs styles wrapped?) #:mutable)
(struct cursor (x y pen))

(define plain (style #f #f #f #f #f #f))
(define most-history 10000)
(define blank #\space)
(define wide-tail #f)

(define (blank-row columns [look plain])
  (row (make-vector columns blank) (make-vector columns look) #f))

(define (erased-look pen)
  (if (style-background pen) (struct-copy style plain [background (style-background pen)]) plain))

(define screen%
  (class object%
    (init-field columns rows)
    (super-new)

    (define lines (build-vector rows (λ (_) (blank-row columns))))
    (define main-lines #f)
    (define-values (x y) (values 0 0))
    (define wrap-next? #f)
    (define pen plain)
    (define-values (top bottom) (values 0 (sub1 rows)))
    (define saved (cursor 0 0 plain))
    (define saved-main #f)
    (define tab-stops (make-hasheqv))
    (define cleared-tabs? #f)
    (field [wraps? #t] [inserts? #f] [from-margin? #f])

    (define history (make-vector most-history #f))
    (define-values (history-start history-count dropped) (values 0 0 0))

    (define/public (get-columns) columns)
    (define/public (get-rows) rows)
    (define/public (cursor-column) x)
    (define/public (cursor-row) y)
    (define/public (cursor-row-in-margins) (if from-margin? (- y top) y))
    (define/public (alternate?) (and main-lines #t))
    (define/public (get-pen) pen)
    (define/public (set-pen! new-pen) (set! pen new-pen))

    (define (shown-history) (if main-lines 0 history-count))
    (define/public (line-count) (+ (shown-history) rows))
    (define/public (line index)
      (define above (shown-history))
      (if (< index above)
          (vector-ref history (modulo (+ history-start index) most-history))
          (vector-ref lines (- index above))))
    (define/public (first-line-number) (+ dropped (- history-count (shown-history))))
    (define/public (cursor-line) (+ (shown-history) y))

    (define (remember! old)
      (cond
        [(= history-count most-history)
         (vector-set! history history-start old)
         (set! history-start (modulo (add1 history-start) most-history))
         (set! dropped (add1 dropped))]
        [else
         (vector-set! history (modulo (+ history-start history-count) most-history) old)
         (set! history-count (add1 history-count))]))
    (define (recall!)
      (set! history-count (sub1 history-count))
      (define index (modulo (+ history-start history-count) most-history))
      (begin0 (vector-ref history index)
              (vector-set! history index #f)))
    (define/public (forget-history!)
      (set! dropped (+ dropped history-count))
      (vector-fill! history #f)
      (set!-values (history-start history-count) (values 0 0)))

    (define (current-line) (vector-ref lines y))

    (define (set-cell! cells column glyph look)
      (vector-set! (row-glyphs cells) column glyph)
      (vector-set! (row-styles cells) column look))
    (define (split-wide! cells column)
      (define glyphs (row-glyphs cells))
      (when (< 0 column (vector-length glyphs))
        (unless (vector-ref glyphs column)
          (vector-set! glyphs (sub1 column) blank)
          (vector-set! glyphs column blank))))
    (define (erase-cells! cells from to)
      (split-wide! cells from)
      (split-wide! cells to)
      (define look (erased-look pen))
      (for ([column (in-range from (min to (vector-length (row-glyphs cells))))])
        (set-cell! cells column blank look)))

    (define/public (print! char)
      (define cells (vector-ref lines y))
      (define glyphs (row-glyphs cells))
      (define column x)
      (cond
        [(and (char<? char #\u300) (< column (sub1 columns)) (not inserts?)
              (vector-ref glyphs column) (vector-ref glyphs (add1 column)))
         (vector-set! glyphs column char)
         (vector-set! (row-styles cells) column pen)
         (set! x (add1 column))]
        [else (print-anywhere! char)]))

    (define (print-anywhere! char)
      (define width (char-columns char))
      (cond
        [(zero? width) (add-to-previous! char)]
        [else
         (when (and wraps? (or wrap-next? (> (+ x width) columns)))
           (set-row-wrapped?! (current-line) #t)
           (set! x 0)
           (line-feed!))
         (define column (max 0 (min x (- columns width))))
         (define cells (current-line))
         (when inserts?
           (insert-cells! width))
         (split-wide! cells column)
         (split-wide! cells (+ column width))
         (set-cell! cells column char pen)
         (when (and (= width 2) (> columns 1))
           (set-cell! cells (add1 column) wide-tail pen))
         (set! x (min (sub1 columns) (+ column width)))
         (set! wrap-next? (>= (+ column width) columns))]))

    (define (add-to-previous! char)
      (define glyphs (row-glyphs (current-line)))
      (define before (if wrap-next? x (sub1 x)))
      (define column (if (and (> before 0) (not (vector-ref glyphs before))) (sub1 before) before))
      (when (>= column 0)
        (define glyph (vector-ref glyphs column))
        (define text (if (char? glyph) (string glyph) glyph))
        (when (< (string-length text) 16)
          (vector-set! glyphs column (string-append text (string char))))))

    (define/public (move-to! column line)
      (define-values (lowest highest) (if from-margin? (values bottom top) (values (sub1 rows) 0)))
      (set! x (max 0 (min column (sub1 columns))))
      (set! y (max highest (min (+ line highest) lowest)))
      (set! wrap-next? #f))
    (define/public (move-to-column! column)
      (set! x (max 0 (min column (sub1 columns))))
      (set! wrap-next? #f))
    (define/public (move-by! right down)
      (define-values (highest lowest)
        (values (if (>= y top) top 0) (if (<= y bottom) bottom (sub1 rows))))
      (set! y (max highest (min (+ y down) lowest)))
      (move-to-column! (+ x right)))

    (define/public (line-feed!)
      (set! wrap-next? #f)
      (cond
        [(= y bottom) (scroll-up! 1)]
        [(< y (sub1 rows)) (set! y (add1 y))]))
    (define/public (reverse-line-feed!)
      (set! wrap-next? #f)
      (cond
        [(= y top) (scroll-down! 1)]
        [(> y 0) (set! y (sub1 y))]))

    (define (shift-up! from to count)
      (define shift (min count (add1 (- to from))))
      (vector-copy! lines from lines (+ from shift) (add1 to))
      (for ([index (in-range (- (add1 to) shift) (add1 to))])
        (vector-set! lines index (blank-row columns (erased-look pen)))))
    (define (shift-down! from to count)
      (define shift (min count (add1 (- to from))))
      (vector-copy! lines (+ from shift) lines from (- (add1 to) shift))
      (for ([index (in-range from (+ from shift))])
        (vector-set! lines index (blank-row columns (erased-look pen)))))

    (define/public (scroll-up! count)
      (when (and (zero? top) (not main-lines))
        (for ([index (in-range (min count (add1 bottom)))])
          (remember! (vector-ref lines index))))
      (shift-up! top bottom count))
    (define/public (scroll-down! count) (shift-down! top bottom count))
    (define/public (insert-lines! count)
      (when (<= top y bottom)
        (shift-down! y bottom count)
        (move-to-column! 0)))
    (define/public (delete-lines! count)
      (when (<= top y bottom)
        (shift-up! y bottom count)
        (move-to-column! 0)))

    (define/public (set-margins! new-top new-bottom)
      (when (< -1 new-top new-bottom rows)
        (set!-values (top bottom) (values new-top new-bottom))
        (move-to! 0 0)))

    (define/public (erase-in-line! part)
      (define cells (current-line))
      (define end (vector-length (row-glyphs cells)))
      (set! wrap-next? #f)
      (case part
        [(after) (set-row-wrapped?! cells #f) (erase-cells! cells x end)]
        [(before) (erase-cells! cells 0 (add1 x))]
        [(all) (set-row-wrapped?! cells #f) (erase-cells! cells 0 end)]))
    (define/public (erase-in-display! part)
      (define (erase-lines! from to)
        (for ([index (in-range from to)])
          (vector-set! lines index (blank-row columns (erased-look pen)))))
      (case part
        [(after) (erase-in-line! 'after) (erase-lines! (add1 y) rows)]
        [(before) (erase-lines! 0 y) (erase-in-line! 'before)]
        [(all) (set! wrap-next? #f) (erase-lines! 0 rows)]))
    (define/public (erase-characters! count)
      (set! wrap-next? #f)
      (erase-cells! (current-line) x (+ x count)))

    (define/public (insert-cells! count)
      (shift-cells! (min count (- columns x)) #t))
    (define/public (delete-cells! count)
      (shift-cells! (min count (- columns x)) #f))
    (define (shift-cells! shift insert?)
      (define cells (current-line))
      (set! wrap-next? #f)
      (split-wide! cells x)
      (unless insert? (split-wide! cells (+ x shift)))
      (for ([cells (list (row-glyphs cells) (row-styles cells))])
        (if insert?
            (vector-copy! cells (+ x shift) cells x (- columns shift))
            (vector-copy! cells x cells (+ x shift) columns)))
      (define look (erased-look pen))
      (for ([column (if insert? (in-range x (+ x shift)) (in-range (- columns shift) columns))])
        (set-cell! cells column blank look))
      (when insert? (drop-cut-wide! cells)))
    (define (drop-cut-wide! cells)
      (define glyph (vector-ref (row-glyphs cells) (sub1 columns)))
      (define char (cond [(char? glyph) glyph] [(string? glyph) (string-ref glyph 0)] [else #f]))
      (when (and char (= 2 (char-columns char)))
        (vector-set! (row-glyphs cells) (sub1 columns) blank)))

    (define (tab-stop? column)
      (hash-ref tab-stops column (and (not cleared-tabs?) (zero? (modulo column 8)))))
    (define/public (tab! count)
      (define step (if (negative? count) -1 1))
      (for ([_ (in-range (abs count))])
        (let next ([column (+ x step)])
          (if (or (<= column 0) (>= column (sub1 columns)) (tab-stop? column))
              (move-to-column! column)
              (next (+ column step))))))
    (define/public (set-tab-stop!) (hash-set! tab-stops x #t))
    (define/public (clear-tab-stop!) (hash-set! tab-stops x #f))
    (define/public (clear-tab-stops!)
      (hash-clear! tab-stops)
      (set! cleared-tabs? #t))

    (define/public (save-cursor!) (set! saved (cursor x y pen)))
    (define/public (restore-cursor!)
      (set! pen (cursor-pen saved))
      (set! x (min (cursor-x saved) (sub1 columns)))
      (set! y (min (cursor-y saved) (sub1 rows)))
      (set! wrap-next? #f))

    (define/public (show-alternate! on?)
      (cond
        [(and on? (not main-lines))
         (set! main-lines lines)
         (set! saved-main (cursor x y pen))
         (set! lines (build-vector rows (λ (_) (blank-row columns))))
         (reset-margins!)]
        [(and (not on?) main-lines)
         (set! lines main-lines)
         (set! main-lines #f)
         (set! x (min (cursor-x saved-main) (sub1 columns)))
         (set! y (min (cursor-y saved-main) (sub1 rows)))
         (set! pen (cursor-pen saved-main))
         (set! wrap-next? #f)
         (reset-margins!)]))
    (define (reset-margins!)
      (set!-values (top bottom) (values 0 (sub1 rows))))

    (define/public (reset!)
      (show-alternate! #f)
      (set! pen plain)
      (set!-values (wraps? inserts? from-margin?) (values #t #f #f))
      (hash-clear! tab-stops)
      (set! cleared-tabs? #f)
      (set! saved (cursor 0 0 plain))
      (reset-margins!)
      (erase-in-display! 'all)
      (move-to! 0 0))

    (define/public (resize! new-columns new-rows)
      (unless (and (= new-columns columns) (= new-rows rows))
        (define old-rows rows)
        (set!-values (columns rows) (values new-columns new-rows))
        (cond
          [main-lines
           (define-values (kept main-y) (fit-main main-lines (cursor-y saved-main) old-rows))
           (set! main-lines kept)
           (set! saved-main (cursor (cursor-x saved-main) main-y (cursor-pen saved-main)))
           (set! lines
                 (build-vector rows (λ (index) (if (< index old-rows) (widen (vector-ref lines index)) (blank-row columns)))))]
          [else
           (define-values (kept new-y) (fit-main lines y old-rows))
           (set! lines kept)
           (set! y new-y)])
        (set! x (min x (sub1 columns)))
        (set! y (min y (sub1 rows)))
        (set! wrap-next? #f)
        (reset-margins!)))

    (define (widen cells)
      (define missing (- columns (vector-length (row-glyphs cells))))
      (when (positive? missing)
        (define (longer cells filler)
          (define wider (make-vector columns filler))
          (vector-copy! wider 0 cells)
          wider)
        (set-row-glyphs! cells (longer (row-glyphs cells) blank))
        (set-row-styles! cells (longer (row-styles cells) plain)))
      cells)

    (define (fit-main old cursor-line old-rows)
      (define removable
        (for/sum ([index (in-range (sub1 old-rows) cursor-line -1)]
                  #:break (not (empty-row? (vector-ref old index))))
          1))
      (define surplus (max 0 (- old-rows rows)))
      (define pushed (min cursor-line (- surplus (min surplus removable))))
      (for ([index (in-range pushed)])
        (remember! (vector-ref old index)))
      (define pulled (min history-count (max 0 (- rows old-rows))))
      (define above (for/fold ([recalled '()]) ([_ (in-range pulled)]) (cons (widen (recall!)) recalled)))
      (define kept
        (for/list ([index (in-range pushed (min old-rows (+ pushed rows)))])
          (widen (vector-ref old index))))
      (define found (append above kept))
      (values (list->vector
               (append found (for/list ([_ (in-range (- rows (length found)))]) (blank-row columns))))
              (+ (- cursor-line pushed) pulled)))

    (define/public (text-between from-line from-column to-line to-column)
      (define first-number (first-line-number))
      (define last-index (sub1 (line-count)))
      (string-append*
       (for/list ([number (in-range from-line (add1 to-line))]
                  #:when (<= 0 (- number first-number) last-index))
         (define cells (line (- number first-number)))
         (define end (if (= number to-line) to-column (vector-length (row-glyphs cells))))
         (define text (row-text cells (if (= number from-line) from-column 0) end))
         (cond
           [(= number to-line) (if (>= end columns) (string-trim text #:left? #f) text)]
           [(row-wrapped? cells) text]
           [else (string-append (string-trim text #:left? #f) "\n")]))))))

(define (row-text cells from to)
  (define glyphs (row-glyphs cells))
  (define output (open-output-string))
  (for ([column (in-range from (min to (vector-length glyphs)))])
    (define glyph (vector-ref glyphs column))
    (when glyph (display glyph output)))
  (get-output-string output))

(define (empty-row? cells)
  (and (for/and ([glyph (in-vector (row-glyphs cells))]) (eqv? glyph blank))
       (for/and ([look (in-vector (row-styles cells))]) (not (style-background look)))))

(module+ test
  (require rackunit)

  (define (type! screen text)
    (for ([char (in-string text)])
      (case char
        [(#\newline) (send screen move-to-column! 0) (send screen line-feed!)]
        [else (send screen print! char)])))
  (define (open-screen columns rows [text ""])
    (define screen (new screen% [columns columns] [rows rows]))
    (type! screen text)
    screen)
  (define (texts screen)
    (for/list ([index (send screen line-count)])
      (string-trim (row-text (send screen line index) 0 (send screen get-columns)) #:left? #f)))
  (define (cursor-of screen) (list (send screen cursor-column) (send screen cursor-row)))

  (test-case "a full line continues on the next one only when more is typed"
    (define screen (open-screen 4 2 "abcd"))
    (check-equal? (cursor-of screen) '(3 0))
    (type! screen "e")
    (check-equal? (texts screen) '("abcd" "e"))
    (check-equal? (cursor-of screen) '(1 1)))

  (test-case "a wide character takes two columns, and moves to the next line when one is left"
    (define screen (open-screen 5 2 "中文字"))
    (check-equal? (texts screen) '("中文" "字"))
    (check-equal? (cursor-of screen) '(2 1)))

  (test-case "overwriting half of a wide character removes all of it"
    (for ([column '(2 3)] [expected '("a x b" "a  xb")])
      (define screen (open-screen 10 1 "a 中b"))
      (send screen move-to! column 0)
      (type! screen "x")
      (check-equal? (car (texts screen)) expected)))

  (test-case "an accent joins the character before it, also at the end of a line"
    (check-equal? (texts (open-screen 4 1 "e\u0301a")) '("e\u0301a"))
    (check-equal? (texts (open-screen 2 1 "ae\u0301")) '("ae\u0301"))
    (check-equal? (texts (open-screen 4 1 "中\u0301")) '("中\u0301")))

  (test-case "lines that leave the top are kept in the history, up to a limit"
    (define screen (open-screen 10 2 "1\n2\n3\n4"))
    (check-equal? (texts screen) '("1" "2" "3" "4"))
    (for ([i (+ most-history 5)]) (type! screen (format "\n~a" i)))
    (check-equal? (send screen line-count) (+ most-history 2))
    (check-equal? (send screen first-line-number) 7)
    (check-equal? (car (texts screen)) "3"))

  (test-case "lines that scroll inside margins stay out of the history, when the margins leave the top alone"
    (define screen (open-screen 10 4 "a\nb\nc\nd"))
    (send screen set-margins! 1 2)
    (send screen move-to! 0 2)
    (type! screen "\nnew")
    (check-equal? (texts screen) '("a" "c" "new" "d")))

  (test-case "lines are inserted and deleted between the cursor and the bottom margin"
    (define screen (open-screen 10 4 "a\nb\nc\nd"))
    (send screen set-margins! 0 2)
    (send screen move-to! 0 1)
    (send screen insert-lines! 1)
    (check-equal? (texts screen) '("a" "" "b" "d"))
    (send screen delete-lines! 1)
    (check-equal? (texts screen) '("a" "b" "" "d")))

  (test-case "characters are inserted, deleted and erased"
    (define (after act! [text "abcdef"])
      (define screen (open-screen 6 1 text))
      (send screen move-to! 2 0)
      (act! screen)
      (car (texts screen)))
    (check-equal? (after (λ (screen) (send screen insert-cells! 2))) "ab  cd")
    (check-equal? (after (λ (screen) (send screen delete-cells! 2))) "abef")
    (check-equal? (after (λ (screen) (send screen delete-cells! 99))) "ab")
    (check-equal? (after (λ (screen) (send screen erase-characters! 2))) "ab  ef")
    (check-equal? (after (λ (screen) (send screen insert-cells! 1)) "ab中文") "ab 中"))

  (test-case "erasing keeps the background that is set"
    (define screen (open-screen 3 1 "abc"))
    (send screen set-pen! (struct-copy style plain [background 4] [bold? #t]))
    (send screen erase-in-display! 'all)
    (check-equal? (vector-ref (row-styles (send screen line 0)) 2) (struct-copy style plain [background 4])))

  (test-case "a full-screen program leaves the screen as it was"
    (define screen (open-screen 10 2 "1\n2\n3"))
    (send screen show-alternate! #t)
    (check-equal? (texts screen) '("" ""))
    (type! screen "x\ny\nz")
    (check-equal? (texts screen) '("y" "z"))
    (send screen show-alternate! #f)
    (check-equal? (texts screen) '("1" "2" "3"))
    (check-equal? (cursor-of screen) '(1 1)))

  (test-case "a lower screen pushes lines into the history, a higher one takes them back"
    (define screen (open-screen 10 4 "1\n2\n3\n4"))
    (send screen resize! 10 2)
    (check-equal? (texts screen) '("1" "2" "3" "4"))
    (check-equal? (cursor-of screen) '(1 1))
    (send screen resize! 10 5)
    (check-equal? (texts screen) '("1" "2" "3" "4" ""))
    (check-equal? (cursor-of screen) '(1 3)))

  (test-case "empty lines below the cursor go first when the screen gets lower"
    (define screen (open-screen 10 5 "1\n2"))
    (send screen resize! 10 2)
    (check-equal? (texts screen) '("1" "2")))

  (test-case "text cut off by a narrow screen is back when it is wide again"
    (define screen (open-screen 10 1 "abcdefgh"))
    (send screen resize! 4 1)
    (check-equal? (texts screen) '("abcd"))
    (send screen resize! 12 1)
    (check-equal? (texts screen) '("abcdefgh")))

  (test-case "the screen can be resized while a full-screen program runs"
    (define screen (open-screen 10 4 "1\n2\n3\n4"))
    (send screen show-alternate! #t)
    (send screen move-to! 0 0)
    (type! screen "full")
    (for ([size '((4 2) (1 1) (20 8))])
      (send/apply screen resize! size))
    (check-equal? (car (texts screen)) "full")
    (send screen show-alternate! #f)
    (check-equal? (texts screen) '("1" "2" "3" "4" "" "" "" "")))

  (test-case "copied text joins wrapped lines and drops the empty ends of the others"
    (define screen (open-screen 4 4 "abcdef\nx\ny 中"))
    (check-equal? (send screen text-between 0 1 3 4) "bcdef\nx\ny 中")
    (check-equal? (send screen text-between 2 0 2 1) "x")
    (check-equal? (send screen text-between 0 0 0 2) "ab"))

  (test-case "tabs stop every eight columns, or where they were set"
    (define screen (open-screen 30 1))
    (define (after-tab) (send screen tab! 1) (send screen cursor-column))
    (check-equal? (list (after-tab) (after-tab)) '(8 16))
    (send screen tab! -1)
    (check-equal? (send screen cursor-column) 8)
    (send screen clear-tab-stops!)
    (send screen move-to! 3 0)
    (send screen set-tab-stop!)
    (send screen move-to! 0 0)
    (check-equal? (list (after-tab) (after-tab)) '(3 29))))
