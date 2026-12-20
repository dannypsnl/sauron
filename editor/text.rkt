#lang racket/base

(provide (struct-out spot)
         (struct-out selection)
         (struct-out text)
         (struct-out change)
         string->text
         text->string
         split-lines
         line-count
         line-at
         last-spot
         clamp
         spot<?
         selection-start
         selection-end
         selection-empty?
         selected-strings
         main-selection
         insert
         insert-each
         insert-newline
         indentation
         with-selections
         delete
         move
         move-lines
         select-all
         select-only
         select-also
         reselect-main
         select-next-occurrence
         add-caret
         keep-main
         word-around
         line-around
         next-grapheme
         visual-column)

(require racket/list
         racket/string
         racket/treelist)

(struct spot (line column) #:transparent)
(struct selection (anchor caret goal) #:transparent)
(struct change (first removed added) #:transparent)
(struct text (lines selections main) #:transparent)

(define tab-width 8)
(define wide #px"^[\u1100-\u115F\u2E80-\uA4CF\uAC00-\uD7A3\uF900-\uFAFF\uFE30-\uFE6F\uFF00-\uFF60\uFFE0-\uFFE6\U1F300-\U1FAFF\U20000-\U3FFFD]")

(define (string->text source)
  (text (list->treelist (split-lines source)) (list (caret-at (spot 0 0))) 0))
(define (text->string source)
  (string-join (treelist->list (text-lines source)) "\n"))

(define (split-lines source)
  (define end (string-length source))
  (let loop ([start 0] [at 0] [lines '()])
    (define (line) (string->immutable-string (substring source start at)))
    (cond
      [(= at end) (reverse (cons (line) lines))]
      [(char=? (string-ref source at) #\newline) (loop (add1 at) (add1 at) (cons (line) lines))]
      [(char=? (string-ref source at) #\return)
       (define next (if (and (< (add1 at) end) (char=? (string-ref source (add1 at)) #\newline)) (+ at 2) (add1 at)))
       (loop next next (cons (line) lines))]
      [else (loop start (add1 at) lines)])))

(define (line-count source) (treelist-length (text-lines source)))
(define (line-at source index) (treelist-ref (text-lines source) index))
(define (last-line lines) (sub1 (treelist-length lines)))
(define (line-end lines index) (spot index (string-length (treelist-ref lines index))))
(define (last-spot source) (line-end (text-lines source) (last-line (text-lines source))))
(define (clamp source place)
  (define line (max 0 (min (spot-line place) (last-line (text-lines source)))))
  (spot line (max 0 (min (spot-column place) (string-length (line-at source line))))))

(define (spot<? a b)
  (or (< (spot-line a) (spot-line b))
      (and (= (spot-line a) (spot-line b)) (< (spot-column a) (spot-column b)))))
(define (earlier a b) (if (spot<? b a) b a))
(define (later a b) (if (spot<? a b) b a))

(define (caret-at place [goal #f]) (selection place place goal))
(define (selection-start chosen) (earlier (selection-anchor chosen) (selection-caret chosen)))
(define (selection-end chosen) (later (selection-anchor chosen) (selection-caret chosen)))
(define (selection-empty? chosen) (equal? (selection-anchor chosen) (selection-caret chosen)))
(define (main-selection source) (list-ref (text-selections source) (text-main source)))

(define (arrange lines selections main)
  (define newest (selection-caret (list-ref selections main)))
  (define arranged (merge-overlapping (sort selections spot<? #:key selection-start)))
  (define (covers? chosen)
    (not (or (spot<? newest (selection-start chosen)) (spot<? (selection-end chosen) newest))))
  (text lines arranged
        (or (index-where arranged (λ (chosen) (equal? (selection-caret chosen) newest)))
            (index-where arranged covers?))))

(define (merge-overlapping sorted)
  (reverse
   (for/fold ([merged (list (car sorted))]) ([next (in-list (cdr sorted))])
     (if (overlapping? (car merged) next)
         (cons (join (car merged) next) (cdr merged))
         (cons next merged)))))
(define (overlapping? before after)
  (define-values (end start) (values (selection-end before) (selection-start after)))
  (or (spot<? start end)
      (and (equal? start end) (or (selection-empty? before) (selection-empty? after)))))
(define (join before after)
  (define-values (start end)
    (values (selection-start before) (later (selection-end before) (selection-end after))))
  (define backward? (or (spot<? (selection-caret before) (selection-anchor before))
                        (spot<? (selection-caret after) (selection-anchor after))))
  (cond
    [(equal? start end) before]
    [backward? (selection end start #f)]
    [else (selection start end #f)]))

(struct shift (line lines columns))
(define (shifted place moved)
  (spot (+ (spot-line place) (shift-lines moved))
        (if (= (spot-line place) (shift-line moved))
            (+ (spot-column place) (shift-columns moved))
            (spot-column place))))

(define (insert-each source strings)
  (define-values (lines carets changes _moved)
    (for/fold ([lines (text-lines source)] [carets '()] [changes '()] [moved (shift -1 0 0)])
              ([chosen (in-list (text-selections source))] [string (in-list strings)])
      (define-values (original-end pieces) (values (selection-end chosen) (split-lines string)))
      (define-values (start end) (values (shifted (selection-start chosen) moved) (shifted original-end moved)))
      (define caret (end-of-inserted start pieces))
      (define made
        (change (spot-line start) (add1 (- (spot-line end) (spot-line start))) (length pieces)))
      (values (replace-lines lines start end pieces)
              (cons (caret-at caret) carets)
              (if (and (equal? start end) (equal? pieces '(""))) changes (cons made changes))
              (shift (spot-line original-end)
                     (- (spot-line caret) (spot-line original-end))
                     (- (spot-column caret) (spot-column original-end))))))
  (values (arrange lines (reverse carets) (text-main source)) (reverse changes)))

(define (end-of-inserted start pieces)
  (if (null? (cdr pieces))
      (spot (spot-line start) (+ (spot-column start) (string-length (car pieces))))
      (spot (+ (spot-line start) (sub1 (length pieces))) (string-length (last pieces)))))

(define (replace-lines lines start end pieces)
  (define-values (first-line end-line) (values (spot-line start) (spot-line end)))
  (define before (substring (treelist-ref lines first-line) 0 (spot-column start)))
  (define after (substring (treelist-ref lines end-line) (spot-column end)))
  (cond
    [(and (= first-line end-line) (null? (cdr pieces)))
     (treelist-set lines first-line (string-append-immutable before (car pieces) after))]
    [else
     (define-values (opening others)
       (if (null? (cdr pieces))
           (values (string-append-immutable before (car pieces) after) '())
           (values (string-append-immutable before (car pieces))
                   (append (drop-right (cdr pieces) 1)
                           (list (string-append-immutable (last pieces) after))))))
     (treelist-append (treelist-take lines first-line)
                      (list->treelist (cons opening others))
                      (treelist-drop lines (add1 end-line)))]))

(define (insert source string)
  (insert-each source (map (λ (_) string) (text-selections source))))

(define (insert-newline source)
  (insert-each source
               (for/list ([chosen (in-list (text-selections source))])
                 (define start (selection-start chosen))
                 (define line (line-at source (spot-line start)))
                 (string-append "\n" (substring line 0 (min (spot-column start) (indentation line)))))))

(define (indentation line)
  (or (for/first ([char (in-string line)] [at (in-naturals)] #:unless (memv char '(#\space #\tab))) at)
      (string-length line)))

(define (delete source motion)
  (insert (with-selections source
            (λ (chosen) (if (selection-empty? chosen) (extended source chosen motion) chosen)))
          ""))

(define (with-selections source change)
  (arrange (text-lines source) (map change (text-selections source)) (text-main source)))

(define (extended source chosen motion)
  (selection (selection-anchor chosen) (destination (text-lines source) (selection-caret chosen) motion) #f))

(define (move source motion [select? #f])
  (with-selections source
    (λ (chosen)
      (cond
        [select? (extended source chosen motion)]
        [(selection-empty? chosen) (caret-at (selection-caret (extended source chosen motion)))]
        [(eq? motion 'left) (caret-at (selection-start chosen))]
        [(eq? motion 'right) (caret-at (selection-end chosen))]
        [else (caret-at (selection-caret (extended source chosen motion)))]))))

(define (move-lines source count [select? #f])
  (with-selections source
    (λ (chosen)
      (define-values (caret goal) (vertically (text-lines source) chosen count))
      (selection (if select? (selection-anchor chosen) caret) caret goal))))

(define (vertically lines chosen count)
  (define caret (selection-caret chosen))
  (define goal (or (selection-goal chosen) (visual-column (treelist-ref lines (spot-line caret)) (spot-column caret))))
  (define target (+ (spot-line caret) count))
  (values (cond
            [(< target 0) (spot 0 0)]
            [(> target (last-line lines)) (line-end lines (last-line lines))]
            [else (spot target (column-near (treelist-ref lines target) goal))])
          goal))

(define (destination lines from motion)
  (define-values (line column) (values (spot-line from) (spot-column from)))
  (define shown (treelist-ref lines line))
  (define (or-line-before inside) (if (and (zero? column) (> line 0)) (line-end lines (sub1 line)) (spot line (inside))))
  (define (or-line-after inside)
    (if (and (= column (string-length shown)) (< line (last-line lines))) (spot (add1 line) 0) (spot line (inside))))
  (case motion
    [(left) (or-line-before (λ () (previous-grapheme shown column)))]
    [(right) (or-line-after (λ () (next-grapheme shown column)))]
    [(word-left) (or-line-before (λ () (word-start shown (skip-backward shown column 'space))))]
    [(word-right) (or-line-after (λ () (word-end shown (skip-forward shown column 'space))))]
    [(line-start) (spot line (if (= column (indentation shown)) 0 (indentation shown)))]
    [(line-end) (line-end lines line)]
    [(back-to-line-start)
     (or-line-before (λ () (if (> column (indentation shown)) (indentation shown) 0)))]
    [(on-to-line-end) (or-line-after (λ () (string-length shown)))]
    [(document-start) (spot 0 0)]
    [(document-end) (line-end lines (last-line lines))]))

(define (plain? char) (char<? #\u1F char #\u7F))

(define (next-grapheme line column)
  (define end (string-length line))
  (cond
    [(>= column end) end]
    [(and (plain? (string-ref line column)) (or (= (add1 column) end) (plain? (string-ref line (add1 column)))))
     (add1 column)]
    [else (+ column (string-grapheme-span line column))]))

(define (previous-grapheme line column)
  (cond
    [(zero? column) 0]
    [(and (plain? (string-ref line (sub1 column))) (or (= column 1) (plain? (string-ref line (- column 2)))))
     (sub1 column)]
    [else
     (let loop ([at 0])
       (define next (next-grapheme line at))
       (if (>= next column) at (loop next)))]))

(define (kind-of char)
  (cond
    [(char-whitespace? char) 'space]
    [(memv char '(#\( #\) #\[ #\] #\{ #\} #\" #\' #\` #\, #\;)) 'mark]
    [(and (char>? char #\u2FFF) (memq (char-general-category char) '(po ps pe))) 'mark]
    [else 'word]))
(define (skip-forward line column kind)
  (let loop ([at column])
    (if (and (< at (string-length line)) (eq? (kind-of (string-ref line at)) kind)) (loop (add1 at)) at)))
(define (skip-backward line column kind)
  (let loop ([at column])
    (if (and (> at 0) (eq? (kind-of (string-ref line (sub1 at))) kind)) (loop (sub1 at)) at)))
(define (word-start line column)
  (if (zero? column) 0 (skip-backward line column (kind-of (string-ref line (sub1 column))))))
(define (word-end line column)
  (if (= column (string-length line)) column (skip-forward line column (kind-of (string-ref line column)))))

(define (visual-width line at before)
  (define char (string-ref line at))
  (cond
    [(char=? char #\tab) (- tab-width (modulo before tab-width))]
    [(char<? char #\u1100) 1]
    [(regexp-match? wide line at) 2]
    [else 1]))
(define (visual-column line column)
  (let loop ([at 0] [seen 0])
    (if (>= at column) seen (loop (next-grapheme line at) (+ seen (visual-width line at seen))))))
(define (column-near line goal)
  (let loop ([at 0] [seen 0])
    (cond
      [(or (>= seen goal) (= at (string-length line))) at]
      [else
       (define width (visual-width line at seen))
       (if (> (- (+ seen width) goal) (- goal seen)) at (loop (next-grapheme line at) (+ seen width)))])))

(define (select-all source)
  (text (text-lines source) (list (selection (spot 0 0) (last-spot source) #f)) 0))
(define (select-only source chosen)
  (text (text-lines source) (list chosen) 0))
(define (select-also source chosen)
  (arrange (text-lines source) (cons chosen (text-selections source)) 0))
(define (reselect-main source chosen)
  (arrange (text-lines source) (list-set (text-selections source) (text-main source) chosen) (text-main source)))
(define (keep-main source)
  (define main (main-selection source))
  (select-only source (if (= 1 (length (text-selections source))) (caret-at (selection-caret main)) main)))

(define (add-caret source direction)
  (define outermost ((if (> direction 0) last first) (text-selections source)))
  (define target (+ (spot-line (selection-caret outermost)) direction))
  (cond
    [(<= 0 target (last-line (text-lines source)))
     (define-values (caret goal) (vertically (text-lines source) outermost direction))
     (select-also source (caret-at caret goal))]
    [else source]))

(define (word-around source place)
  (define line (line-at source (spot-line place)))
  (define column (spot-column place))
  (define kind
    (let ([touched (append (if (< column (string-length line)) (list (kind-of (string-ref line column))) '())
                           (if (> column 0) (list (kind-of (string-ref line (sub1 column)))) '()))])
      (or (and (memq 'word touched) 'word) (if (pair? touched) (car touched) 'space))))
  (selection (spot (spot-line place) (skip-backward line column kind))
             (spot (spot-line place) (skip-forward line column kind)) #f))
(define (line-around source place)
  (define line (spot-line place))
  (selection (spot line 0)
             (if (= line (last-line (text-lines source))) (last-spot source) (spot (add1 line) 0)) #f))

(define (select-next-occurrence source)
  (define main (main-selection source))
  (cond
    [(selection-empty? main) (reselect-main source (word-around source (selection-caret main)))]
    [(= (spot-line (selection-anchor main)) (spot-line (selection-caret main)))
     (define found (occurrence-after source (selected-string source main) (selection-end main)))
     (if found (select-also source found) source)]
    [else source]))

(define (occurrence-after source wanted from)
  (define count (line-count source))
  (define (taken? place)
    (for/or ([chosen (in-list (text-selections source))])
      (and (equal? (selection-start chosen) place) (not (selection-empty? chosen)))))
  (for/or ([step (in-range (add1 count))])
    (define index (modulo (+ (spot-line from) step) count))
    (define line (line-at source index))
    (let loop ([column (if (zero? step) (spot-column from) 0)])
      (define found (string-find (substring line column) wanted))
      (define start (and found (spot index (+ column found))))
      (cond
        [(not start) #f]
        [(taken? start) (loop (+ (spot-column start) (string-length wanted)))]
        [else (selection start (spot index (+ (spot-column start) (string-length wanted))) #f)]))))

(define (selected-string source chosen)
  (define-values (start end) (values (selection-start chosen) (selection-end chosen)))
  (define-values (first-line end-line) (values (spot-line start) (spot-line end)))
  (if (= first-line end-line)
      (substring (line-at source first-line) (spot-column start) (spot-column end))
      (string-join
       (append (list (substring (line-at source first-line) (spot-column start)))
               (for/list ([line (in-range (add1 first-line) end-line)]) (line-at source line))
               (list (substring (line-at source end-line) 0 (spot-column end))))
       "\n")))
(define (selected-strings source)
  (map (λ (chosen) (selected-string source chosen)) (text-selections source)))

(module+ test
  (require rackunit)

  (define (marked pattern)
    (define-values (plain marks)
      (for/fold ([plain ""] [marks '()] #:result (values plain (reverse marks))) ([char (in-string pattern)])
        (if (memv char '(#\| #\< #\>))
            (values plain (cons (cons char (string-length plain)) marks))
            (values (string-append plain (string char)) marks))))
    (define source (string->text plain))
    (define (place offset)
      (define before (split-lines (substring plain 0 offset)))
      (spot (sub1 (length before)) (string-length (last before))))
    (define selections
      (let loop ([marks marks])
        (cond
          [(null? marks) '()]
          [(char=? (caar marks) #\|) (cons (caret-at (place (cdar marks))) (loop (cdr marks)))]
          [else (cons (selection (place (cdar marks)) (place (cdadr marks)) #f) (loop (cddr marks)))])))
    (arrange (text-lines source) selections (sub1 (length selections))))
  (define (shown source)
    (define marks
      (append* (for/list ([chosen (text-selections source)])
                 (if (selection-empty? chosen)
                     (list (cons (selection-caret chosen) "|"))
                     (list (cons (selection-start chosen) "<") (cons (selection-end chosen) ">"))))))
    (string-join
     (for/list ([line (text-lines source)] [index (in-naturals)])
       (for/fold ([line line]) ([mark (reverse marks)] #:when (= (spot-line (car mark)) index))
         (string-append (substring line 0 (spot-column (car mark))) (cdr mark) (substring line (spot-column (car mark))))))
     "\n"))
  (define (after-edit pattern edit)
    (define-values (result _changes) (edit (marked pattern)))
    (shown result))
  (define (after-move pattern . moves)
    (shown (for/fold ([source (marked pattern)]) ([step moves]) (step source))))
  (define ((go motion) source) (move source motion))
  (define ((select motion) source) (move source motion #t))

  (test-case "typing writes at every caret and replaces every selection"
    (check-equal? (after-edit "a|b|c" (λ (source) (insert source "x"))) "ax|bx|c")
    (check-equal? (after-edit "<one> and <two>" (λ (source) (insert source "x"))) "x| and x|")
    (check-equal? (after-edit "a|\nb|" (λ (source) (insert source "1\n2"))) "a1\n2|\nb1\n2|")
    (check-equal? (after-edit "<a\nb>c|d" (λ (source) (insert source "x"))) "x|cx|d"))

  (test-case "an edit tells which lines it replaced"
    (define-values (_result changes) (insert (marked "a|\nb|\n<c\nd>") "1\n2"))
    (check-equal? changes (list (change 0 1 2) (change 2 1 2) (change 4 2 2))))

  (test-case "a new line keeps the indentation of the line before"
    (check-equal? (after-edit "  (a|)" insert-newline) "  (a\n  |)")
    (check-equal? (after-edit " |  a" insert-newline) " \n |  a"))

  (test-case "deleting removes whole visible characters"
    (check-equal? (after-edit "e\u0301👨‍👩‍👧|" (λ (source) (delete source 'left))) "e\u0301|")
    (check-equal? (after-edit "e\u0301|" (λ (source) (delete source 'left))) "|")
    (check-equal? (after-edit "|👨‍👩‍👧a" (λ (source) (delete source 'right))) "|a")
    (check-equal? (after-edit "a\n|b" (λ (source) (delete source 'left))) "a|b")
    (check-equal? (after-edit "a|\nb" (λ (source) (delete source 'right))) "a|b"))

  (test-case "deleting words from carets in the same word deletes it once"
    (check-equal? (after-edit "x fo|o|" (λ (source) (delete source 'word-left))) "x |"))

  (test-case "deleting to the start of a line stops at its code, then at the line, then joins the line before"
    (define (back source) (delete source 'back-to-line-start))
    (check-equal? (after-edit "a\n  bc|d" back) "a\n  |d")
    (check-equal? (after-edit "a\n  |d" back) "a\n|d")
    (check-equal? (after-edit "a\n|  d" back) "a|  d"))

  (test-case "carets that meet become one"
    (check-equal? (after-move "a|b|" (go 'left) (go 'left)) "|ab")
    (check-equal? (after-move "ab|c<de>" (select 'right) (select 'right)) "ab<cde>"))

  (test-case "moving by words stops at parentheses"
    (check-equal? (after-move "(define| (f-x y))" (go 'word-right)) "(define (|f-x y))")
    (check-equal? (after-move "(define (f-x| y))" (go 'word-left)) "(define (|f-x y))"))

  (test-case "moving to the start of a line goes to its code first"
    (check-equal? (after-move "  ab|" (go 'line-start)) "  |ab")
    (check-equal? (after-move "  |ab" (go 'line-start)) "|  ab"))

  (test-case "an arrow leaves a selection at its edge"
    (check-equal? (after-move "a<bc>d" (go 'left)) "a|bcd")
    (check-equal? (after-move "a<bc>d" (go 'right)) "abc|d"))

  (test-case "moving over a short line comes back to the same column"
    (define ((down count) source) (move-lines source count))
    (check-equal? (after-move "abcd|\na\nabcdef" (down 1)) "abcd\na|\nabcdef")
    (check-equal? (after-move "abcd|\na\nabcdef" (down 1) (down 1)) "abcd\na\nabcd|ef")
    (check-equal? (after-move "中文|\nabcdef" (down 1)) "中文\nabcd|ef"))

  (test-case "carets are added above and below"
    (define ((more direction) source) (add-caret source direction))
    (check-equal? (after-move "abc\nab|c\nabc" (more 1) (more -1)) "ab|c\nab|c\nab|c")
    (check-equal? (after-move "a|" (more 1)) "a|"))

  (test-case "the word at the caret is selected, then its next occurrences"
    (check-equal? (after-move "f|oo foo\nfoo" select-next-occurrence) "<foo> foo\nfoo")
    (check-equal? (after-move "foo f|oo\nfoo" select-next-occurrence select-next-occurrence select-next-occurrence)
                  "<foo> <foo>\n<foo>")
    (check-equal? (after-move "<foo> bar" select-next-occurrence) "<foo> bar"))

  (test-case "each selection is copied, and each gets its own text back"
    (define source (marked "<one> <two\nthree>"))
    (check-equal? (selected-strings source) '("one" "two\nthree"))
    (define-values (pasted _changes) (insert-each source '("1" "2")))
    (check-equal? (shown pasted) "1| 2|"))

  (test-case "lines end the same way whatever the file uses"
    (check-equal? (split-lines "a\r\nb\rc\n") '("a" "b" "c" ""))))
