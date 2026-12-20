#lang racket/base

(provide (struct-out span)
         code-kinds
         names-of
         backing-of
         uncolored
         colored?
         spans-at
         note-change
         advance)

(require racket/list
         racket/string
         racket/treelist
         syntax-color/lexer-contract
         syntax-color/module-lexer
         "text.rkt")

(struct span (start end kind) #:transparent)
(struct entry (column mode spans) #:transparent)
(struct region (first last) #:transparent)
(struct coloring (entries waiting reach) #:transparent)

(define usual-reach 100)
(define code-kinds '(symbol keyword comment string text constant hash-colon-keyword parenthesis error other))

(define (names-with prefix)
  (for/hasheq ([kind (in-list code-kinds)])
    (values kind (string->symbol (string-append prefix (symbol->string kind))))))
(define names (names-with "code-"))
(define names-in-comment (names-with "code-commented-"))
(define (names-of kind) (values (hash-ref names kind) (hash-ref names-in-comment kind)))
(define backings
  (for*/hasheq ([shown (in-list (list names names-in-comment))] [name (in-hash-values shown)])
    (values name (string->symbol (format "~a-backing" name)))))
(define (backing-of name) (hash-ref backings name #f))

(define (uncolored count)
  (coloring (make-treelist count (entry #f #f '())) (list (region 0 (sub1 count))) usual-reach))

(define (colored? colors) (null? (coloring-waiting colors)))
(define (spans-at colors line) (entry-spans (treelist-ref (coloring-entries colors) line)))

(define (note-change colors made)
  (define-values (first-line removed added) (values (change-first made) (change-removed made) (change-added made)))
  (define entries (coloring-entries colors))
  (define replaced
    (for/list ([index (in-range added)])
      (entry #f #f (if (< index removed) (entry-spans (treelist-ref entries (+ first-line index))) '()))))
  (define (moved line inside)
    (cond
      [(< line first-line) line]
      [(>= line (+ first-line removed)) (+ line (- added removed))]
      [else inside]))
  (define last-line (+ first-line added -1))
  (coloring (if (= removed added)
                (for/fold ([entries entries]) ([new (in-list replaced)] [line (in-naturals first-line)])
                  (treelist-set entries line new))
                (treelist-append (treelist-take entries first-line)
                                 (list->treelist replaced)
                                 (treelist-drop entries (+ first-line removed))))
            (merged (cons (region first-line last-line)
                          (for/list ([waiting (in-list (coloring-waiting colors))])
                            (region (moved (region-first waiting) first-line)
                                    (moved (region-last waiting) last-line)))))
            usual-reach))

(define (merged regions)
  (reverse
   (for/fold ([result '()]) ([next (in-list (sort regions < #:key region-first))])
     (if (and (pair? result) (<= (region-first next) (region-last (car result))))
         (cons (region (region-first (car result)) (max (region-last (car result)) (region-last next))) (cdr result))
         (cons next result)))))

(define (advance colors lines [near 0])
  (define-values (entries waiting reach)
    (values (coloring-entries colors) (coloring-waiting colors) (coloring-reach colors)))
  (define chosen (or (findf (λ (candidate) (>= (region-last candidate) near)) waiting) (car waiting)))
  (define start (known-start entries (region-first chosen)))
  (define end (min (treelist-length lines) (+ (region-first chosen) reach)))
  (define (waits? line)
    (for/or ([region (in-list waiting)]) (<= (region-first region) line (region-last region))))
  (define-values (made stopped finished?) (color-lines entries lines start end waits?))
  (define stuck? (and (not finished?) (<= stopped (region-first chosen))))
  (coloring (for/fold ([entries entries]) ([new (in-list made)] [line (in-naturals start)])
              (treelist-set entries line new))
            (merged (append (if finished? '() (list (region stopped stopped)))
                            (waiting-outside waiting start stopped)))
            (if stuck? (* 2 reach) usual-reach)))

(define (known-start entries line)
  (if (or (zero? line) (entry-column (treelist-ref entries line)))
      line
      (known-start entries (sub1 line))))

(define (waiting-outside waiting start stopped)
  (for/list ([area (in-list waiting)]
             #:when (or (< (region-first area) start) (>= (region-last area) stopped)))
    (if (< (region-first area) start)
        area
        (region (max stopped (region-first area)) (region-last area)))))

(define (color-lines entries lines start end waits?)
  (define opening (treelist-ref entries start))
  (define opening-column (or (entry-column opening) 0))
  (define code (code-between lines start opening-column end))
  (define-values (size to-the-end?) (values (string-length code) (= end (treelist-length lines))))
  (define port (open-input-string code))
  (port-count-lines! port)
  (define (length-of line) (string-length (treelist-ref lines line)))

  (define (stop-early line current done)
    (define known (dropf (cons current done) (λ (made) (not (entry-column made)))))
    (values (reverse known) (+ start (length known) -1) #f))

  (let next-token ([mode (entry-mode opening)]
                   [line start]
                   [line-start (- opening-column)]
                   [current (entry opening-column (entry-mode opening)
                                   (spans-between (entry-spans opening) 0 opening-column))]
                   [done '()])
    (define-values (lexeme type _paren token-start token-end _backup found-mode) (module-lexer* port 0 mode))
    (define ended? (or (eof-object? lexeme) (eq? (type-of type) 'eof)))
    (cond
      [(and ended? to-the-end?) (values (reverse (cons current done)) (treelist-length lines) #t)]
      [(or ended? (and (not to-the-end?) (> token-end size))) (stop-early line current done)]
      [else
       (define-values (from to) (values (sub1 token-start) (sub1 token-end)))
       (define kind (kind-of type))
       (let next-line ([line line] [line-start line-start] [current current] [done done])
         (define width (length-of line))
         (define with-token
           (add-span current (max 0 (- from line-start)) (min width (- to line-start)) kind))
         (cond
           [(> (- to line-start) width)
            (next-line (add1 line) (+ line-start width 1) (entry #f #f '()) (cons with-token done))]
           [(or (entry-column with-token) (dont-stop? found-mode))
            (next-token (continued found-mode) line line-start with-token done)]
           [else
            (define reached (entry (- to line-start) found-mode (entry-spans with-token)))
            (define before (treelist-ref entries line))
            (if (and (agree? before reached) (not (waits? line)))
                (values (reverse (cons (with-rest-of reached before) done)) (add1 line) #t)
                (next-token found-mode line line-start reached done))]))])))

(define (continued mode) (if (dont-stop? mode) (dont-stop-val mode) mode))
(define (agree? before reached)
  (and (eqv? (entry-column before) (entry-column reached))
       (equal? (entry-mode before) (entry-mode reached))))
(define (with-rest-of reached before)
  (for/fold ([made reached])
            ([kept (in-list (reverse (spans-between (entry-spans before) (entry-column reached) +inf.0)))])
    (add-span made (span-start kept) (span-end kept) (span-kind kept))))
(define (spans-between spans from to)
  (for/list ([kept (in-list spans)] #:when (and (> (span-end kept) from) (< (span-start kept) to)))
    (span (max from (span-start kept)) (if (< to (span-end kept)) to (span-end kept)) (span-kind kept))))

(define (code-between lines start column end)
  (string-join
   (cons (substring (treelist-ref lines start) column)
         (for/list ([line (in-range (add1 start) end)]) (treelist-ref lines line)))
   "\n"))

(define (type-of found) (if (hash? found) (hash-ref found 'type 'other) found))
(define (kind-of found)
  (define in-comment? (and (hash? found) (hash-ref found 'comment? #f)))
  (case (type-of found)
    [(white-space no-color) #f]
    [(sexp-comment) (hash-ref names 'comment)]
    [else (hash-ref (if in-comment? names-in-comment names) (type-of found) (hash-ref names 'other))]))

(define (add-span made start end kind)
  (define spans (entry-spans made))
  (cond
    [(or (not kind) (>= start end)) made]
    [(and (pair? spans) (= (span-end (car spans)) start) (eq? (span-kind (car spans)) kind))
     (struct-copy entry made [spans (cons (span (span-start (car spans)) end kind) (cdr spans))])]
    [else (struct-copy entry made [spans (cons (span start end kind) spans)])]))

(module+ test
  (require rackunit)

  (define (finish colors lines [steps 0])
    (if (colored? colors) (values colors steps) (finish (advance colors lines) lines (add1 steps))))
  (define (color-all source)
    (define-values (colors _steps) (finish (uncolored (line-count source)) (text-lines source)))
    colors)
  (define (kinds colors line)
    (for/list ([span (in-list (reverse (spans-at colors line)))])
      (list (span-start span) (span-end span) (span-kind span))))
  (define (all-spans colors source)
    (for/list ([line (line-count source)]) (spans-at colors line)))
  (define (change-text source colors edit)
    (define-values (edited changes) (edit source))
    (values edited (for/fold ([colors colors]) ([made (in-list changes)]) (note-change colors made))))

  (test-case "words get the kinds their language gives them"
    (define colors (color-all (string->text "#lang racket/base\n(f 12 \"a\nb\") ; c\n#;(g 1) #:k")))
    (check-equal? (kinds colors 0) '((0 17 code-other)))
    (check-equal? (kinds colors 1) '((0 1 code-parenthesis) (1 2 code-symbol) (3 5 code-constant) (6 8 code-string)))
    (check-equal? (kinds colors 2) '((0 2 code-string) (2 3 code-parenthesis) (4 7 code-comment)))
    (check-equal? (kinds colors 3)
                  '((0 2 code-comment) (2 3 code-commented-parenthesis) (3 4 code-commented-symbol)
                    (5 6 code-commented-constant) (6 7 code-commented-parenthesis) (8 11 code-hash-colon-keyword))))

  (test-case "positions are right after Chinese text"
    (check-equal? (kinds (color-all (string->text "#lang racket\n(中文 \"字\") 1")) 1)
                  '((0 1 code-parenthesis) (1 3 code-symbol) (4 7 code-string) (7 8 code-parenthesis) (9 10 code-constant))))

  (define long-source
    (string->text (string-join (cons "#lang racket/base" (for/list ([i 3000]) (format "(define (f~a x) \"s\" ~a)" i i))) "\n")))

  (test-case "a small change in a long file is colored in one step"
    (define-values (edited colors)
      (change-text long-source (color-all long-source)
                   (λ (source) (insert (select-only source (selection (spot 1500 9) (spot 1500 9) #f)) "\"a\""))))
    (define-values (again steps) (finish colors (text-lines edited)))
    (check-equal? steps 1)
    (check-equal? (all-spans again edited) (all-spans (color-all edited) edited)))

  (test-case "an unfinished string colors the rest of the file"
    (define-values (edited colors)
      (change-text long-source (color-all long-source)
                   (λ (source) (insert (select-only source (selection (spot 10 0) (spot 10 0) #f)) "\""))))
    (define-values (again _steps) (finish colors (text-lines edited)))
    (check-equal? (all-spans again edited) (all-spans (color-all edited) edited)))

  (define pieces '#("\"" "#|" "|#" ";" "\n" "(" ")" "#;" "a" "12" "中" " " "\n\n" "#\\" "\\" "|" "#<<E\n" "E\n" "#:k" "'"))
  (define (check-any-edits source rounds)
    (define (random-spot source)
      (clamp source (spot (random (line-count source)) (random 12))))
    (for/fold ([source source] [colors (color-all source)] #:result (void)) ([round rounds])
      (define chosen
        (for/fold ([source (select-only source (let ([at (random-spot source)]) (selection at at #f)))]) ([_ (random 3)])
          (define from (random-spot source))
          (select-also source (selection from (if (zero? (random 4)) (random-spot source) from) #f))))
      (define-values (edited noted)
        (change-text chosen colors (λ (source) (insert source (vector-ref pieces (random (vector-length pieces)))))))
      (define advanced (if (and (zero? (random 3)) (not (colored? noted))) (advance noted (text-lines edited) (random 10)) noted))
      (define again
        (if (zero? (random 2))
            (let-values ([(finished _steps) (finish advanced (text-lines edited))]) finished)
            advanced))
      (when (colored? again)
        (check-equal? (all-spans again edited) (all-spans (color-all edited) edited)))
      (values edited again)))

  (test-case "after any edits the colors are those of the whole file colored at once"
    (random-seed 7)
    (define small
      (string->text "#lang racket/base\n(define x 1)\n;; c\n#| a\nb |#\n(f \"s\nt\")\n#;(a\n b)\n(g 1 2)\n'(1 2)\n"))
    (for ([_ 40])
      (check-any-edits small 40))
    (check-any-edits (string->text "#lang scribble/base\n@title{a @b{c}}\ntext @f[1 \"2\"]{x\ny}\n\n@(g 1)\n") 60)))
