#lang racket/base

(provide newline-and-indent
         indent-lines)

(require racket/list
         racket/string
         syntax-color/racket-indentation
         "code-around.rkt"
         "coloring.rkt"
         "text.rkt")

(define other-notation #px"^#lang\\s+(at-exp|scribble|scribblings|rhombus|shrubbery|pollen|punct|datalog)\\b")
(define (racket-notation? source) (not (regexp-match? other-notation (line-at source 0))))

(define (starts-form? source colors line)
  (define shown (line-at source line))
  (define spans (spans-at colors line))
  (and (non-empty-string? shown)
       (memv (string-ref shown 0) '(#\( #\[ #\{))
       (or (null? spans) (eq? 'code-parenthesis (span-kind (last spans))))))

(define (amount-for source colors head-type line rewritten)
  (define last-start (+ line (length rewritten) -2))
  (define start
    (or (for/first ([earlier (in-range last-start -1 -1)] #:when (starts-form? source colors earlier)) earlier)
        0))
  (define code
    (string-join (append (for/list ([index (in-range start line)]) (line-at source index)) rewritten) "\n"))
  (racket-amount-to-indent (code-around code) (- (string-length code) (string-length (last rewritten)))
                           #:head-sexp-type head-type))

(define (newline-and-indent source colors head-type)
  (cond
    [(racket-notation? source)
     (define chosen
       (for/list ([found (in-list (text-selections source))])
         (define-values (start end) (values (selection-start found) (selection-end found)))
         (define-values (before after) (values (line-at source (spot-line start)) (line-at source (spot-line end))))
         (selection (spot (spot-line start) (string-length (string-trim (substring before 0 (spot-column start)) #:left? #f)))
                    (spot (spot-line end) (+ (spot-column end) (indentation (substring after (spot-column end)))))
                    #f)))
     (define indented
       (for/list ([found (in-list chosen)])
         (define-values (start end) (values (selection-start found) (selection-end found)))
         (define amount
           (amount-for source colors head-type (spot-line start)
                       (list (substring (line-at source (spot-line start)) 0 (spot-column start))
                             (substring (line-at source (spot-line end)) (spot-column end)))))
         (string-append "\n" (make-string amount #\space))))
     (insert-each (struct-copy text source [selections chosen]) indented)]
    [else (insert-newline source)]))

(define (indent-lines source colors head-type)
  (cond
    [(racket-notation? source)
     (define lines
       (remove-duplicates
        (append* (for/list ([chosen (in-list (text-selections source))])
                   (define-values (start end) (values (selection-start chosen) (selection-end chosen)))
                   (define ends-before? (and (> (spot-line end) (spot-line start)) (zero? (spot-column end))))
                   (range (spot-line start) (+ (spot-line end) (if ends-before? 0 1)))))))
     (for/fold ([indented source] [changes '()]) ([line (in-list lines)])
       (define shown (line-at indented line))
       (define-values (now wanted)
         (values (substring shown 0 (indentation shown))
                 (make-string (if (zero? line) 0 (amount-for indented colors head-type line (list shown))) #\space)))
       (define-values (replaced made)
         (if (string=? now wanted)
             (values indented '())
             (insert-each (select-only indented (selection (spot line 0) (spot line (string-length now)) #f)) (list wanted))))
       (values (with-selections (struct-copy text indented [lines (text-lines replaced)])
                 (moved-with line (string-length now) (string-length wanted)))
               (append changes made)))]
    [else (insert source "  ")]))

(define ((moved-with line now wanted) chosen)
  (define (moved place)
    (cond
      [(not (= (spot-line place) line)) place]
      [(<= (spot-column place) now) (spot line (if (selection-empty? chosen) wanted (min (spot-column place) wanted)))]
      [else (spot line (+ (spot-column place) (- wanted now)))]))
  (selection (moved (selection-anchor chosen)) (moved (selection-caret chosen)) #f))

(module+ test
  (require racket/treelist
           rackunit)

  (define head-type (racket-tabify-table->head-sexp-type racket-tabify-default-table))
  (define (edited code line column edit)
    (define source (select-only (string->text code) (let ([caret (spot line column)]) (selection caret caret #f))))
    (define colors (advance (uncolored (line-count source)) (text-lines source)))
    (define-values (result _changes) (edit source colors head-type))
    (define caret (selection-caret (main-selection result)))
    (list (text->string result) (spot-line caret) (spot-column caret)))

  (test-case "a new line is indented as its form asks for"
    (check-equal? (edited "#lang racket\n(define (f x) (g x))" 1 14 newline-and-indent)
                  '("#lang racket\n(define (f x)\n  (g x))" 2 2))
    (check-equal? (edited "(f one two)" 0 7 newline-and-indent) '("(f one\n   two)" 1 3))
    (check-equal? (edited "(let ([a 1] [b 2]) a)" 0 12 newline-and-indent) '("(let ([a 1]\n      [b 2]) a)" 1 6))
    (check-equal? (edited "(f \"a b\")" 0 5 newline-and-indent) '("(f \"a\nb\")" 1 0)))

  (define indented-code
    (string-append
     "(define-syntax-rule (twice body ...)\n  (begin\n    body ...\n    body ...))\n"
     "(define (f x #:key [key #f])\n  (cond\n    [(zero? x) 1]\n    [else\n     (for/fold ([sum 0]\n                [all '()])\n               ([i (in-range x)])\n"
     "       (values (+ sum i)\n               (cons i all)))])\n  (list 1\n        2\n        '(a\n          b)))"))
  (test-case "every line of a program is indented as DrRacket does it"
    (define source (string->text indented-code))
    (define flat (string->text (regexp-replace* #rx"(?m:^ +)" (text->string source) "")))
    (define colors (uncolored (line-count flat)))
    (define-values (result _changes) (indent-lines (select-all flat) colors head-type))
    (check-equal? (treelist->list (text-lines result)) (treelist->list (text-lines source)))))
