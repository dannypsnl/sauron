#lang racket/base

(provide matching-pair
         close-with)

(require racket/list
         "coloring.rkt"
         "text.rkt")

(define closers (hasheqv #\( #\) #\[ #\] #\{ #\}))
(define (opens? char) (hash-has-key? closers char))
(define (closes? char) (and (memv char '(#\) #\] #\})) #t))

(define (kind-at source colors place)
  (for/first ([shown (in-list (spans-at colors (spot-line place)))]
              #:when (<= (span-start shown) (spot-column place) (sub1 (span-end shown))))
    (span-kind shown)))
(define (char-at source place)
  (define line (line-at source (spot-line place)))
  (and (< -1 (spot-column place) (string-length line)) (string-ref line (spot-column place))))
(define (parenthesis? kind) (memq kind '(code-parenthesis code-commented-parenthesis)))

(define (walk source colors from kind forward? reached?)
  (define-values (counts back) (if forward? (values opens? closes?) (values closes? opens?)))
  (define step (if forward? 1 -1))
  (let next-line ([index (spot-line from)] [column (spot-column from)] [inside '()])
    (define line (and (< -1 index (line-count source)) (line-at source index)))
    (define spans (if line (spans-at colors index) '()))
    (and line
         (let next-span ([spans (if forward? (reverse spans) spans)] [inside inside])
           (cond
             [(null? spans) (next-line (+ index step) #f inside)]
             [(not (eq? (span-kind (car spans)) kind)) (next-span (cdr spans) inside)]
             [else
              (define-values (start end) (values (span-start (car spans)) (min (span-end (car spans)) (string-length line))))
              (let next-char ([at (if forward? (max start (or column start)) (min (sub1 end) (or column end)))] [inside inside])
                (define char (and (<= start at (sub1 end)) (string-ref line at)))
                (cond
                  [(not char) (next-span (cdr spans) inside)]
                  [(counts char) (next-char (+ at step) (cons char inside))]
                  [(not (back char)) (next-char (+ at step) inside)]
                  [(reached? inside) (cons (spot index at) char)]
                  [(null? inside) #f]
                  [else (next-char (+ at step) (cdr inside))]))])))))

(define (matching-pair source colors)
  (define caret (selection-caret (main-selection source)))
  (define before (spot (spot-line caret) (sub1 (spot-column caret))))
  (define (pair-from place wanted?)
    (define char (char-at source place))
    (define kind (kind-at source colors place))
    (and char (wanted? char) (parenthesis? kind)
         (let* ([forward? (opens? char)]
                [found (walk source colors place kind forward? (λ (inside) (and (pair? inside) (null? (cdr inside)))))]
                [other (and found (cdr found))])
           (and found
                (eqv? (hash-ref closers (if forward? char other)) (if forward? other char))
                (list place (car found))))))
  (or (pair-from before closes?) (pair-from caret opens?) (pair-from before opens?) (pair-from caret closes?)))

(define (close-with source colors typed)
  (for/list ([chosen (in-list (text-selections source))])
    (define place (selection-start chosen))
    (define before (spot (spot-line place) (sub1 (spot-column place))))
    (define line (line-at source (spot-line place)))
    (define literal?
      (or (memq (kind-at source colors before) '(code-comment code-error))
          (and (eq? (kind-at source colors before) 'code-string) (eq? (kind-at source colors place) 'code-string))
          (regexp-match? #rx"#\\\\$" (substring line 0 (spot-column place)))))
    (define opener (and (not literal?) (walk source colors before 'code-parenthesis #f null?)))
    (if opener (string (hash-ref closers (cdr opener))) typed)))

(module+ test
  (require rackunit)

  (define (with-caret code line column use)
    (define source (select-only (string->text code) (let ([caret (spot line column)]) (selection caret caret #f))))
    (use source (advance (uncolored (line-count source)) (text-lines source))))

  (test-case "the parenthesis at the caret is shown with its partner, those in strings do not count"
    (define code "#lang racket\n(f \")\"\n   [g #\\)])")
    (check-equal? (with-caret code 1 0 matching-pair) (list (spot 1 0) (spot 2 10)))
    (check-equal? (with-caret code 2 11 matching-pair) (list (spot 2 10) (spot 1 0)))
    (check-false (with-caret code 1 4 matching-pair))
    (check-false (with-caret "#lang racket\n(a]" 1 0 matching-pair)))

  (test-case "a closing parenthesis becomes the one that is asked for"
    (define (typed code column)
      (with-caret (string-append "#lang racket\n" code) 1 column (λ (source colors) (close-with source colors ")"))))
    (check-equal? (typed "(let ([a (b)" 12) '("]"))
    (check-equal? (typed "(let ([a (b)]" 13) '(")"))
    (check-equal? (typed "[a #\\" 5) '(")"))
    (check-equal? (typed "[a \"b\"" 5) '(")"))
    (check-equal? (typed "" 0) '(")"))))
