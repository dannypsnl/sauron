#lang racket/base
(provide relocator)
(require racket/hash
         racket/list
         "lines.rkt")

(define (relocator analyzed current)
  (if (string=? analyzed current)
      (λ (start end) (values start end #t))
      (relocator-between analyzed current)))

(define (relocator-between analyzed current)
  (define old-starts (line-starts analyzed))
  (define new-starts (line-starts current))
  (define moved (moved-lines (lines-in analyzed old-starts) (lines-in current new-starts)))
  (λ (start end)
    (define line (line-at old-starts start))
    (define new-line (hash-ref moved line #f))
    (define new-start
      (vector-ref new-starts (or new-line (min line (sub1 (line-count new-starts))))))
    (define column (- start (vector-ref old-starts line)))
    (if new-line
        (values (+ new-start column) (+ new-start column (- end start)) #t)
        (values new-start new-start #f))))

(define (lines-in text starts)
  (for/list ([line (in-range (line-count starts))])
    (line-text text starts line)))

(define (moved-lines old new)
  (define same-before (length (take-common-prefix old new)))
  (define same-after
    (length (take-common-prefix (reverse (drop old same-before)) (reverse (drop new same-before)))))
  (define (changed lines)
    (for/list ([line (in-list (drop-right lines same-after))]
               [index (in-naturals)]
               #:unless (< index same-before))
      (cons line index)))
  (define new-indexes (only-once (changed new)))
  (hash-union
   (for/hash ([index (in-range same-before)]) (values index index))
   (for/hash ([distance (in-range 1 (add1 same-after))])
     (values (- (length old) distance) (- (length new) distance)))
   (for*/hash ([(line index) (in-hash (only-once (changed old)))]
               [new-index (in-value (hash-ref new-indexes line #f))]
               #:when new-index)
     (values index new-index))))

(define (only-once indexed-lines)
  (for/hash ([group (in-list (group-by car indexed-lines))]
             #:when (empty? (rest group)))
    (values (car (first group)) (cdr (first group)))))

(module+ test
  (require racket/string
           rackunit)

  (define (text . lines) (string-join lines "\n"))
  (define analyzed
    (text "(define (f) 1)" "" "(f)" "" "(g (f) 中文)" "(h)" "(h)" "(f)"))
  (define (start-of line [column 0])
    (+ column (vector-ref (line-starts analyzed) line)))

  (define (after-change current line column)
    (define-values (start end found?)
      ((relocator analyzed current) (start-of line column) (+ (start-of line column) 1)))
    (define starts (line-starts current))
    (define new-line (line-at starts start))
    (list new-line (- start (vector-ref starts new-line)) (- end start) found?))

  (test-case "an unchanged text keeps every position"
    (check-equal? (after-change analyzed 4 4) '(4 4 1 #t)))

  (test-case "positions follow lines added above, removed above and changed below"
    (check-equal? (after-change (string-append "(new)\n\n" analyzed) 4 4) '(6 4 1 #t))
    (check-equal? (after-change (text "(g (f) 中文)" "(h)" "(h)" "(f)") 4 4) '(0 4 1 #t))
    (check-equal? (after-change (string-append analyzed "\n(more)") 7 1) '(7 1 1 #t)))

  (test-case "lines between two changes are found by their text, when it is not repeated"
    (define current
      (text "(define (f) 2)" "" "(f)" "" "(new)" "(g (f) 中文)" "(h)" "(h)" "(h)" "(f 1)"))
    (check-equal? (after-change current 4 4) '(5 4 1 #t))
    (check-equal? (after-change current 5 1) '(5 0 0 #f)))

  (test-case "a position on a changed or removed line is not found"
    (check-equal? (after-change (string-replace analyzed "(g (f) 中文)" "(g  (f) 中文)") 4 4)
                  '(4 0 0 #f))
    (check-equal? (after-change "" 4 4) '(0 0 0 #f))))
