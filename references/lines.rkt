#lang racket/base
(provide line-starts
         line-count
         line-at
         line-text)

(define (line-starts text)
  (list->vector
   (cons 0
         (for/list ([character (in-string text)]
                    [next-line (in-naturals 1)]
                    #:when (char=? character #\newline))
           next-line))))

(define line-count vector-length)

(define (line-at starts position)
  (let loop ([low 0] [high (sub1 (line-count starts))])
    (define middle (quotient (+ low high 1) 2))
    (cond
      [(= low high) low]
      [(<= (vector-ref starts middle) position) (loop middle high)]
      [else (loop low (sub1 middle))])))

(define (line-text text starts line)
  (substring text
             (vector-ref starts line)
             (if (= (add1 line) (line-count starts))
                 (string-length text)
                 (sub1 (vector-ref starts (add1 line))))))

(module+ test
  (require rackunit)

  (define text "ab\n\n中文d\n")
  (define starts (line-starts text))
  (check-equal? starts #(0 3 4 8))
  (check-equal? (for/list ([position (in-range 9)]) (line-at starts position))
                '(0 0 0 1 2 2 2 2 3))
  (check-equal? (for/list ([line (in-range 4)]) (line-text text starts line))
                '("ab" "" "中文d" "")))
