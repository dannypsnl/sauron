#lang racket/gui

(provide code-at
         breakable-near)

(define longest-code 200)

(define (code-at text start end)
  (define-values (from to) (values (max 0 start) (min end (send text last-position))))
  (if (< from to)
      (string-normalize-spaces (send text get-text from (min to (+ from longest-code))))
      ""))

(define (breakable-near text breakpoints)
  (define cursor (send text get-start-position))
  (define line (send text position-paragraph cursor))
  (define-values (start end)
    (values (send text paragraph-start-position line) (send text paragraph-end-position line)))
  (define on-line
    (for/list ([(position state) (in-hash breakpoints)]
               #:when (and (not state) (<= start (sub1 position) (sub1 end))))
      position))
  (define-values (before after) (partition (λ (position) (<= (sub1 position) cursor)) on-line))
  (cond
    [(pair? before) (apply max before)]
    [(pair? after) (apply min after)]
    [else #f]))

(module+ test
  (require rackunit)

  (define (text-with content cursor)
    (define text (new text%))
    (send text insert content)
    (send text set-position cursor)
    text)

  (test-case "Add takes the breakable place before the cursor, or else the first after it, on the same line"
    (define breakpoints (make-hash '((1 . #f) (4 . #f) (12 . #f))))
    (define (near cursor) (breakable-near (text-with "(f (g 1))\n (h)" cursor) breakpoints))
    (check-equal? (near 5) 4)
    (check-equal? (near 1) 1)
    (check-equal? (near 10) 12))

  (test-case "Add is not offered where nothing can be paused, or where a breakpoint already is"
    (define text (text-with "(f 1)\n; note" 8))
    (check-false (breakable-near text (make-hash '((1 . #f)))))
    (send text set-position 0)
    (check-false (breakable-near text (make-hash '((1 . #t))))))

  (test-case "code is shown on one line and cut"
    (check-equal? (code-at (text-with "(f\n   1)" 0) 0 8) "(f 1)")
    (check-equal? (code-at (text-with "(f)" 0) 0 100) "(f)")
    (check-equal? (string-length (code-at (text-with (make-string 5000 #\a) 0) 0 5000)) 200)))
