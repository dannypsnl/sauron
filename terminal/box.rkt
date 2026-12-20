#lang racket/base

(provide box-items)

(require "../drawing/layout.rkt")

(define arms
  (for/hasheqv ([entry (in-list '((#\─ left right) (#\━ left right) (#\│ up down) (#\┃ up down)
                                  (#\┌ right down) (#\┐ left down) (#\└ up right) (#\┘ up left)
                                  (#\╭ right down) (#\╮ left down) (#\╰ up right) (#\╯ up left)
                                  (#\├ up down right) (#\┤ up down left) (#\┬ left right down)
                                  (#\┴ left right up) (#\┼ left right up down)
                                  (#\╴ left) (#\╵ up) (#\╶ right) (#\╷ down)))])
    (values (car entry) (cdr entry))))

(define blocks
  (hasheqv #\█ '(0 0 1 1) #\▀ '(0 0 1 1/2) #\▄ '(0 1/2 1 1/2) #\▌ '(0 0 1/2 1) #\▐ '(1/2 0 1/2 1)
           #\▔ '(0 0 1 1/8) #\▏ '(0 0 1/8 1) #\▎ '(0 0 1/4 1) #\▍ '(0 0 3/8 1) #\▋ '(0 0 5/8 1)
           #\▊ '(0 0 3/4 1) #\▉ '(0 0 7/8 1) #\▁ '(0 7/8 1 1/8) #\▂ '(0 3/4 1 1/4) #\▃ '(0 5/8 1 3/8)
           #\▅ '(0 3/8 1 5/8) #\▆ '(0 1/4 1 3/4) #\▇ '(0 1/8 1 7/8)))

(define (box-items glyph x y width height color)
  (cond
    [(not (char? glyph)) #f]
    [(hash-ref arms glyph #f)
     => (λ (directions)
          (define thickness (if (memv glyph '(#\━ #\┃)) 2 1))
          (define-values (across down)
            (values (floor (+ x (/ (- width thickness) 2))) (floor (+ y (/ (- height thickness) 2)))))
          (for/list ([direction (in-list directions)])
            (case direction
              [(left) (fill x down (- (+ across thickness) x) thickness 0 color)]
              [(right) (fill across down (- (+ x width) across) thickness 0 color)]
              [(up) (fill across y thickness (- (+ down thickness) y) 0 color)]
              [(down) (fill across down thickness (- (+ y height) down) 0 color)])))]
    [(hash-ref blocks glyph #f)
     => (λ (part)
          (define-values (left top wide high) (apply values part))
          (list (fill (+ x (* width left)) (+ y (* height top)) (* width wide) (* height high) 0 color)))]
    [else #f]))

(module+ test
  (require rackunit)

  (define (covers? glyph x y)
    (for/or ([item (box-items glyph 10 20 8 16 'text)])
      (and (<= (fill-x item) x) (< x (+ (fill-x item) (fill-width item)))
           (<= (fill-y item) y) (< y (+ (fill-y item) (fill-height item))))))
  (define edges '((left 10 27.5) (right 17.5 27.5) (up 13.5 20) (down 13.5 35.5)))

  (test-case "lines reach the edges of their cell, so that they join"
    (for ([glyph '(#\─ #\│ #\┌ #\┘ #\┼ #\├)]
          [expected '((left right) (up down) (right down) (left up) (left right up down) (right up down))])
      (check-equal? (for/list ([edge edges] #:when (covers? glyph (cadr edge) (caddr edge))) (car edge))
                    expected (string glyph))))

  (test-case "other characters are left to the font"
    (check-false (box-items #\a 0 0 8 16 'text))
    (check-false (box-items "e\u0301" 0 0 8 16 'text))))
