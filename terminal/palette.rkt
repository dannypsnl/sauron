#lang racket/base

(provide rgb-of
         mixed)

(require racket/math)

(define light
  '#((56 58 66) (200 50 45) (62 135 55) (160 105 0) (50 100 220) (160 40 160) (0 120 150) (110 112 120)
     (135 138 146) (222 75 65) (75 155 70) (185 125 0) (75 125 245) (185 70 185) (10 140 175) (70 72 80)))
(define dark
  '#((75 82 99) (224 108 117) (152 195 121) (229 192 123) (97 175 239) (198 120 221) (86 182 194) (205 208 214)
     (127 132 142) (240 135 143) (175 215 145) (240 210 150) (130 195 250) (215 150 235) (115 205 215) (245 246 248)))

(define (rgb-of index dark?)
  (cond
    [(< index 16) (vector-ref (if dark? dark light) index)]
    [(< index 232)
     (define offset (- index 16))
     (define (level step) (if (zero? step) 0 (+ 55 (* 40 step))))
     (map level (list (quotient offset 36) (modulo (quotient offset 6) 6) (modulo offset 6)))]
    [else
     (define gray (+ 8 (* 10 (- index 232))))
     (list gray gray gray)]))

(define (mixed from to amount)
  (for/list ([before (in-list from)] [after (in-list to)])
    (exact-round (+ (* (- 1 amount) before) (* amount after)))))

(module+ test
  (require rackunit)

  (test-case "the 256 colors are those of other terminals"
    (check-equal? (rgb-of 16 #f) '(0 0 0))
    (check-equal? (rgb-of 208 #f) '(255 135 0))
    (check-equal? (rgb-of 231 #t) '(255 255 255))
    (check-equal? (rgb-of 232 #t) '(8 8 8))
    (check-equal? (rgb-of 255 #t) '(238 238 238)))

  (test-case "every color can be read on the background of its scheme"
    (define (brightness color) (apply + (map * '(0.3 0.59 0.11) color)))
    (for ([index 16])
      (check-true (< (brightness (rgb-of index #f)) 175) (format "light ~a" index))
      (check-true (> (brightness (rgb-of index #t)) 75) (format "dark ~a" index)))))
