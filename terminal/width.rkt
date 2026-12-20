#lang racket/base

(provide char-columns)

(define wide-ranges
  '#(#x1100 #x115F #x231A #x231B #x2329 #x232A #x23E9 #x23EC #x23F0 #x23F0 #x23F3 #x23F3
     #x25FD #x25FE #x2614 #x2615 #x2648 #x2653 #x267F #x267F #x2693 #x2693 #x26A1 #x26A1
     #x26AA #x26AB #x26BD #x26BE #x26C4 #x26C5 #x26CE #x26CE #x26D4 #x26D4 #x26EA #x26EA
     #x26F2 #x26F3 #x26F5 #x26F5 #x26FA #x26FA #x26FD #x26FD #x2705 #x2705 #x270A #x270B
     #x2728 #x2728 #x274C #x274C #x274E #x274E #x2753 #x2755 #x2757 #x2757 #x2795 #x2797
     #x27B0 #x27B0 #x27BF #x27BF #x2B1B #x2B1C #x2B50 #x2B50 #x2B55 #x2B55 #x2E80 #x303E
     #x3041 #x33FF #x3400 #x4DBF #x4E00 #x9FFF #xA000 #xA4CF #xA960 #xA97F #xAC00 #xD7A3
     #xF900 #xFAFF #xFE10 #xFE19 #xFE30 #xFE6F #xFF00 #xFF60 #xFFE0 #xFFE6 #x16FE0 #x18DFF
     #x1AFF0 #x1B2FF #x1F004 #x1F004 #x1F0CF #x1F0CF #x1F18E #x1F18E #x1F191 #x1F19A
     #x1F200 #x1F320 #x1F32D #x1F335 #x1F337 #x1F37C #x1F37E #x1F393 #x1F3A0 #x1F3CA
     #x1F3CF #x1F3D3 #x1F3E0 #x1F3F0 #x1F3F4 #x1F3F4 #x1F3F8 #x1F43E #x1F440 #x1F440
     #x1F442 #x1F4FC #x1F4FF #x1F53D #x1F54B #x1F54E #x1F550 #x1F567 #x1F57A #x1F57A
     #x1F595 #x1F596 #x1F5A4 #x1F5A4 #x1F5FB #x1F64F #x1F680 #x1F6C5 #x1F6CC #x1F6CC
     #x1F6D0 #x1F6D2 #x1F6D5 #x1F6D7 #x1F6DC #x1F6DF #x1F6EB #x1F6EC #x1F6F4 #x1F6FC
     #x1F7E0 #x1F7EB #x1F7F0 #x1F7F0 #x1F90C #x1F93A #x1F93C #x1F945 #x1F947 #x1F9FF
     #x1FA70 #x1FAFF #x20000 #x2FFFD #x30000 #x3FFFD))

(define (wide? code)
  (let search ([low 0] [high (sub1 (quotient (vector-length wide-ranges) 2))])
    (and (<= low high)
         (let ([middle (quotient (+ low high) 2)])
           (cond
             [(< code (vector-ref wide-ranges (* 2 middle))) (search low (sub1 middle))]
             [(> code (vector-ref wide-ranges (add1 (* 2 middle)))) (search (add1 middle) high)]
             [else #t])))))

(define (char-columns char)
  (define code (char->integer char))
  (cond
    [(< code #x300) 1]
    [(memq (char-general-category char) '(mn me cf)) 0]
    [(and (>= code #x1100) (wide? code)) 2]
    [else 1]))

(module+ test
  (require rackunit)

  (test-case "Chinese, Japanese, Korean and emoji take two columns, accents none"
    (for ([text '("a|é─λ" "中あ한，🎉" "\u0301\u200D\uFE0F")] [columns '(1 2 0)])
      (for ([char (in-string text)])
        (check-equal? (char-columns char) columns (format "~s" char)))))

  (test-case "the ranges are in order"
    (define bounds (vector->list wide-ranges))
    (check-equal? bounds (sort bounds <=))))
