#lang racket/base

(provide key->bytes)

(require racket/class)

(define mac? (eq? (system-type 'os) 'macosx))

(define letters
  (hasheq 'up "A" 'down "B" 'right "C" 'left "D" 'home "H" 'end "F" 'f1 "P" 'f2 "Q" 'f3 "R" 'f4 "S"))
(define numbers
  (hasheqv 'insert 2 #\rubout 3 'prior 5 'next 6 'f5 15 'f6 17 'f7 18 'f8 19 'f9 20 'f10 21 'f11 23 'f12 24))

(define (key->bytes event #:application-arrows? [application-arrows? #f] #:mac? [mac? mac?])
  (define key (send event get-key-code))
  (define shift? (send event get-shift-down))
  (define control? (send event get-control-down))
  (define alt? (or (send event get-alt-down) (and (not mac?) (send event get-meta-down))))
  (define types-character? (or (send event get-control+meta-is-altgr) (and mac? alt? (not control?))))
  (define modifiers (+ 1 (if shift? 1 0) (if alt? 2 0) (if control? 4 0)))
  (define (after-escape bytes) (if alt? (bytes-append #"\e" bytes) bytes))
  (cond
    [(and mac? (send event get-meta-down)) #f]
    [(hash-ref letters key #f)
     => (λ (letter)
          (string->bytes/utf-8
           (cond
             [(> modifiers 1) (format "\e[1;~a~a" modifiers letter)]
             [(or application-arrows? (memq key '(f1 f2 f3 f4))) (string-append "\eO" letter)]
             [else (string-append "\e[" letter)])))]
    [(hash-ref numbers key #f)
     => (λ (number)
          (string->bytes/utf-8
           (if (> modifiers 1) (format "\e[~a;~a~~" number modifiers) (format "\e[~a~~" number))))]
    [else
     (case key
       [(#\return numpad-enter) (after-escape #"\r")]
       [(#\backspace) (after-escape (if control? #"\b" #"\177"))]
       [(#\tab) (if shift? #"\e[Z" #"\t")]
       [(escape) #"\e"]
       [(#\nul) #f]
       [else
        (and (char? key)
             (cond
               [types-character? (string->bytes/utf-8 (string key))]
               [control? (let ([controlled (control-character key)]) (and controlled (after-escape controlled)))]
               [else (after-escape (string->bytes/utf-8 (string key)))]))])]))

(define (control-character key)
  (define code (char->integer (char-upcase key)))
  (cond
    [(< code 32) (bytes code)]
    [(<= 64 code 95) (bytes (- code 64))]
    [(memv key '(#\space #\2)) (bytes 0)]
    [(char=? key #\/) (bytes 31)]
    [(char=? key #\?) (bytes 127)]
    [else #f]))

(module+ test
  (require (only-in racket/gui/base key-event%)
           rackunit)

  (define (typed code #:shift [shift #f] #:control [control #f] #:alt [alt #f] #:meta [meta #f]
                 #:mac? [mac? #t] #:application-arrows? [application? #f])
    (key->bytes (new key-event% [key-code code] [shift-down shift] [control-down control] [alt-down alt] [meta-down meta])
                #:mac? mac? #:application-arrows? application?))

  (test-case "characters are sent as they are, also Chinese"
    (check-equal? (typed #\a) #"a")
    (check-equal? (typed #\A #:shift #t) #"A")
    (check-equal? (typed #\中) (string->bytes/utf-8 "中")))

  (test-case "ctrl sends control characters"
    (for ([key '(#\c #\C #\d #\[ #\space #\_ #\\)] [expected '(3 3 4 27 0 31 28)])
      (check-equal? (typed key #:control #t) (bytes expected))))

  (test-case "enter, backspace, tab, escape and delete"
    (check-equal? (map typed '(#\return #\backspace #\tab escape #\rubout))
                  '(#"\r" #"\177" #"\t" #"\e" #"\e[3~"))
    (check-equal? (typed #\tab #:shift #t) #"\e[Z"))

  (test-case "arrows change with the mode of the program, and tell modifiers"
    (check-equal? (typed 'up) #"\e[A")
    (check-equal? (typed 'up #:application-arrows? #t) #"\eOA")
    (check-equal? (typed 'left #:alt #t) #"\e[1;3D")
    (check-equal? (typed 'right #:control #t #:shift #t #:application-arrows? #t) #"\e[1;6C"))

  (test-case "option types characters on a Mac, alt is a prefix elsewhere"
    (check-equal? (typed #\å #:alt #t) (string->bytes/utf-8 "å"))
    (check-equal? (typed #\f #:alt #t #:mac? #f) #"\ef")
    (check-equal? (typed #\f #:meta #t #:mac? #f) #"\ef"))

  (test-case "keys that are not for the terminal are left to DrRacket"
    (check-false (typed #\s #:meta #t))
    (for ([key '(shift control release wheel-up #\nul)])
      (check-false (typed key)))))
