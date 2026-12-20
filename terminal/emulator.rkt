#lang racket/base

(provide emulator%)

(require racket/class
         racket/list
         racket/match
         racket/string
         "parser.rkt"
         "screen.rkt")

(define line-drawing
  (for/hasheqv ([from (in-string "`afgjklmnopqrstuvwxyz{|}~")]
                [to (in-string "◆▒°±┘┐┌└┼⎺⎻─⎼⎽├┤┴┬│≤≥π≠£·")])
    (values from to)))

(define emulator%
  (class object%
    (init columns rows)
    (init-field reply [on-message void]
                [default-colors (λ () (values '(0 0 0) '(255 255 255)))])
    (super-new)

    (define screen (new screen% [columns columns] [rows rows]))
    (define last-printed #f)
    (define drawing-sets (vector #f #f))
    (define drawing-set 0)
    (field [cursor-visible? #t] [application-arrows? #f] [bracketed-paste? #f])

    (define/public (get-screen) screen)
    (define/public (feed! received [start 0] [end (bytes-length received)])
      (send parser feed! received start end))
    (define/public (resize! columns rows) (send screen resize! columns rows))

    (define (print char)
      (define shown
        (if (vector-ref drawing-sets drawing-set) (hash-ref line-drawing char char) char))
      (set! last-printed shown)
      (send screen print! shown))

    (define (control char)
      (case char
        [(#\backspace) (send screen move-to-column! (sub1 (send screen cursor-column)))]
        [(#\tab) (send screen tab! 1)]
        [(#\newline #\vtab #\page) (send screen line-feed!)]
        [(#\return) (send screen move-to-column! 0)]
        [(#\u0E) (set! drawing-set 1)]
        [(#\u0F) (set! drawing-set 0)]
        [else (void)]))

    (define (escape intermediates final)
      (match* (intermediates final)
        [("" #\7) (send screen save-cursor!)]
        [("" #\8) (send screen restore-cursor!)]
        [("" #\D) (send screen line-feed!)]
        [("" #\E)
         (send screen move-to-column! 0)
         (send screen line-feed!)]
        [("" #\M) (send screen reverse-line-feed!)]
        [("" #\H) (send screen set-tab-stop!)]
        [("" #\c) (reset!)]
        [("(" _) (vector-set! drawing-sets 0 (char=? final #\0))]
        [(")" _) (vector-set! drawing-sets 1 (char=? final #\0))]
        [(_ _) (void)]))

    (define (reset!)
      (send screen reset!)
      (set!-values (cursor-visible? application-arrows? bracketed-paste?) (values #t #f #f))
      (set! drawing-sets (vector #f #f))
      (set! drawing-set 0))

    (define (csi prefix parameters intermediates final)
      (define (parameter index [default 0])
        (define given (and (< index (length parameters)) (list-ref parameters index)))
        (if (exact-integer? given) given default))
      (define count (max 1 (parameter 0 1)))
      (define (part) (case (parameter 0) [(0) 'after] [(1) 'before] [else 'all]))
      (match* (prefix intermediates final)
        [("" "" #\@) (send screen insert-cells! count)]
        [("" "" #\A) (send screen move-by! 0 (- count))]
        [("" "" (or #\B #\e)) (send screen move-by! 0 count)]
        [("" "" (or #\C #\a)) (send screen move-by! count 0)]
        [("" "" #\D) (send screen move-by! (- count) 0)]
        [("" "" #\E)
         (send screen move-by! 0 count)
         (send screen move-to-column! 0)]
        [("" "" #\F)
         (send screen move-by! 0 (- count))
         (send screen move-to-column! 0)]
        [("" "" (or #\G #\`)) (send screen move-to-column! (sub1 count))]
        [("" "" (or #\H #\f)) (send screen move-to! (sub1 (max 1 (parameter 1 1))) (sub1 count))]
        [("" "" #\d) (send screen move-to! (send screen cursor-column) (sub1 count))]
        [("" "" #\I) (send screen tab! count)]
        [("" "" #\Z) (send screen tab! (- count))]
        [("" "" #\g)
         (case (parameter 0)
           [(0) (send screen clear-tab-stop!)]
           [(3) (send screen clear-tab-stops!)]
           [else (void)])]
        [((or "" "?") "" #\J)
         (if (= (parameter 0) 3)
             (send screen forget-history!)
             (send screen erase-in-display! (part)))]
        [((or "" "?") "" #\K) (send screen erase-in-line! (part))]
        [("" "" #\L) (send screen insert-lines! count)]
        [("" "" #\M) (send screen delete-lines! count)]
        [("" "" #\P) (send screen delete-cells! count)]
        [("" "" #\X) (send screen erase-characters! count)]
        [("" "" #\S) (send screen scroll-up! (min count (send screen get-rows)))]
        [("" "" #\T) (send screen scroll-down! count)]
        [("" "" #\b)
         (when last-printed
           (for ([_ (in-range (min count (* (send screen get-columns) (send screen get-rows))))])
             (send screen print! last-printed)))]
        [("" "" #\m) (send screen set-pen! (changed-style (send screen get-pen) parameters))]
        [("" "" #\r)
         (send screen set-margins!
               (sub1 count)
               (sub1 (let ([bottom (parameter 1 0)]) (if (zero? bottom) (send screen get-rows) bottom))))]
        [("" "" #\s) (send screen save-cursor!)]
        [("" "" #\u) (send screen restore-cursor!)]
        [("" "" #\h) (when (= (parameter 0) 4) (set-field! inserts? screen #t))]
        [("" "" #\l) (when (= (parameter 0) 4) (set-field! inserts? screen #f))]
        [("?" "" (or #\h #\l))
         (for ([mode (in-list parameters)])
           (set-mode! mode (char=? final #\h)))]
        [("" "!" #\p) (reset!)]
        [("" "" #\n)
         (case (parameter 0)
           [(5) (reply #"\e[0n")]
           [(6) (answer "\e[~a;~aR" (add1 (send screen cursor-row-in-margins)) (add1 (send screen cursor-column)))]
           [else (void)])]
        [("" "" #\c) (reply #"\e[?62;22c")]
        [(">" "" #\c) (reply #"\e[>0;0;0c")]
        [("" "" #\t)
         (when (= (parameter 0) 18)
           (answer "\e[8;~a;~at" (send screen get-rows) (send screen get-columns)))]
        [((or "" "?") "$" #\p) (answer "\e[~a~a;0$y" prefix (parameter 0))]
        [(_ _ _) (void)]))

    (define (answer form . values)
      (reply (string->bytes/utf-8 (apply format form values))))

    (define (set-mode! mode on?)
      (case mode
        [(1) (set! application-arrows? on?)]
        [(6)
         (set-field! from-margin? screen on?)
         (send screen move-to! 0 0)]
        [(7) (set-field! wraps? screen on?)]
        [(25) (set! cursor-visible? on?)]
        [(47 1047 1049) (send screen show-alternate! on?)]
        [(1048) (if on? (send screen save-cursor!) (send screen restore-cursor!))]
        [(2004) (set! bracketed-paste? on?)]
        [else (void)]))

    (define (osc text)
      (match (regexp-match #rx"^([0-9]+);(.*)$" text)
        [(list _ (and kind (or "10" "11" "12")) "?")
         (define-values (foreground background) (default-colors))
         (answer "\e]~a;rgb:~a\e\\" kind
                 (string-join (map four-digits (if (string=? kind "11") background foreground)) "/"))]
        [_ (void)]))

    (define parser
      (new parser% [print print] [control control] [escape escape] [csi csi] [osc osc] [apc on-message]))))

(define (four-digits channel)
  (define digits (string-append (if (< channel 16) "0" "") (number->string channel 16)))
  (string-append digits digits))

(define (changed-style before parameters)
  (let change ([look before] [left (if (null? parameters) '(0) parameters)])
    (match left
      ['() look]
      [(list* (or 38 48 58) _)
       (define-values (color rest) (extended-color (cdr left)))
       (change (colored look (car left) color) rest)]
      [(list* (list (and kind (or 38 48 58)) details ...) rest)
       (define-values (color _) (extended-color (if (and (= 5 (length details)) (eqv? (car details) 2))
                                                    (cons 2 (cddr details))
                                                    details)))
       (change (colored look kind color) rest)]
      [(list* (list 4 kind) rest) (change (struct-copy style look [underline? (not (eqv? kind 0))]) rest)]
      [(list* code rest) (change (simply-changed look (if (exact-integer? code) code 0)) rest)])))

(define (colored look kind color)
  (cond
    [(not color) look]
    [(= kind 38) (struct-copy style look [foreground color])]
    [(= kind 48) (struct-copy style look [background color])]
    [else look]))

(define (extended-color details)
  (define (channel value) (if (exact-integer? value) (min 255 value) 0))
  (match details
    [(list* 5 index rest) (values (channel index) rest)]
    [(list* 2 red green blue rest) (values (map channel (list red green blue)) rest)]
    [_ (values #f '())]))

(define (simply-changed look code)
  (case code
    [(0) plain]
    [(1) (struct-copy style look [bold? #t])]
    [(2) (struct-copy style look [faint? #t])]
    [(4 21) (struct-copy style look [underline? #t])]
    [(7) (struct-copy style look [inverse? #t])]
    [(22) (struct-copy style look [bold? #f] [faint? #f])]
    [(24) (struct-copy style look [underline? #f])]
    [(27) (struct-copy style look [inverse? #f])]
    [(39) (struct-copy style look [foreground #f])]
    [(49) (struct-copy style look [background #f])]
    [else
     (cond
       [(<= 30 code 37) (struct-copy style look [foreground (- code 30)])]
       [(<= 40 code 47) (struct-copy style look [background (- code 40)])]
       [(<= 90 code 97) (struct-copy style look [foreground (- code 82)])]
       [(<= 100 code 107) (struct-copy style look [background (- code 92)])]
       [else look])]))

(module+ test
  (require rackunit)

  (define replies '())
  (define (open-emulator columns rows . texts)
    (set! replies '())
    (define emulator
      (new emulator% [columns columns] [rows rows]
           [reply (λ (answer) (set! replies (append replies (list answer))))]
           [default-colors (λ () (values '(0 0 0) '(255 255 10)))]))
    (for ([text texts]) (send emulator feed! (string->bytes/utf-8 text)))
    emulator)
  (define (texts-of emulator)
    (define screen (send emulator get-screen))
    (for/list ([index (send screen line-count)])
      (string-trim #:left? #f
                   (string-append* (for/list ([glyph (row-glyphs (send screen line index))] #:when glyph) (format "~a" glyph))))))
  (define (shown columns rows . texts) (texts-of (apply open-emulator columns rows texts)))
  (define (looks . texts)
    (define screen (send (apply open-emulator 80 1 texts) get-screen))
    (define cells (send screen line 0))
    (for/list ([glyph (row-glyphs cells)] [look (row-styles cells)] #:unless (eqv? glyph #\space)) look))

  (test-case "the cursor moves where programs send it"
    (check-equal? (shown 10 4 "\e[2;3Ha\e[Ab\e[Bc\e[2Dd\e[4;1He\e[1Gf\e[3dg")
                  '("   b" "  adc" " g" "f")))

  (test-case "a prompt is redrawn in place"
    (check-equal? (shown 20 2 "> ls -la\r\e[K$ git\b\b\bG") '("$ Git" "")))

  (test-case "erasing the display and its history, like clear does"
    (check-equal? (shown 10 2 "1\r\n2\r\n3\r\n4\e[H\e[2J\e[3J") '("" "")))

  (test-case "lines scroll inside the margins a program set, like in less and vim"
    (check-equal? (shown 10 4 "a\r\nb\r\nc\r\nstatus\e[1;3r\e[3;1H\r\nd\e[r\e[4;1H")
                  '("a" "b" "c" "d" "status"))
    (check-equal? (shown 10 4 "a\r\nb\r\nc\r\nstatus\e[1;3r\e[1;1H\eMtop\e[r")
                  '("top" "a" "b" "status")))

  (test-case "a full-screen program comes and goes"
    (check-equal? (shown 10 2 "$ vim\e[?1049h\e[Hfile\e[?1049l") '("$ vim" ""))
    (check-equal? (shown 10 2 "$ vim\e[?1049h\e[Hfile") '("file" "")))

  (test-case "lines of old programs are drawn"
    (check-equal? (shown 10 1 "\e(0lqk\e(Bq") '("┌─┐q")))

  (test-case "colors of every kind are understood"
    (for ([codes '("31" "97" "38;5;200" "38;2;1;2;3" "38:2::1:2:3" "38:2:1:2:3" "38:5;1" "39")]
          [expected '(1 15 200 (1 2 3) (1 2 3) (1 2 3) #f #f)])
      (check-equal? (style-foreground (first (looks (format "\e[~amx" codes)))) expected codes))
    (check-equal? (style-background (first (looks "\e[48;5;3;1mx"))) 3)
    (check-true (style-bold? (first (looks "\e[48;5;3;1mx")))))

  (test-case "bold, faint, underlined and inverse text ends where it is told to"
    (check-equal? (looks "\e[1;2;4;7ma\e[22mb\e[24;27mc\e[7md\e[me")
                  (list (style #f #f #t #t #t #t) (style #f #f #f #f #t #t) plain
                        (style #f #f #f #f #f #t) plain)))

  (test-case "questions of programs are answered"
    (open-emulator 80 24 "\e[c\e[6n\e[3;5H\e[6n\e[5n\e]11;?\e\\\e[18t\e[?2026$p")
    (check-equal? replies
                  '(#"\e[?62;22c" #"\e[1;1R" #"\e[3;5R" #"\e[0n" #"\e]11;rgb:ffff/ffff/0a0a\e\\" #"\e[8;24;80t"
                    #"\e[?2026;0$y")))

  (test-case "questions about keys are not taken for a saved cursor"
    (check-equal? (shown 10 1 "\e[sab\e[?uc\e[>1ud\e[<ue") '("abcde")))

  (test-case "titles and other messages are not shown"
    (check-equal? (shown 10 1 "a\e]0;fish\a\e]7;file://x\a\e]133;A\a\e]52;c;eA==\ab") '("ab"))
    (check-equal? replies '()))

  (test-case "modes that keys depend on are remembered"
    (define emulator (open-emulator 80 24 "\e[?1;25;2004l\e[?1;2004h"))
    (check-true (get-field application-arrows? emulator))
    (check-true (get-field bracketed-paste? emulator))
    (check-false (get-field cursor-visible? emulator)))

  (test-case "random bytes never break it"
    (random-seed 7)
    (define emulator (open-emulator 12 5))
    (define alphabet #"\e\e\e[[[]();:?>0123456789ABCDHJKLMPSTXZ@hlmrsu78c \r\n\t\b\a\\\344\270\255x")
    (for ([round 3000])
      (send emulator feed!
            (apply bytes (for/list ([_ (random 1 40)]) (bytes-ref alphabet (random (bytes-length alphabet))))))
      (when (zero? (modulo round 50))
        (send emulator resize! (random 1 30) (random 1 12))))
    (check-true (list? (texts-of emulator)))))
