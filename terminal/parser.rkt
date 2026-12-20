#lang racket/base

(provide parser%)

(require racket/class
         racket/list
         racket/string)

(define longest-sequence 4096)

(define parser%
  (class object%
    (init-field print control escape csi osc [apc void])
    (super-new)

    (define state 'ground)
    (define collected '())
    (define collected-length 0)
    (define undecoded #"")
    (define string-kind #f)

    (define/public (feed! received [start 0] [end (bytes-length received)])
      (define input
        (if (equal? undecoded #"") received (bytes-append undecoded (subbytes received start end))))
      (define-values (from to) (if (eq? input received) (values start end) (values 0 (bytes-length input))))
      (define complete (complete-until input from to))
      (set! undecoded (if (= complete to) #"" (subbytes input complete to)))
      (for ([char (in-string (bytes->string/utf-8 input #\uFFFD from complete))])
        (step! char)))

    (define (collect! char)
      (when (< collected-length longest-sequence)
        (set! collected-length (add1 collected-length))
        (set! collected (cons char collected))))
    (define (enter! next)
      (set! collected '())
      (set! collected-length 0)
      (set! state next))
    (define (take-collected!)
      (begin0 (list->string (reverse collected))
              (enter! 'ground)))

    (define (step! char)
      (case state
        [(ground) (if (control? char) (control! char) (print char))]
        [(escape) (after-escape! char)]
        [(csi)
         (cond
           [(control? char) (control! char)]
           [(char<=? #\@ char #\~) (finish-csi! (take-collected!) char)]
           [else (collect! char)])]
        [(osc apc string)
         (cond
           [(char=? char #\u7) (finish-string!)]
           [(char=? char #\u1B) (set! string-kind state) (set! state 'string-escape)]
           [(memv char '(#\u18 #\u1A)) (enter! 'ground)]
           [else (collect! char)])]
        [(string-escape)
         (set! state string-kind)
         (finish-string!)
         (unless (char=? char #\\)
           (enter! 'escape)
           (after-escape! char))]))

    (define (finish-string!)
      (define kind state)
      (define text (take-collected!))
      (case kind
        [(osc) (osc text)]
        [(apc) (apc text)]
        [else (void)]))

    (define (control! char)
      (case char
        [(#\u1B) (enter! 'escape)]
        [(#\u18 #\u1A) (enter! 'ground)]
        [else (control char)]))

    (define (after-escape! char)
      (cond
        [(control? char) (control! char)]
        [(char<=? #\space char #\/) (collect! char)]
        [(pair? collected)
         (escape (take-collected!) char)]
        [else
         (case char
           [(#\[) (enter! 'csi)]
           [(#\]) (enter! 'osc)]
           [(#\_) (enter! 'apc)]
           [(#\P #\X #\^) (enter! 'string)]
           [else (enter! 'ground) (escape "" char)])]))

    (define (finish-csi! text final)
      (define parts (regexp-match #px"^([<=>?]*)([0-9;:]*)([ -/]*)$" text))
      (when parts
        (csi (second parts) (parse-parameters (third parts)) (fourth parts) final)))))

(define (control? char) (or (char<? char #\space) (char=? char #\rubout)))

(define (parse-parameters text)
  (if (string=? text "")
      '()
      (for/list ([parameter (in-list (string-split text ";" #:trim? #f))])
        (define parts (map string->number (string-split parameter ":" #:trim? #f)))
        (cond [(null? parts) #f] [(null? (cdr parts)) (car parts)] [else parts]))))

(define (complete-until input start end)
  (define lead
    (for/first ([index (in-range (sub1 end) (max (sub1 start) (- end 4)) -1)]
                #:unless (= (bitwise-and (bytes-ref input index) #xC0) #x80))
      index))
  (define needed
    (if lead
        (let ([byte (bytes-ref input lead)])
          (cond [(< byte #xC0) 1] [(< byte #xE0) 2] [(< byte #xF0) 3] [(< byte #xF8) 4] [else 1]))
        0))
  (if (and lead (> (+ lead needed) end)) lead end))

(module+ test
  (require rackunit)

  (define (events-of . chunks)
    (define events '())
    (define ((note kind) . details) (set! events (cons (cons kind details) events)))
    (define parser
      (new parser% [print (note 'print)] [control (note 'control)] [escape (note 'escape)]
           [csi (note 'csi)] [osc (note 'osc)] [apc (note 'apc)]))
    (for ([chunk chunks])
      (send parser feed! (if (string? chunk) (string->bytes/utf-8 chunk) chunk)))
    (reverse events))

  (test-case "text and control characters are told apart"
    (check-equal? (events-of "a\r\n中") '((print #\a) (control #\return) (control #\newline) (print #\中))))

  (test-case "a character whose bytes arrive in parts is put together"
    (define bytes (string->bytes/utf-8 "é中🎉"))
    (for ([cut (bytes-length bytes)])
      (check-equal? (events-of (subbytes bytes 0 cut) (subbytes bytes cut))
                    '((print #\é) (print #\中) (print #\🎉)))))

  (test-case "bytes that are no text do not stop what follows"
    (check-equal? (events-of #"\377a" #"\200b")
                  '((print #\uFFFD) (print #\a) (print #\uFFFD) (print #\b))))

  (test-case "a sequence may be cut anywhere"
    (define bytes #"\e[?1049h\e[1;38:2::1:2:3m\e(0\e]0;title\a\eM")
    (define expected
      '((csi "?" (1049) "" #\h) (csi "" (1 (38 2 #f 1 2 3)) "" #\m) (escape "(" #\0)
        (osc "0;title") (escape "" #\M)))
    (for ([cut (bytes-length bytes)])
      (check-equal? (events-of (subbytes bytes 0 cut) (subbytes bytes cut)) expected)))

  (test-case "missing parameters are told as missing"
    (check-equal? (events-of "\e[;5H\e[m\e[2 q")
                  '((csi "" (#f 5) "" #\H) (csi "" () "" #\m) (csi "" (2) " " #\q))))

  (test-case "strings for the terminal are not printed, and end with either ending"
    (check-equal? (events-of "\ePq...\e\\a\e_x\e\\b\e]0;t\e\\c")
                  '((print #\a) (apc "x") (print #\b) (osc "0;t") (print #\c))))

  (test-case "a new sequence breaks off the one before"
    (check-equal? (events-of "\e[12\e[3A\e]0;half\e[2K")
                  '((csi "" (3) "" #\A) (osc "0;half") (csi "" (2) "" #\K))))

  (test-case "an endless sequence does not eat memory"
    (check-equal? (string-length (second (first (events-of (string-append "\e]" (make-string 10000 #\x) "\a")))))
                  longest-sequence)))
