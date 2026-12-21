#lang racket/base

(provide parser%)

(require racket/class
         racket/list
         racket/string)

(define longest-sequence 4096)
(define bell #\u7)
(define escape-char #\u1B)
(define cancels '(#\u18 #\u1A))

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
      (define-values (input from to)
        (if (equal? undecoded #"")
            (values received start end)
            (let ([joined (bytes-append undecoded (subbytes received start end))])
              (values joined 0 (bytes-length joined)))))
      (define decodable (end-of-whole-characters input from to))
      (set! undecoded (subbytes input decodable to))
      (for ([char (in-string (bytes->string/utf-8 input #\uFFFD from decodable))])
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
           [(char=? char bell) (finish-string!)]
           [(char=? char escape-char) (set! string-kind state) (set! state 'string-escape)]
           [(memv char cancels) (enter! 'ground)]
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
      (cond
        [(char=? char escape-char) (enter! 'escape)]
        [(memv char cancels) (enter! 'ground)]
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

(define (continuation-byte? byte) (= (bitwise-and byte #xC0) #x80))

(define (utf-8-length lead-byte)
  (cond [(< lead-byte #xC0) 1] [(< lead-byte #xE0) 2] [(< lead-byte #xF0) 3] [(< lead-byte #xF8) 4] [else 1]))

(define (end-of-whole-characters input start end)
  (define last-lead
    (for/first ([index (in-range (sub1 end) (max (sub1 start) (- end 4)) -1)]
                #:unless (continuation-byte? (bytes-ref input index)))
      index))
  (if (and last-lead (> (+ last-lead (utf-8-length (bytes-ref input last-lead))) end))
      last-lead
      end))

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

  (test-case "a character whose bytes arrive in parts is put together"
    (define bytes (string->bytes/utf-8 "é中🎉"))
    (for ([cut (bytes-length bytes)])
      (check-equal? (events-of (subbytes bytes 0 cut) (subbytes bytes cut))
                    '((print #\é) (print #\中) (print #\🎉)))))

  (test-case "a sequence may be cut anywhere"
    (define bytes #"\e[?1049h\e[1;38:2::1:2:3m\e(0\e]0;title\a\eM")
    (define expected
      '((csi "?" (1049) "" #\h) (csi "" (1 (38 2 #f 1 2 3)) "" #\m) (escape "(" #\0)
        (osc "0;title") (escape "" #\M)))
    (for ([cut (bytes-length bytes)])
      (check-equal? (events-of (subbytes bytes 0 cut) (subbytes bytes cut)) expected))))
