#lang racket/base

(provide describe)

(require racket/class
         racket/flonum
         racket/fixnum
         racket/list
         racket/string)

(define-values (most-characters most-values most-levels most-bits) (values 300 200 6 4000))
(define ellipsis '…)

(struct named (name)
  #:property prop:custom-write
  (λ (self port _mode) (fprintf port "#<~a>" (named-name self))))
(struct compound (opening name fields closing)
  #:property prop:custom-print-quotable 'never
  #:property prop:custom-write
  (λ (self port _mode)
    (fprintf port "~a~a" (compound-opening self) (compound-name self))
    (for ([field (in-list (compound-fields self))])
      (write-string " " port)
      (print field port))
    (write-string (compound-closing self) port)))

(define (describe value #:within [seconds 1])
  (define answer (make-channel))
  (thread (λ () (sync/timeout seconds (channel-put-evt answer (one-line (format "~v" (outline value)))))))
  (or (sync/timeout seconds answer) "in use by the program"))

(define (one-line text)
  (define line (string-normalize-spaces text))
  (if (> (string-length line) most-characters)
      (string-append (substring line 0 most-characters) "…")
      line))

(define (outline value)
  (define room most-values)
  (define (full?) (<= room 0))
  (let copy ([value value] [levels most-levels])
    (set! room (sub1 room))
    (define (copy-inside value) (copy value (sub1 levels)))
    (define (copy-elements elements)
      (for/fold ([copies '()] #:result (reverse copies)) ([element elements])
        #:final (full?)
        (cons (if (full?) ellipsis (copy-inside element)) copies)))
    (cond
      [(string? value) (if (> (string-length value) most-characters) (substring value 0 (add1 most-characters)) value)]
      [(bytes? value) (if (> (bytes-length value) most-characters) (subbytes value 0 (add1 most-characters)) value)]
      [(number? value) (if (long-number? value) (named "a very long number") value)]
      [(or (regexp? value) (byte-regexp? value) (path? value)) value]
      [(procedure? value) (named (format "procedure:~a" (or (object-name value) "unnamed")))]
      [(flvector? value) (named (format "flvector of ~a" (flvector-length value)))]
      [(fxvector? value) (named (format "fxvector of ~a" (fxvector-length value)))]
      [(object? value) (named (struct-name value))]
      [(impersonator? value) (named "a value with a contract")]
      [(not (or (pair? value) (vector? value) (box? value) (hash? value) (struct? value) (custom-write? value))) value]
      [(zero? levels) ellipsis]
      [(pair? value)
       (let copy-rest ([rest value])
         (cond
           [(null? rest) '()]
           [(not (pair? rest)) (copy-inside rest)]
           [(full?) (list ellipsis)]
           [else
            (define head (copy-inside (car rest)))
            (cons head (copy-rest (cdr rest)))]))]
      [(vector? value) (list->vector (copy-elements (in-vector value)))]
      [(box? value) (box (copy-inside (unbox value)))]
      [(hash? value)
       (define entries
         (for/fold ([entries '()]) ([(key element) (in-hash value #f)])
           #:final (full?)
           (cons (if (full?) (cons ellipsis ellipsis) (cons (copy-inside key) (copy-inside element))) entries)))
       ((cond [(hash-eq? value) make-immutable-hasheq]
              [(hash-eqv? value) make-immutable-hasheqv]
              [else make-immutable-hash])
        entries)]
      [else
       (define fields (copy-elements (in-list (remq ellipsis (rest (vector->list (struct->vector value ellipsis)))))))
       (if (custom-write? value)
           (compound "#<" (struct-name value) fields ">")
           (compound "(" (struct-name value) fields ")"))])))

(define (struct-name value)
  (regexp-replace #rx"^struct:" (symbol->string (vector-ref (struct->vector value) 0)) ""))

(define (long-number? value)
  (and (exact? value)
       (real? value)
       (> (+ (integer-length (numerator value)) (integer-length (denominator value))) most-bits)))

(module+ test
  (require rackunit
           racket/contract)

  (define-syntax-rule (at-once body)
    (let ([start (current-inexact-milliseconds)])
      (begin0 body
              (check-true (< (- (current-inexact-milliseconds) start) 500)))))

  (struct point (x y) #:transparent)

  (test-case "values look like in the REPL, on one line"
    (for ([value (list 1 "two" 'three #\4 3/5 1.5 '(1 (2 3)) '(1 . 2) (vector 1 2) (box 3) (hash 1 'a) (hasheq 'k "v")
                       (point 3 4) (list 1 (point 3 4)) (point '(a) "b") (void) #rx"a" (string->path "/a") '())])
      (check-equal? (describe value) (format "~v" value)))
    (check-equal? (describe '|a
b|) "'|a b|")
    (check-equal? (describe point) "#<procedure:point>"))

  (test-case "huge, deep and cyclic values are cut at once"
    (define cycle (make-placeholder #f))
    (placeholder-set! cycle (cons 1 cycle))
    (define cyclic-vector (make-vector 2 0))
    (vector-set! cyclic-vector 1 cyclic-vector)
    (define many (range 1000000))
    (for ([value (list many (make-string 3000000 #\a) (make-vector 3000000 0)
                       (make-reader-graph cycle) cyclic-vector
                       (make-hash (map cons (range 100000) (range 100000)))
                       (point many many)
                       (for/fold ([deep '()]) ([_ 100000]) (list deep)))])
      (define text (at-once (describe value)))
      (check-true (<= (string-length text) 301))
      (check-regexp-match #rx"…" text))
    (define long-number (expt 7 1000000))
    (check-equal? (at-once (describe long-number)) "#<a very long number>"))

  (test-case "no code of the program runs: its own printers and contracts are only named"
    (define ran '())
    (define (run! who) (set! ran (cons who ran)))
    (struct printing () #:property prop:custom-write (λ _ (run! 'printer)))
    (define checked (contract (vectorof (λ (v) (run! 'contract) #t)) (vector 1 2) 'a 'b))
    (set! ran '())
    (check-equal? (describe (printing)) "#<printing>")
    (check-equal? (describe (list 1 (printing))) "(list 1 #<printing>)")
    (struct named-printing (name) #:transparent #:property prop:custom-write (λ _ (run! 'printer)))
    (check-equal? (describe (named-printing "a")) "#<named-printing \"a\">")
    (check-equal? (describe checked) "#<a value with a contract>")
    (check-equal? ran '()))

  (test-case "a table the paused program is working on does not hold up the debugger"
    (define-values (comparing go-on) (values (make-semaphore) (make-semaphore)))
    (struct key ()
      #:property prop:equal+hash
      (list (λ _ (semaphore-post comparing) (semaphore-wait go-on) #t) (λ _ 1) (λ _ 1)))
    (define table (make-hash (list (cons (key) 1))))
    (define program (thread (λ () (hash-ref table (key)))))
    (semaphore-wait comparing)
    (define text (describe table #:within 0.2))
    (check-not-false (member text '("in use by the program" "'#hash((#<key> . 1))" "(hash (key) 1)")))
    (semaphore-post go-on)
    (check-not-false (sync/timeout 2 program))))
