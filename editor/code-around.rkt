#lang racket/base

(provide code-around)

(require racket/class
         racket/list
         syntax-color/color-textoid
         syntax-color/racket-lexer)

(struct token (start end type paren))

(define closer-of (hasheq '|(| '|)| '|[| '|]| '|{| '|}|))

(define (code-around code)
  (define tokens (tokens-of code))
  (new code-around% [code code] [tokens tokens] [partners (partners-of tokens)]))

(define (tokens-of code)
  (define port (open-input-string code))
  (port-count-lines! port)
  (let loop ([tokens '()])
    (define-values (_lexeme type paren start end) (racket-lexer port))
    (if (eq? type 'eof)
        (list->vector (reverse tokens))
        (loop (cons (token (sub1 start) (sub1 end) type paren) tokens)))))

(define (partners-of tokens)
  (define partners (make-hasheqv))
  (for/fold ([open '()]) ([found (in-vector tokens)] [index (in-naturals)])
    (define paren (token-paren found))
    (cond
      [(not paren) open]
      [(hash-ref closer-of paren #f) => (λ (closer) (cons (cons index closer) open))]
      [(and (pair? open) (eq? (cdar open) paren))
       (hash-set! partners index (caar open))
       (hash-set! partners (caar open) index)
       (cdr open)]
      [else open]))
  partners)

(define code-around%
  (class* object% (color-textoid<%>)
    (init-field code tokens partners)
    (super-new)

    (define size (string-length code))
    (define line-starts
      (list->vector (cons 0 (for/list ([char (in-string code)] [at (in-naturals 1)] #:when (char=? char #\newline)) at))))

    (define (count-until count reached?)
      (let search ([low 0] [high count])
        (define middle (quotient (+ low high) 2))
        (cond
          [(= low high) low]
          [(reached? middle) (search low middle)]
          [else (search (add1 middle) high)])))
    (define (index-at position)
      (define count (vector-length tokens))
      (and (positive? count)
           (min (sub1 count) (count-until count (λ (index) (< position (token-end (vector-ref tokens index))))))))
    (define (token-at position)
      (define index (index-at position))
      (and index (vector-ref tokens index)))
    (define (opens? found) (hash-has-key? closer-of (token-paren found)))
    (define (partner index)
      (define other (hash-ref partners index #f))
      (and other (vector-ref tokens other)))

    (define/public (get-text [start 0] [end size])
      (substring code (min start size) (min (if (eq? end 'eof) size end) size)))
    (define/public (get-character position)
      (if (< position size) (string-ref code position) #\nul))
    (define/public (last-position) size)
    (define/public (position-paragraph position [_at-end? #f])
      (sub1 (count-until (vector-length line-starts) (λ (line) (> (vector-ref line-starts line) position)))))
    (define/public (paragraph-start-position line)
      (if (< line (vector-length line-starts)) (vector-ref line-starts line) size))
    (define/public (paragraph-end-position line)
      (if (< (add1 line) (vector-length line-starts)) (sub1 (vector-ref line-starts (add1 line))) size))

    (define/public (classify-position position)
      (define found (token-at position))
      (and found (token-type found)))
    (define/public (classify-position* position)
      (define type (classify-position position))
      (and type (hasheq 'type type)))
    (define/public (get-token-range position)
      (define found (token-at position))
      (if found (values (token-start found) (token-end found)) (values #f #f)))
    (define/public (get-backward-navigation-limit _position) 0)
    (define/public (get-regions) '((0 end)))

    (define/public (skip-whitespace position direction comments?)
      (define forward? (eq? direction 'forward))
      (define found (if forward? (and (< position size) (token-at position)) (and (> position 0) (token-at (sub1 position)))))
      (if (and found (memq (token-type found) (if comments? '(white-space comment) '(white-space))))
          (skip-whitespace (if forward? (token-end found) (token-start found)) direction comments?)
          position))

    (define (step-back from cutoff)
      (define position (skip-whitespace from 'backward #t))
      (define index (and (> position 0) (index-at (sub1 position))))
      (define found (and index (vector-ref tokens index)))
      (cond
        [(not found) 'beginning]
        [(not (token-paren found)) (token-start found)]
        [(opens? found) 'open]
        [else
         (define opener (partner index))
         (and opener (>= (token-start opener) cutoff) (token-start opener))]))
    (define/public (backward-match position cutoff)
      (define reached (step-back position cutoff))
      (and (number? reached) reached))
    (define/public (backward-containing-sexp position cutoff)
      (let loop ([position position])
        (define reached (step-back position cutoff))
        (cond
          [(eq? reached 'open) position]
          [(number? reached) (loop reached)]
          [else #f])))
    (define/public (forward-match from cutoff)
      (define position (skip-whitespace from 'forward #t))
      (define index (and (< position size) (index-at position)))
      (define found (and index (vector-ref tokens index)))
      (define last-token (and found (if (token-paren found) (and (opens? found) (partner index)) found)))
      (and last-token (<= (token-end last-token) cutoff) (token-end last-token)))))
