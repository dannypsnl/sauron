#lang racket/base

(provide searched-document%)

(require racket/class
         racket/list
         racket/match
         racket/treelist
         "text.rkt"
         "../search/pattern.rkt")

(define searched-document%
  (class object%
    (init-field document reveal! redraw!)
    (super-new)

    (define search #f)
    (define replacements '())
    (define seen (send document get-text))
    (define starts-of #f)
    (define starts (vector))

    (define (source) (send document get-text))
    (define (line-starts)
      (define lines (text-lines (source)))
      (unless (eq? lines starts-of)
        (set! starts-of lines)
        (set! starts (make-vector (treelist-length lines) 0))
        (for/fold ([start 0]) ([line (in-treelist lines)] [index (in-naturals)])
          (vector-set! starts index start)
          (+ start (string-length line) 1)))
      starts)
    (define (position-of place) (+ (vector-ref (line-starts) (spot-line place)) (spot-column place)))
    (define (spot-of position)
      (define starts (line-starts))
      (let find ([low 0] [high (vector-length starts)])
        (define middle (quotient (+ low high) 2))
        (cond
          [(= (add1 low) high) (spot low (- position (vector-ref starts low)))]
          [(<= (vector-ref starts middle) position) (find middle high)]
          [else (find low middle)])))
    (define (selected) (main-selection (source)))

    (define/public (get-text _start _end _flattened?) (text->string (source)))
    (define/public (get-start-position) (position-of (selection-start (selected))))
    (define/public (get-end-position) (position-of (selection-end (selected))))
    (define/public (set-position start [end start])
      (send document select! select-only (selection (spot-of start) (spot-of end) #f)))
    (define/public (scroll-to-position . _) (reveal!))
    (define/public (find-next-non-string-snip _after) #f)

    (define/public (begin-edit-sequence) (set! replacements '()))
    (define/public (insert string start end)
      (set! replacements (cons (cons (selection (spot-of start) (spot-of end) #f) string) replacements))
      (send search edited! start (- (string-length string) (- end start))))
    (define/public (end-edit-sequence)
      (define caret (selection-caret (selected)))
      (define-values (places strings) (values (map car replacements) (map cdr replacements)))
      (set! replacements '())
      (unless (null? places)
        (send document edit! 'replacing
              (λ (source) (insert-each (struct-copy text source [selections places] [main 0]) strings)))
        (set! seen (source))
        (send document select! (λ (source) (select-only source (let ([caret (clamp source caret)]) (selection caret caret #f)))))))

    (define/public (show-matches-of! new-search)
      (set! search new-search)
      (set! seen (source))
      (redraw!))
    (define/public (matches-changed!) (redraw!))

    (define/public (document-changed!)
      (define before seen)
      (set! seen (source))
      (when (and search (null? replacements))
        (cond
          [(not (eq? (text-lines before) (text-lines seen)))
           (define-values (start change) (difference (text->string before) (text->string seen)))
           (send search edited! start change)]
          [(not (eq? (text-selections before) (text-selections seen))) (send search caret-moved!)])))

    (define/public (marks-between first-line end-line)
      (define matches (if search (send search get-matches) (vector)))
      (define starts (line-starts))
      (define from (vector-ref starts first-line))
      (define to (if (< end-line (vector-length starts)) (vector-ref starts end-line) +inf.0))
      (define current (and search (send search get-index)))
      (define range (and search (send search get-range)))
      (define (mark start end color) (list (spot-of start) (spot-of end) color))
      (define first-match (and current (if (> (cdr (vector-ref matches 0)) from) 0 (match-at-or-after matches from))))
      (append (if range (list (mark (car range) (cdr range) 'hovered)) '())
              (if first-match
                  (for/list ([index (in-range first-match (vector-length matches))]
                             #:break (>= (car (vector-ref matches index)) to))
                    (match-define (cons start end) (vector-ref matches index))
                    (mark start end (if (= index current) 'match 'other-match)))
                  '())))))

(define (difference before after)
  (define shorter (min (string-length before) (string-length after)))
  (define start
    (or (for/first ([a (in-string before)] [b (in-string after)] [at (in-naturals)] #:unless (char=? a b)) at)
        shorter))
  (values start (- (string-length after) (string-length before))))
