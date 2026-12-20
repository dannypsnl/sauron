#lang racket/base

(provide references-model%
         (struct-out code)
         (struct-out mark))

(require racket/class
         racket/list
         "group.rkt")

(struct code (name text marks selected note))
(struct mark (start end) #:transparent)

(define references-model%
  (class object%
    (init-field current-text on-change)
    (super-new)

    (field [title ""] [detail ""] [groups '()] [note #f] [selected #f] [shown #f])
    (define/private (references) (append-map file-group-references groups))

    (define/public (present! new-title new-detail new-groups new-note)
      (set!-values (title detail groups note) (values new-title new-detail new-groups new-note))
      (define all (references))
      (select! (and (pair? all) (first all))))

    (define/public (select! r)
      (set! selected r)
      (set! shown (and r (code-around r)))
      (on-change))

    (define/public (move! steps)
      (define all (references))
      (when selected
        (define index (+ (index-of all selected eq?) steps))
        (when (< -1 index (length all))
          (select! (list-ref all index)))))

    (define/private (code-around r)
      (define group (findf (λ (group) (memq r (file-group-references group))) groups))
      (define current (current-text (reference-path r)))
      (define text (or current (reference-analyzed r)))
      (define (mark-of r)
        (define-values (start end found?) (place-in r text))
        (mark start (and found? end)))
      (define chosen (mark-of r))
      (code (file-group-name group) text
            (if (string=? text (reference-analyzed r))
                (map mark-of (file-group-references group))
                (list chosen))
            chosen
            (cond
              [(not current) "This file no longer exists"]
              [(not (mark-end chosen)) "This line changed after it was analyzed"]
              [else #f])))))
