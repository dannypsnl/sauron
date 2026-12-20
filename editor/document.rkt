#lang racket/base

(provide document%)

(require racket/class
         racket/list
         racket/string
         racket/treelist
         "coloring.rkt"
         "parentheses.rkt"
         "text.rkt")

(struct step (kind before after changes))

(define document%
  (class object%
    (init-field [on-change void])
    (init [content ""])
    (super-new)

    (define line-ending (if (regexp-match? #rx"\r\n" content) "\r\n" "\n"))
    (define current (string->text content))
    (define colors (uncolored (line-count current)))
    (define saved-lines (text-lines current))
    (define undoable '())
    (define redoable '())
    (define copied '())

    (define/public (get-text) current)
    (define/public (get-colors) colors)
    (define/public (get-string) (string-join (treelist->list (text-lines current)) line-ending))
    (define/public (modified?) (not (eq? saved-lines (text-lines current))))
    (define/public (mark-saved!)
      (set! saved-lines (text-lines current))
      (on-change))

    (define/private (show! next changes)
      (set! current next)
      (set! colors (for/fold ([colors colors]) ([made (in-list changes)]) (note-change colors made)))
      (on-change))

    (define/public (select! change . arguments)
      (show! (apply change current arguments) '()))

    (define/public (edit! kind change . arguments)
      (define-values (next changes) (apply change current arguments))
      (unless (null? changes)
        (set! undoable (remember (step kind current next changes) undoable))
        (set! redoable '()))
      (show! next changes))
    (define/public (edit-code! kind change . arguments)
      (send this edit! kind (λ (source) (apply change source colors arguments))))

    (define/public (undo!)
      (unless (null? undoable)
        (define last-step (car undoable))
        (set! undoable (cdr undoable))
        (set! redoable (cons last-step redoable))
        (show! (step-before last-step) (reversed (step-changes last-step)))))
    (define/public (redo!)
      (unless (null? redoable)
        (define next-step (car redoable))
        (set! redoable (cdr redoable))
        (set! undoable (cons next-step undoable))
        (show! (step-after next-step) (step-changes next-step))))

    (define/public (type! string)
      (edit! (if (string=? (string-trim string) "") 'space 'typing) insert string))

    (define/public (close! string)
      (edit! 'typing insert-each (close-with current colors string)))

    (define/public (copy)
      (define strings (selected-strings current))
      (cond
        [(andmap (λ (string) (string=? string "")) strings) #f]
        [else
         (set! copied strings)
         (string-join strings "\n")]))
    (define/public (paste! string)
      (if (and (= (length copied) (length (text-selections current)))
               (string=? string (string-join copied "\n")))
          (edit! 'pasting insert-each copied)
          (edit! 'pasting insert string)))

    (define/public (color-for! milliseconds near)
      (define deadline (+ (current-inexact-milliseconds) milliseconds))
      (let loop ()
        (unless (or (colored? colors) (> (current-inexact-milliseconds) deadline))
          (set! colors (advance colors (text-lines current) near))
          (loop)))
      (colored? colors))))

(define (remember made steps)
  (if (and (pair? steps) (continues? (car steps) made))
      (cons (step (step-kind made) (step-before (car steps)) (step-after made)
                  (joined (step-changes (car steps)) (step-changes made)))
            (cdr steps))
      (cons made steps)))
(define (continues? earlier later)
  (and (eq? (step-after earlier) (step-before later))
       (member (cons (step-kind earlier) (step-kind later))
               '((typing . typing) (typing . space) (space . space) (deleting . deleting)))))
(define (joined earlier later)
  (if (and (equal? earlier later) (andmap same-lines? earlier))
      earlier
      (append earlier later)))
(define (same-lines? made) (= (change-removed made) (change-added made)))
(define (reversed changes)
  (for/list ([made (in-list (reverse changes))])
    (change (change-first made) (change-added made) (change-removed made))))

(module+ test
  (require rackunit)

  (define (open content) (new document% [content content]))
  (define (type-all! document characters)
    (for ([char characters]) (send document type! (string char))))
  (define (content document) (send document get-string))

  (test-case "undoing takes back a word at a time, redoing brings it back"
    (define document (open ""))
    (type-all! document "one two")
    (send document undo!)
    (check-equal? (content document) "one ")
    (send document undo!)
    (check-equal? (content document) "")
    (send document redo!)
    (send document redo!)
    (check-equal? (content document) "one two")
    (send document redo!)
    (check-equal? (content document) "one two"))

  (test-case "moving the caret starts a new step"
    (define document (open ""))
    (type-all! document "ab")
    (send document select! move 'left)
    (type-all! document "c")
    (send document undo!)
    (check-equal? (content document) "ab"))

  (test-case "typing after undoing forgets what was undone"
    (define document (open ""))
    (type-all! document "a")
    (send document undo!)
    (type-all! document "b")
    (send document redo!)
    (check-equal? (content document) "b"))

  (test-case "a document is unchanged again when everything is undone"
    (define document (open "a"))
    (check-false (send document modified?))
    (type-all! document "bc")
    (check-true (send document modified?))
    (send document undo!)
    (check-false (send document modified?))
    (type-all! document "b")
    (send document mark-saved!)
    (check-false (send document modified?)))

  (test-case "several copied pieces go back to several carets"
    (define document (open "one two"))
    (send document select! select-only (selection (spot 0 0) (spot 0 3) #f))
    (send document select! select-also (selection (spot 0 4) (spot 0 7) #f))
    (define copied (send document copy))
    (check-equal? copied "one\ntwo")
    (send document edit! 'typing insert "")
    (send document paste! copied)
    (check-equal? (content document) "one two")
    (send document paste! "x")
    (check-equal? (content document) "onex twox"))

  (test-case "a file keeps its line endings"
    (check-equal? (content (open "a\r\nb")) "a\r\nb"))

  (test-case "undoing edits of many carets keeps the colors of every line"
    (define source "#lang racket/base\n(f 1)\n(g \"a\")\n(h 2)")
    (define document (open source))
    (define (all-spans)
      (send document color-for! 1000 0)
      (for/list ([line (line-count (send document get-text))]) (spans-at (send document get-colors) line)))
    (define before (all-spans))
    (send document select! select-only (selection (spot 1 2) (spot 1 2) #f))
    (send document select! select-also (selection (spot 2 2) (spot 2 2) #f))
    (send document edit! 'typing insert-newline)
    (type-all! document "\"x\"")
    (check-not-equal? (all-spans) before)
    (for ([_ 2]) (send document undo!))
    (check-equal? (content document) source)
    (check-equal? (all-spans) before)))
