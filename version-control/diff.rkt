#lang racket/base

(provide parse-diff
         (struct-out diff)
         (struct-out diff-line))

(require racket/match
         racket/string)

(struct diff (lines note) #:transparent)
(struct diff-line (kind old new text) #:transparent)

(define tab-width 8)
(define longest-line 2000)

(define (parse-diff output)
  (define-values (lines headers)
    (for/fold ([lines '()] [headers '()] [old #f] [new #f] #:result (values lines headers))
              ([raw (in-lines (open-input-string output) 'linefeed)])
      (define (emit kind next-old next-new #:old [shown-old #f] #:new [shown-new #f])
        (define text (displayed (if (equal? raw "") "" (substring raw 1))))
        (values (cons (diff-line kind shown-old shown-new text) lines) headers next-old next-new))
      (match raw
        [(pregexp #px"^@@ -(\\d+)(?:,\\d+)? \\+(\\d+)(?:,\\d+)? @@ ?(.*)$" (list _ old-start new-start context))
         (define-values (next-old next-new) (values (string->number old-start) (string->number new-start)))
         (values (if (and (null? lines) (<= next-old 1) (<= next-new 1))
                     lines
                     (cons (diff-line 'hunk #f #f (displayed context)) lines))
                 headers next-old next-new)]
        [_ #:when (or (not old) (string-prefix? raw "diff ")) (values lines (cons raw headers) #f #f)]
        [(pregexp "^\\+") (emit 'added old (add1 new) #:new new)]
        [(pregexp "^-") (emit 'removed (add1 old) new #:old old)]
        [(pregexp "^\\\\") (emit 'remark old new)]
        [_ (emit 'context (add1 old) (add1 new) #:old old #:new new)])))
  (diff (list->vector (reverse lines))
        (and (null? lines) (note-from headers))))

(define (note-from headers)
  (define (header pattern)
    (for/or ([line (in-list headers)]) (regexp-match pattern line)))
  (cond
    [(header #rx"^Binary files ") "Binary file"]
    [(header #rx"^old mode (.*)")
     => (λ (old) (format "Only the file mode changed: ~a → ~a" (cadr old) (cadr (header #rx"^new mode (.*)"))))]
    [(header #rx"^similarity index 100%") "Renamed without changes"]
    [(header #rx"^(new|deleted) file mode") "Empty file"]
    [else "No changes"]))

(define (displayed text)
  (define shown
    (if (> (string-length text) longest-line)
        (string-append (substring text 0 longest-line) "…")
        (string-trim text "\r" #:left? #f)))
  (match-define (cons start pieces) (regexp-split #rx"\t" shown))
  (for/fold ([line start]) ([piece (in-list pieces)])
    (define padding (- tab-width (modulo (string-length line) tab-width)))
    (string-append line (make-string padding #\space) piece)))

(module+ test
  (require rackunit)

  (define (parse . lines) (parse-diff (string-append (string-join lines "\n") "\n")))
  (define (lines-of . lines) (vector->list (diff-lines (apply parse lines))))
  (define header '("diff --git a/f b/f" "index 1..2 100644" "--- a/f" "+++ b/f"))

  (test-case "lines are numbered on both sides"
    (check-equal? (apply lines-of (append header '("@@ -1,3 +1,3 @@" " a" "-b" "+B" "+C" " d")))
                  (list (diff-line 'context 1 1 "a")
                        (diff-line 'removed 2 #f "b")
                        (diff-line 'added #f 2 "B")
                        (diff-line 'added #f 3 "C")
                        (diff-line 'context 3 4 "d"))))

  (test-case "a later hunk is separated and shows where it is"
    (check-equal? (apply lines-of (append header '("@@ -1 +1 @@" " a" "@@ -10,2 +20,2 @@ (define (f)" " b")))
                  (list (diff-line 'context 1 1 "a")
                        (diff-line 'hunk #f #f "(define (f)")
                        (diff-line 'context 10 20 "b"))))

  (test-case "lines that look like headers are content inside of a hunk"
    (check-equal? (apply lines-of (append header '("@@ -1 +1 @@" "--- x" "+++ y" "\\ No newline at end of file")))
                  (list (diff-line 'removed 1 #f "-- x")
                        (diff-line 'added #f 1 "++ y")
                        (diff-line 'remark #f #f " No newline at end of file"))))

  (test-case "two files in one diff"
    (check-equal? (map diff-line-kind
                       (apply lines-of (append header '("@@ -1 +0,0 @@" "-a") header '("@@ -0,0 +1 @@" "+b"))))
                  '(removed hunk added)))

  (test-case "carriage returns are dropped, tabs reach the next column, long lines are cut"
    (check-equal? (map diff-line-text
                       (apply lines-of (append header '("@@ -1 +1 @@" "+a\r" "+\tb" "+ab\tc" "+a\rb"))))
                  '("a" "        b" "ab      c" "a\rb"))
    (define long (apply lines-of (append header (list "@@ -1 +1 @@" (make-string 1000000 #\+)))))
    (check-equal? (string-length (diff-line-text (car long))) (add1 longest-line)))

  (for ([(headers note)
         (hash '("Binary files /dev/null and b/f differ") "Binary file"
               '("old mode 100644" "new mode 100755") "Only the file mode changed: 100644 → 100755"
               '("similarity index 100%" "rename from a" "rename to b") "Renamed without changes"
               '("new file mode 100644" "index 0..e") "Empty file"
               '() "No changes")])
    (test-case (format "without lines: ~a" note)
      (check-equal? (apply parse headers) (diff (vector) note)))))
