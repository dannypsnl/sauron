#lang racket/gui

(provide search%)

(require "pattern.rkt")

(define pause-after-edit 150)
(define edits-to-follow 50)

(define search%
  (class object%
    (init-field [on-change void])
    (super-new)

    (define text #f)
    (define asked (query "" #f #f #f))
    (define pattern #f)
    (define matches (vector))
    (define edits '())
    (define snapshot #f)
    (define worker #f)
    (define select-found? #f)
    (define waiting '())
    (define range-in-use #f)
    (define last-selected #f)
    (define selecting? #f)
    (define replacing? #f)
    (define shown-index #f)
    (define after-edit (new timer% [notify-callback (λ () (look!))]))

    (define/public (get-text) text)
    (define/public (get-query) asked)
    (define/public (get-trouble) (and (string? pattern) pattern))
    (define/public (looking?) (and text (or worker (not snapshot)) #t))

    (define/public (get-range) range-in-use)
    (define/public (can-limit?) (and (or range-in-use last-selected) #t))
    (define/public (toggle-range!)
      (when (can-limit?)
        (set! range-in-use (and (not range-in-use) last-selected))
        (when range-in-use
          (select-range! (car range-in-use) (car range-in-use))
          (set! select-found? #t))
        (look!)))

    (define/public (get-matches)
      (set! matches (if (> (length edits) edits-to-follow) (vector) (shift-matches matches (reverse edits))))
      (set! edits '())
      matches)
    (define/public (get-index)
      (and text (match-at-or-after (get-matches) (send text get-start-position))))

    (define/public (search-in! new-text)
      (unless (eq? new-text text)
        (stop!)
        (when text (send text show-matches-of! #f))
        (set!-values (text snapshot matches edits waiting) (values new-text #f (vector) '() '()))
        (set!-values (range-in-use last-selected) (values #f (and text (selected-range))))
        (when text
          (send text show-matches-of! this)
          (look!))))

    (define/public (ask! #:text [new-text (query-text asked)] #:case? [case? (query-case? asked)]
                         #:words? [words? (query-words? asked)] #:regexp? [regexp? (query-regexp? asked)])
      (define new-query (query new-text case? words? regexp?))
      (unless (equal? new-query asked)
        (set! asked new-query)
        (set! pattern (compile-query asked))
        (set! select-found? #t)
        (look!)))

    (define/private (stop!)
      (send after-edit stop)
      (when worker (kill-thread worker))
      (set! worker #f))

    (define/private (look!)
      (stop!)
      (when text
        (unless snapshot (set! snapshot (text-of text)))
        (cond
          [(regexp? pattern)
           (define-values (looked-through looked-for range) (values snapshot pattern range-in-use))
           (define searcher
             (thread
              (λ ()
                (define all (find-matches looked-through looked-for))
                (define found (if range (within range all) all))
                (queue-callback (λ () (when (eq? worker searcher) (found! found))) #f))))
           (set! worker searcher)]
          [else (found! (vector))])))

    (define/private (found! found)
      (set!-values (worker matches edits) (values #f found '()))
      (define select? select-found?)
      (set! select-found? #f)
      (when select?
        (define index (get-index))
        (when index (select! index)))
      (changed!)
      (define acts (reverse waiting))
      (set! waiting '())
      (for ([act (in-list acts)]) (act)))

    (define/private (when-found act)
      (cond
        [(not text) (void)]
        [(or worker (pair? waiting)) (set! waiting (cons act waiting))]
        [(looking?)
         (set! waiting (cons act waiting))
         (look!)]
        [else (act)]))

    (define/private (changed!)
      (set! shown-index (get-index))
      (when text (send text matches-changed!))
      (on-change))

    (define/private (select! index)
      (match-define (cons start end) (vector-ref matches index))
      (select-range! start end)
      (send text scroll-to-position start #f end 'none))

    (define/private (select-range! start end)
      (set! selecting? #t)
      (send text set-position start end)
      (set! selecting? #f))
    (define/private (selected-range)
      (define-values (start end) (values (send text get-start-position) (send text get-end-position)))
      (and (< start end) (cons start end)))

    (define/private (selected? index)
      (equal? (vector-ref matches index) (cons (send text get-start-position) (send text get-end-position))))

    (define/public (step! direction)
      (when-found
       (λ ()
         (define index (get-index))
         (when index
           (select! (cond
                      [(eq? direction 'backward) (match-before matches (send text get-start-position))]
                      [(selected? index) (modulo (add1 index) (vector-length matches))]
                      [else index]))))))

    (define/public (replace! template)
      (when-found
       (λ ()
         (define index (get-index))
         (when index
           (define new-text (replacement-of snapshot index template))
           (define start (car (vector-ref matches index)))
           (replace-matches! (list index) (list new-text))
           (unless snapshot
             (define after (+ start (string-length new-text)))
             (select-range! after after)
             (set! select-found? #t)
             (look!))))))
    (define/public (replace-all! template)
      (when-found
       (λ ()
         (define last-to-first (range (sub1 (vector-length matches)) -1 -1))
         (define original snapshot)
         (replace-matches! last-to-first (for/list ([index (in-list last-to-first)])
                                           (replacement-of original index template)))
         (unless snapshot (look!)))))
    (define/private (replacement-of original index template)
      (if (query-regexp? asked)
          (replacement original pattern (vector-ref matches index) template)
          template))
    (define/private (replace-matches! indexes new-texts)
      (set! replacing? #t)
      (send text begin-edit-sequence)
      (for ([index (in-list indexes)] [new-text (in-list new-texts)])
        (match-define (cons start end) (vector-ref matches index))
        (send text insert new-text start end))
      (set! replacing? #f)
      (unless snapshot (set! matches (vector)))
      (send text end-edit-sequence))

    (define/public (edited! start change)
      (set! snapshot #f)
      (define (shift range) (and range (shift-range range start change)))
      (set!-values (range-in-use last-selected) (values (shift range-in-use) (shift last-selected)))
      (unless replacing?
        (set! edits (cons (cons start change) edits))
        (send after-edit start pause-after-edit #t)))

    (define/public (caret-moved!)
      (define could-limit? (can-limit?))
      (unless (or selecting? replacing?)
        (set! last-selected (selected-range)))
      (when (and (null? edits)
                 (not (and (equal? (get-index) shown-index) (eq? (can-limit?) could-limit?))))
        (changed!)))))

(define (text-of text)
  (define all (string-copy (send text get-text 0 'eof #f)))
  (let mark ([snip (send text find-next-non-string-snip #f)])
    (when snip
      (define start (send text get-snip-position snip))
      (for ([position (in-range start (+ start (send snip get-count)))])
        (string-set! all position not-text))
      (mark (send text find-next-non-string-snip snip))))
  all)

(module+ test
  (require framework
           rackunit
           "marks.rkt"
           "../test-preferences.rkt"
           "../test-screen.rkt")

  (isolate-preferences!)

  (define (await-matches search)
    (let wait ([rounds 1000])
      (when (and (send search looking?) (positive? rounds))
        (sleep 0.01)
        (yield)
        (wait (sub1 rounds))))
    (yield))
  (define (call-with-search content use)
    (define text (new (searched-text-mixin text:basic%)))
    (send text set-admin (new test-screen%))
    (send text insert content)
    (send text set-max-undo-history 'forever)
    (send text set-position 0)
    (define search (new search%))
    (send search search-in! text)
    (use text search)
    (send search search-in! #f))
  (define (ask! search asked #:regexp? [regexp? #f])
    (send search ask! #:text asked #:regexp? regexp?)
    (await-matches search))
  (define (selection text)
    (list (send text get-start-position) (send text get-end-position)))
  (define (step! search direction)
    (send search step! direction)
    (await-matches search))

  (test-case "typing selects the first match after the caret, typing on stays there while it matches"
    (call-with-search "area shape square shade"
      (λ (text search)
        (send text set-position 3)
        (ask! search "sha")
        (check-equal? (selection text) '(5 8))
        (ask! search "shad")
        (check-equal? (selection text) '(18 22))
        (ask! search "shadow")
        (check-equal? (selection text) '(18 22))
        (check-false (send search get-index)))))

  (test-case "next and previous go through the matches and around the ends"
    (call-with-search "one two one two one"
      (λ (text search)
        (ask! search "one")
        (define (positions direction)
          (for/list ([_ 4]) (step! search direction) (cons (send search get-index) (selection text))))
        (check-equal? (positions 'forward) '((1 8 11) (2 16 19) (0 0 3) (1 8 11)))
        (check-equal? (positions 'backward) '((0 0 3) (2 16 19) (1 8 11) (0 0 3))))))

  (test-case "next goes to the match after the caret when the caret was moved away"
    (call-with-search "one two one two one"
      (λ (text search)
        (ask! search "one")
        (send text set-position 5)
        (check-equal? (send search get-index) 1)
        (step! search 'forward)
        (check-equal? (selection text) '(8 11)))))

  (test-case "enter right after typing waits for the matches"
    (call-with-search "one two one two one"
      (λ (text search)
        (send search ask! #:text "one")
        (send search step! 'forward)
        (await-matches search)
        (check-equal? (selection text) '(8 11)))))

  (test-case "editing the text finds new matches, the caret stays"
    (call-with-search "one two"
      (λ (text search)
        (ask! search "one")
        (send text insert "one " 4)
        (check-equal? (send search get-matches) (vector '(0 . 3)))
        (send text set-position 6)
        (await-matches search)
        (check-equal? (send search get-matches) (vector '(0 . 3) '(4 . 7)))
        (check-equal? (selection text) '(6 6)))))

  (test-case "a bad regular expression is told, the text and the caret stay"
    (call-with-search "f(a) f(b)"
      (λ (text search)
        (ask! search "f(" #:regexp? #f)
        (check-equal? (selection text) '(0 2))
        (ask! search "f(" #:regexp? #t)
        (check-pred string? (send search get-trouble))
        (check-equal? (send search get-matches) (vector))
        (step! search 'forward)
        (check-equal? (selection text) '(0 2))
        (ask! search "f\\(b" #:regexp? #t)
        (check-false (send search get-trouble))
        (check-equal? (selection text) '(5 8)))))

  (test-case "an endless regular expression is given up as soon as something else is asked"
    (call-with-search (string-append (make-string 60 #\a) " area")
      (λ (text search)
        (send search ask! #:text "(a|aa)+b" #:regexp? #t)
        (yield)
        (check-true (send search looking?))
        (ask! search "are" #:regexp? #f)
        (check-equal? (selection text) '(61 64)))))

  (define (content text) (send text get-text))

  (test-case "replacing goes on to the next match, what was put in is not replaced again"
    (call-with-search "one two one two one"
      (λ (text search)
        (ask! search "one")
        (send search replace! "one more")
        (await-matches search)
        (check-equal? (content text) "one more two one two one")
        (check-equal? (selection text) '(13 16))
        (send search replace! "1")
        (send search replace! "2")
        (await-matches search)
        (check-equal? (content text) "one more two 1 two 2")
        (send text undo)
        (check-equal? (content text) "one more two 1 two one"))))

  (test-case "one undo reverts replacing all"
    (call-with-search "one two one\ntwo one"
      (λ (text search)
        (ask! search "one")
        (send search replace-all! "1")
        (check-equal? (content text) "1 two 1\ntwo 1")
        (await-matches search)
        (check-equal? (vector-length (send search get-matches)) 0)
        (send text undo)
        (check-equal? (content text) "one two one\ntwo one")
        (await-matches search)
        (check-equal? (vector-length (send search get-matches)) 3))))

  (test-case "a replacement is kept as it is, except for a regular expression: it can use the parts of the match"
    (call-with-search "area-1 area-2"
      (λ (text search)
        (ask! search "area")
        (send search replace-all! "\\1&")
        (check-equal? (content text) "\\1&-1 \\1&-2")
        (send text undo)
        (ask! search "(\\w+)-(\\d)" #:regexp? #t)
        (send search replace-all! "\\2-\\1")
        (check-equal? (content text) "1-area 2-area"))))

  (test-case "a locked text is not replaced"
    (call-with-search "one two"
      (λ (text search)
        (ask! search "one")
        (send text lock #t)
        (send search replace! "1")
        (send search replace-all! "1")
        (check-equal? (content text) "one two")
        (check-equal? (selection text) '(0 3))
        (send text lock #f))))

  (test-case "only the selected lines are searched and replaced, the rest stays as it is"
    (call-with-search "one\none two one\none\none"
      (λ (text search)
        (send text set-position 4 19)
        (ask! search "one")
        (check-equal? (vector-length (send search get-matches)) 5)
        (send search toggle-range!)
        (await-matches search)
        (check-equal? (send search get-matches) (vector '(4 . 7) '(12 . 15) '(16 . 19)))
        (check-equal? (selection text) '(4 7))
        (send search replace! "a one")
        (await-matches search)
        (check-equal? (selection text) '(14 17))
        (send search replace-all! "1")
        (await-matches search)
        (check-equal? (content text) "one\na 1 two 1\n1\none")
        (check-equal? (send search get-range) '(4 . 15))
        (send search toggle-range!)
        (await-matches search)
        (check-equal? (vector-length (send search get-matches)) 2))))

  (test-case "without a selection there is nothing to limit the search to"
    (call-with-search "one two"
      (λ (text search)
        (ask! search "one")
        (check-false (send search can-limit?))
        (send text set-position 0 5)
        (check-true (send search can-limit?))
        (send text set-position 2)
        (check-false (send search can-limit?))
        (send search toggle-range!)
        (check-false (send search get-range)))))

  (test-case "images are skipped"
    (call-with-search "a b"
      (λ (text search)
        (send text insert (make-object image-snip% (make-bitmap 4 4)) 1)
        (ask! search "a." #:regexp? #t)
        (check-equal? (send search get-matches) (vector))
        (ask! search "b" #:regexp? #f)
        (check-equal? (selection text) '(3 4)))))

  (test-case "20000 lines are searched without blocking for long"
    (call-with-search (string-append* (for/list ([line 20000]) (format "(define (area-~a x) x)\n" line)))
      (λ (text search)
        (define blocked
          (for/list ([asked '("a" "ar" "are" "area")])
            (define before (current-inexact-milliseconds))
            (send search ask! #:text asked)
            (- (current-inexact-milliseconds) before)))
        (check-true (< (apply max blocked) 200) (format "~a" blocked))
        (await-matches search)
        (check-equal? (vector-length (send search get-matches)) 20000)))))
