#lang racket/gui
(provide reference-list%)
(require framework
         "group.rkt"
         "../overlay.rkt")

(define margin 4)
(define indent 12)
(define double-click-interval (send (new keymap%) get-double-click-interval))

(define reference-list%
  (class text:standard-style-list%
    (init-field [on-select void] [on-open void])
    (inherit lock erase insert hide-caret begin-edit-sequence end-edit-sequence set-cursor
             find-line line-location line-start-position scroll-to-position
             get-admin invalidate-bitmap-cache dc-location-to-editor-location)
    (super-new)
    (hide-caret #t)
    (set-cursor (make-object cursor% 'arrow))
    (lock #t)

    (define rows (vector))
    (define longest-number "")
    (define selected #f)
    (define last-click #f)

    (define/public (show-groups groups)
      (show-rows! (append* (for/list ([group (in-list groups)])
                             (cons (file-group-name group) (file-group-references group))))))
    (define/public (show-message message)
      (show-rows! (list message)))
    (define/private (show-rows! new-rows)
      (set! rows (list->vector new-rows))
      (set! longest-number
            (number->string (apply max 0 (map (compose1 add1 reference-line) (filter reference? new-rows)))))
      (lock #f)
      (begin-edit-sequence #f #f)
      (erase)
      (insert (make-string (sub1 (vector-length rows)) #\newline))
      (end-edit-sequence)
      (lock #t)
      (select! (next-reference -1 1)))

    (define/public (selected-reference)
      (and selected (vector-ref rows selected)))
    (define/public (move-selection step)
      (define next (and selected (next-reference selected step)))
      (when next (select! next)))
    (define/private (next-reference row step)
      (for/first ([next (in-range (+ row step) (if (positive? step) (vector-length rows) -1) step)]
                  #:when (reference? (vector-ref rows next)))
        next))
    (define/private (select! row)
      (set! selected row)
      (when row
        (define top (if (reference? (vector-ref rows (sub1 row))) row (sub1 row)))
        (scroll-to-position (line-start-position top) #f (line-start-position row)))
      (invalidate-bitmap-cache)
      (on-select (selected-reference)))

    (define/override (on-event event)
      (if (send event button-down? 'left)
          (click! (reference-row-at event) (send event get-time-stamp))
          (super on-event event)))
    (define/private (click! row time)
      (when row
        (define again? (and (equal? (car (or last-click '(#f))) row)
                            (<= (- time (cdr last-click)) double-click-interval)))
        (set! last-click (if again? #f (cons row time)))
        (if again?
            (on-open (selected-reference))
            (select! row))))
    (define/private (reference-row-at event)
      (define-values (_x y)
        (dc-location-to-editor-location (send event get-x) (send event get-y)))
      (define row (find-line y))
      (and (< -1 y (line-location (vector-length rows)))
           (reference? (vector-ref rows row))
           row))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (unless before?
        (call-restoring-dc dc (λ () (paint-rows dc top bottom dx dy)))))
    (define/private (paint-rows dc top bottom dx dy)
      (define-values (view-left view-width) (values (box 0) (box 0)))
      (send (get-admin) get-view view-left #f view-width #f)
      (define x (+ dx (unbox view-left)))
      (send dc set-smoothing 'aligned)
      (send dc set-font (editor-font))
      (send dc set-text-mode 'transparent)
      (send dc set-pen "black" 1 'transparent)
      (define number-width (text-width dc longest-number))
      (for ([row (in-range (find-line top) (min (vector-length rows) (add1 (find-line bottom))))])
        (define y (+ dy (line-location row)))
        (when (eqv? row selected)
          (send dc set-brush (popup-selected-color) 'solid)
          (send dc draw-rounded-rectangle (+ x 2) y (max 0 (- (unbox view-width) 4))
                (- (line-location (add1 row)) (line-location row)) 3))
        (match (vector-ref rows row)
          [(? string? name)
           (paint-text dc name (+ x margin) y (- (unbox view-width) (* 2 margin))
                       (text-color) #:keep-end? #t)]
          [(reference _path _analyzed _start _end line text found?)
           (define number (number->string (add1 line)))
           (define number-right (+ x margin indent number-width))
           (define text-x (+ number-right indent))
           (paint-text dc number (- number-right (text-width dc number)) y number-width
                       (dimmed-text-color))
           (paint-text dc text text-x y (- (+ x (unbox view-width)) margin text-x)
                       (if found? (text-color) (dimmed-text-color)))])))))

(define (paint-text dc text x y width color #:keep-end? [keep-end? #f])
  (send dc set-text-foreground color)
  (send dc draw-text (shorten text (λ (t) (<= (text-width dc t) width)) #:keep-end? keep-end?)
        x y #t))
(define (text-width dc text)
  (define-values (width _height _descent _space) (send dc get-text-extent text #f #t))
  width)

(define (shorten text fits? #:keep-end? [keep-end? #f])
  (define (shortened kept)
    (cond
      [(= kept (string-length text)) text]
      [keep-end? (string-append "…" (substring text (- (string-length text) kept)))]
      [else (string-append (substring text 0 kept) "…")]))
  (let grow ([kept 0] [step (string-length text)])
    (cond
      [(zero? step) (shortened kept)]
      [(and (<= (+ kept step) (string-length text)) (fits? (shortened (+ kept step))))
       (grow (+ kept step) step)]
      [else (grow kept (quotient step 2))])))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "../test-screen.rkt")

  (isolate-preferences!)

  (define (lines-of name . lines)
    (file-group name (for/list ([line (in-list lines)])
                       (reference (build-path name) "" 0 0 line (format "line ~a" line) #t))))
  (define two-files (list (lines-of "a.rkt" 3 8) (lines-of "b.rkt" 1)))

  (define (open-list groups)
    (define selections '())
    (define opened '())
    (define rows
      (new reference-list%
           [on-select (λ (r) (set! selections (cons (and r (place-of r)) selections)))]
           [on-open (λ (r) (set! opened (cons (place-of r) opened)))]))
    (send rows set-admin (new test-screen%))
    (send rows show-groups groups)
    (values rows (λ () selections) (λ () opened)))
  (define (place-of r)
    (list (path->string (reference-path r)) (reference-line r)))
  (define (selected rows) (place-of (send rows selected-reference)))

  (test-case "moving skips the file names and stops at both ends"
    (define-values (rows selections _opened) (open-list two-files))
    (check-equal? (selected rows) '("a.rkt" 3))
    (for ([step '(-1 1 1 1 -1)]
          [expected '(("a.rkt" 3) ("a.rkt" 8) ("b.rkt" 1) ("b.rkt" 1) ("a.rkt" 8))])
      (send rows move-selection step)
      (check-equal? (selected rows) expected))
    (check-equal? (reverse (selections))
                  '(("a.rkt" 3) ("a.rkt" 8) ("b.rkt" 1) ("a.rkt" 8))))

  (define (row-y rows row) (add1 (send rows line-location row)))
  (define (click rows row [time 0])
    (send rows on-event (new mouse-event% [event-type 'left-down] [left-down #t]
                             [x 50] [y (exact-ceiling (row-y rows row))] [time-stamp time])))

  (test-case "a click selects, a double click opens, file names react to neither"
    (define-values (rows _selections opened) (open-list two-files))
    (click rows 4)
    (check-equal? (selected rows) '("b.rkt" 1))
    (click rows 3 1)
    (click rows 3 2)
    (send rows on-event (new mouse-event% [event-type 'left-down] [left-down #t] [x 50] [y 290]))
    (check-equal? (selected rows) '("b.rkt" 1))
    (check-equal? (opened) '())
    (click rows 2 10000)
    (click rows 2 10001)
    (check-equal? (opened) '(("a.rkt" 8)))
    (click rows 2 10002)
    (check-equal? (opened) '(("a.rkt" 8))))

  (test-case "a message replaces the references"
    (define-values (rows selections _opened) (open-list two-files))
    (send rows show-message "No references found")
    (check-false (send rows selected-reference))
    (check-false (first (selections)))
    (send rows move-selection 1)
    (check-false (send rows selected-reference)))

  (test-case "text that does not fit is cut, a file name keeps its end"
    (define (at-most n) (λ (text) (<= (string-length text) n)))
    (check-equal? (shorten "(define d 1)" (at-most 12)) "(define d 1)")
    (check-equal? (shorten "(define d 1)" (at-most 8)) "(define…")
    (check-equal? (shorten "/long/a.rkt" (at-most 6) #:keep-end? #t) "…a.rkt")
    (check-equal? (shorten "(define d 1)" (at-most 0)) "…")))
