#lang racket/base

(provide (struct-out fill)
         (struct-out words)
         (struct-out checkbox)
         (struct-out clip)
         (struct-out target)
         (struct-out type)
         target-at
         shorten
         path-words
         wrapped-words
         button
         separator
         scrollbar
         scrollbar-step
         margin
         header-height
         row-height)

(require racket/list
         racket/match
         racket/string)

(struct fill (x y width height radius color) #:transparent)
(struct words (x middle text font color) #:transparent)
(struct checkbox (x middle size staged) #:transparent)
(struct clip (x y width height items) #:transparent)
(struct target (x y width height value) #:transparent)
(struct type (measure line-height))

(define margin 12)
(define header-height 38)
(define button-height 24)
(define scrollbar-width 12)
(define smallest-thumb 24)
(define ellipsis "…")

(define (row-height type) (+ ((type-line-height type) 'ui) 7))

(define (target-at items x y)
  (define (inside? left top width height)
    (and (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height))))
  (for/fold ([found #f]) ([item (in-list items)])
    (match item
      [(target left top width height value) #:when (inside? left top width height) value]
      [(clip left top width height inner) #:when (inside? left top width height)
       (or (target-at inner x y) found)]
      [_ found])))

(define (shorten type font text room side)
  (define (fits? shown) (<= ((type-measure type) font shown) room))
  (define (shortened kept)
    (if (eq? side 'end)
        (string-append (substring text 0 kept) ellipsis)
        (string-append ellipsis (substring text (- (string-length text) kept)))))
  (if (fits? text)
      text
      (let search ([fitting 0] [too-long (string-length text)])
        (define middle (quotient (+ fitting too-long) 2))
        (cond
          [(= middle fitting) (shortened fitting)]
          [(fits? (shortened middle)) (search middle too-long)]
          [else (search fitting middle)]))))

(define (path-words type path x middle room font)
  (match-define (list _ folder name) (regexp-match #rx"^(.*/)?([^/]+/?)$" path))
  (define shown-name (shorten type font name room 'end))
  (define room-left (- room ((type-measure type) font shown-name)))
  (define shown-folder (if folder (shorten type font folder room-left 'start) ""))
  (define folder-width ((type-measure type) font shown-folder))
  (define folder-fits? (<= folder-width room-left))
  (append (if folder-fits? (list (words x middle shown-folder font 'dim)) '())
          (list (words (if folder-fits? (+ x folder-width) x) middle shown-name font 'text))))

(define (wrapped-words type text x top room font color)
  (define (fits? line) (<= ((type-measure type) font line) room))
  (define lines
    (for/fold ([lines '()] #:result (reverse lines)) ([word (in-list (string-split text))])
      (define longer (and (pair? lines) (string-append (car lines) " " word)))
      (if (and longer (fits? longer))
          (cons longer (cdr lines))
          (cons word lines))))
  (define line-height ((type-line-height type) font))
  (for/list ([line (in-list lines)] [index (in-naturals)])
    (define shown (shorten type font line room 'end))
    (words (+ x (/ (- room ((type-measure type) font shown)) 2))
           (+ top (* (+ index 1/2) line-height))
           shown font color)))

(define (button type label right middle value #:look look #:hovered hovered)
  (define width (+ ((type-measure type) 'ui label) (* 2 margin)))
  (define-values (left top) (values (- right width) (- middle (/ button-height 2))))
  (define-values (background color)
    (match look
      ['primary (values (if (equal? hovered value) 'accent-hovered 'accent) 'on-accent)]
      ['disabled (values 'disabled 'faint)]
      ['plain (values (if (equal? hovered value) 'hovered 'background) 'dim)]))
  (append (list (fill left top width button-height 5 background)
                (words (+ left margin) middle label 'ui color))
          (if (eq? look 'disabled) '() (list (target left top width button-height value)))))

(define (separator y width)
  (fill 0 y width 1 0 'border))

(define (thumb-height viewport content)
  (max smallest-thumb (* viewport (/ viewport content))))

(define (scrollbar width top viewport content scroll value hovered)
  (cond
    [(<= content viewport) '()]
    [else
     (define height (thumb-height viewport content))
     (define thumb-top (+ top (* (/ scroll (- content viewport)) (- viewport height))))
     (define left (- width scrollbar-width))
     (list (fill (+ left 4) (+ thumb-top 2) 5 (- height 4) 2.5 (if (equal? hovered value) 'thumb-hovered 'thumb))
           (target left thumb-top scrollbar-width height value))]))

(define (scrollbar-step viewport content)
  (/ (- content viewport) (- viewport (thumb-height viewport content))))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 16)))

  (test-case "the topmost target is found, inside of a clip only where it is visible"
    (define items
      (list (target 0 0 100 100 'below)
            (clip 0 0 100 50 (list (target 0 40 100 40 'clipped)))
            (target 90 0 10 100 'edge)))
    (for ([x '(5 5 5 95 100)] [y '(10 45 60 45 0)] [expected '(below clipped below edge #f)])
      (check-equal? (target-at items x y) expected)))

  (test-case "a long text is shortened on the given side"
    (check-equal? (shorten fixed 'ui "abcdef" 60 'end) "abcdef")
    (check-equal? (shorten fixed 'ui "abcdef" 40 'end) "abc…")
    (check-equal? (shorten fixed 'ui "abcdef" 40 'start) "…def")
    (check-equal? (shorten fixed 'ui "abcdef" 5 'end) "…"))

  (define (shown-path path room)
    (for/list ([shown (path-words fixed path 0 0 room 'ui)])
      (list (words-x shown) (words-text shown) (words-color shown))))

  (test-case "the folder of a path is dimmed, and shortened before the name"
    (check-equal? (shown-path "name" 100) '((0 "" dim) (0 "name" text)))
    (check-equal? (shown-path "a/b/name" 100) '((0 "a/b/" dim) (40 "name" text)))
    (check-equal? (shown-path "folder/name" 70) '((0 "…r/" dim) (30 "name" text)))
    (check-equal? (shown-path "folder/name" 40) '((0 "name" text)))
    (check-equal? (shown-path "folder/name" 30) '((0 "na…" text)))
    (check-equal? (shown-path "folder/nested/" 200) '((0 "folder/" dim) (70 "nested/" text))))

  (test-case "words are wrapped and centered"
    (check-equal? (map words-text (wrapped-words fixed "one two three verylongword" 0 0 80 'ui 'dim))
                  '("one two" "three" "verylon…"))
    (check-equal? (words-x (car (wrapped-words fixed "ab" 10 0 100 'ui 'dim))) 50))

  (test-case "the scrollbar reaches both ends, dragging it by a step scrolls by the same share"
    (define (thumb scroll) (filter target? (scrollbar 100 20 100 1000 scroll 'thumb #f)))
    (check-equal? (scrollbar 100 20 100 100 0 'thumb #f) '())
    (check-equal? (map target-y (thumb 0)) '(20))
    (check-equal? (map (λ (shown) (+ (target-y shown) (target-height shown))) (thumb 900)) '(120))
    (define moved (- (target-y (car (thumb 900))) (target-y (car (thumb 0)))))
    (check-equal? (* moved (scrollbar-step 100 1000)) 900)))
