#lang racket/base

(provide (struct-out fill)
         (struct-out words)
         (struct-out checkbox)
         (struct-out icon)
         (struct-out lit-icon)
         (struct-out clip)
         (struct-out target)
         (struct-out tipped)
         (struct-out tip)
         (struct-out type)
         target-at
         tip-at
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
(struct icon (x middle size kind) #:transparent)
(struct lit-icon icon () #:transparent)
(struct clip (x y width height items) #:transparent)
(struct target (x y width height value) #:transparent)
(struct tipped (x y width height tip) #:transparent)
(struct tip (text shortcut) #:transparent)
(struct type (measure line-height))

(define margin 12)
(define header-height 38)
(define button-height 24)
(define scrollbar-width 12)
(define smallest-thumb 24)
(define ellipsis "…")

(define (row-height type) (+ ((type-line-height type) 'ui) 7))

(define (find-at items x y found-in)
  (define (inside? left top width height)
    (and (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height))))
  (for/fold ([found #f]) ([item (in-list items)])
    (match item
      [(clip left top width height inner) #:when (inside? left top width height)
       (or (find-at inner x y found-in) found)]
      [_ (or (found-in item inside?) found)])))

(define (target-at items x y)
  (find-at items x y
           (λ (item inside?)
             (match item
               [(target left top width height value) #:when (inside? left top width height) value]
               [_ #f]))))

(define (tip-at items x y)
  (find-at items x y
           (λ (item inside?)
             (match item
               [(tipped left top width height _) #:when (inside? left top width height) item]
               [_ #f]))))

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

(define (wrapped-words type text x top room font color #:align [align 'center])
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
    (words (if (eq? align 'left) x (+ x (/ (- room ((type-measure type) font shown)) 2)))
           (+ top (* (+ index 1/2) line-height))
           shown font color)))

(define (button type label right middle value #:tip shown-tip #:look look #:hovered hovered)
  (define width (+ ((type-measure type) 'ui label) (* 2 margin)))
  (define-values (left top) (values (- right width) (- middle (/ button-height 2))))
  (define-values (background color)
    (match look
      ['primary (values (if (equal? hovered value) 'accent-hovered 'accent) 'on-accent)]
      ['disabled (values 'disabled 'faint)]
      [(or 'plain 'outlined) (values (if (equal? hovered value) 'hovered 'background) 'dim)]))
  (define edge (if (eq? look 'outlined) 1 0))
  (append (if (zero? edge) '() (list (fill left top width button-height 5 'border)))
          (list (fill (+ left edge) (+ top edge) (- width (* 2 edge)) (- button-height (* 2 edge)) (- 5 edge) background)
                (words (+ left margin) middle label 'ui color)
                (tipped left top width button-height shown-tip))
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

  (define (shown-path path room)
    (for/list ([shown (path-words fixed path 0 0 room 'ui)])
      (list (words-x shown) (words-text shown) (words-color shown))))

  (test-case "the folder of a path is dimmed, and shortened before the name"
    (check-equal? (shown-path "name" 100) '((0 "" dim) (0 "name" text)))
    (check-equal? (shown-path "a/b/name" 100) '((0 "a/b/" dim) (40 "name" text)))
    (check-equal? (shown-path "folder/name" 70) '((0 "…r/" dim) (30 "name" text)))
    (check-equal? (shown-path "folder/name" 40) '((0 "name" text)))
    (check-equal? (shown-path "folder/name" 30) '((0 "na…" text)))
    (check-equal? (shown-path "folder/nested/" 200) '((0 "folder/" dim) (70 "nested/" text)))))
