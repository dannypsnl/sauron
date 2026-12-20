#lang racket/base

(provide list-view
         list-extent
         offset-to-show
         code-header-view)

(require racket/list
         racket/match
         "../drawing/layout.rkt"
         "group.rkt"
         "model.rkt")

(define gap 10)
(define above-file 6)
(define divider-width 4)

(define (header type width title-items detail detail-color)
  (define detail-left
    (+ gap (for/fold ([right margin]) ([item (in-list title-items)])
             (max right (+ (words-x item) ((type-measure type) (words-font item) (words-text item)))))))
  (append (list (fill 0 0 width header-height 0 'header)
                (separator (sub1 header-height) width))
          title-items
          (if detail
              (list (words detail-left (/ header-height 2)
                           (shorten type 'small detail (- width detail-left margin) 'end) 'small detail-color))
              '())))

(define (code-header-view type width shown)
  (if shown
      (header type width
              (path-words type (code-name shown) margin (/ header-height 2) (- width (* 2 margin)) 'bold)
              (code-note shown) 'conflict)
      (header type width '() #f 'dim)))

(define (rows-of groups)
  (append* (for/list ([group (in-list groups)]) (cons group (file-group-references group)))))
(define (height-of type row)
  (+ (row-height type) (if (file-group? row) above-file 0)))

(define (list-extent type groups height)
  (values (max 0 (- height header-height))
          (for/sum ([row (in-list (rows-of groups))]) (height-of type row))))

(define (offset-to-show type groups selected height scroll)
  (define-values (viewport _content) (list-extent type groups height))
  (define top
    (for/sum ([row (in-list (rows-of groups))] #:break (eq? row selected)) (height-of type row)))
  (define first-of-file? (for/or ([group (in-list groups)]) (eq? selected (first (file-group-references group)))))
  (define shown-top (if first-of-file? (- top (row-height type) above-file) top))
  (max (min scroll shown-top) (- (+ top (row-height type)) viewport)))

(define (list-view type width height #:title title #:detail detail #:groups groups #:note note
                   #:selected selected #:hovered hovered #:scroll scroll)
  (define measure (type-measure type))
  (define-values (viewport content) (list-extent type groups height))
  (define longest
    (for*/fold ([longest 0]) ([group (in-list groups)] [r (in-list (file-group-references group))])
      (max longest (reference-line r))))
  (define numbers-right (+ margin 8 (measure 'code (number->string (add1 longest)))))
  (append
   (header type width
           (list (words margin (/ header-height 2) (shorten type 'bold title (- width (* 2 margin)) 'end) 'bold 'text))
           detail 'dim)
   (list (clip 0 header-height width viewport
               (for/fold ([items '()] [top (- header-height scroll)] #:result items)
                         ([row (in-list (rows-of groups))])
                 (define bottom (+ top (height-of type row)))
                 (values (if (and (> bottom header-height) (< top height))
                             (append items
                                     (if (file-group? row)
                                         (file-items type row (+ top above-file) width)
                                         (reference-items type row (eq? row selected) (eq? row hovered)
                                                          numbers-right top width)))
                             items)
                         bottom))))
   (if note
       (wrapped-words type note 24 (+ header-height (* viewport 1/3)) (- width 48) 'ui 'dim)
       '())
   (scrollbar width header-height viewport content scroll 'thumb hovered)
   (list (fill (sub1 width) 0 1 height 0 'border)
         (target (- width divider-width) 0 divider-width height 'divider))))

(define (file-items type group top width)
  (define middle (+ top (/ (row-height type) 2)))
  (define count (number->string (length (file-group-references group))))
  (define count-left (- width margin ((type-measure type) 'small count)))
  (append (path-words type (file-group-name group) margin middle (- count-left margin gap) 'bold)
          (list (words count-left middle count 'small 'faint))))

(define (reference-items type r selected? hovered? numbers-right top width)
  (define measure (type-measure type))
  (define height (row-height type))
  (define middle (+ top (/ height 2)))
  (define number (number->string (add1 (reference-line r))))
  (define left (+ numbers-right gap))
  (define room (- width left margin))
  (define-values (text start end) (text-around-name type r room))
  (append
   (cond
     [selected? (list (fill 4 top (- width 8) height 4 'selected))]
     [hovered? (list (fill 4 top (- width 8) height 4 'hovered))]
     [else '()])
   (if (< start end)
       (list (fill (+ left (measure 'code (substring text 0 start)) -1) (+ top 3)
                   (+ (measure 'code (substring text start end)) 2) (- height 6) 3 (if selected? 'match 'other-match)))
       '())
   (list (words (- numbers-right (measure 'code number)) middle number 'code 'faint)
         (words left middle text 'code (if (reference-found? r) 'text 'faint))
         (target 0 top width height r))))

(define characters-before-name 12)
(define (text-around-name type r room)
  (define text (reference-text r))
  (define start (min (reference-column r) (string-length text)))
  (define end (min (+ start (- (reference-end r) (reference-start r))) (string-length text)))
  (define from
    (if (<= ((type-measure type) 'code (string-append (substring text 0 end) "…")) room)
        0
        (max 0 (- start characters-before-name))))
  (define moved (if (zero? from) 0 (sub1 from)))
  (define shown
    (shorten type 'code (if (zero? from) text (string-append "…" (substring text from))) room 'end))
  (define (within position) (min (- position moved) (string-length shown)))
  (if (reference-found? r)
      (values shown (within start) (within end))
      (values shown 0 0)))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 16)))
  (define (reference-to text name)
    (define start (caar (regexp-match-positions name text)))
    (reference "a.rkt" "" start (+ start (string-length name)) 0 text start #t))
  (define (shown-around-name text room)
    (define-values (shown start end) (text-around-name fixed (reference-to text "name") room))
    (list shown (substring shown start end)))

  (test-case "the name stays visible in a row that is too narrow for its line"
    (check-equal? (shown-around-name "(f name)" 200) '("(f name)" "name"))
    (check-equal? (shown-around-name "(f name and much more)" 100) '("(f name a…" "name"))
    (check-equal? (shown-around-name "(a-function of-many-arguments name 1 2 3)" 200)
                  '("…y-arguments name 1…" "name"))))
