#lang racket/base

(provide places-view
         places-extent
         offset-to-show)

(require racket/list
         racket/math
         "finder.rkt"
         "../drawing/layout.rkt"
         "../file-tree/kinds.rkt")

(define-values (around-rows footer-height icon-size name-left gap) (values 6 30 15 (+ margin 24) 16))

(define (place-height type) (+ ((type-line-height type) 'ui) 11))

(define (places-extent type count height)
  (values (max 0 (- height 1 footer-height))
          (+ (* count (place-height type)) (* 2 around-rows))))

(define (offset-to-show type index viewport scroll)
  (define height (place-height type))
  (max (min scroll (* index height)) (- (+ (* (add1 index) height) (* 2 around-rows)) viewport)))

(define (places-view type width height #:found found #:selected selected #:message message #:status status
                     #:hovered hovered #:scroll scroll)
  (define-values (viewport content) (places-extent type (length found) height))
  (define each (place-height type))
  (define above (min (length found) (max 0 (exact-floor (/ (- scroll around-rows) each)))))
  (define below (min (length found) (+ above 2 (exact-ceiling (/ viewport each)))))
  (define footer-top (- height footer-height))
  (append
   (list
    (separator 0 width)
    (clip 0 1 width viewport
          (append*
           (for/list ([shown (in-list (take (drop found above) (- below above)))] [index (in-naturals above)])
             (define top (+ 1 around-rows (- scroll) (* index each)))
             (define background
               (cond [(equal? index selected) 'selected] [(equal? shown hovered) 'hovered] [else #f]))
             (append (if background (list (fill 4 top (- width 8) each 4 background)) '())
                     (place-items type shown (+ top (/ each 2)) width)
                     (list (target 0 top width each shown)))))))
   (if message
       (wrapped-words type message margin (* viewport 2/5) (- width (* 2 margin)) 'ui 'dim)
       '())
   (list (separator footer-top width)
         (words margin (+ footer-top (/ footer-height 2))
                (shorten type 'small status (- width (* 2 margin)) 'end) 'small 'dim))
   (scrollbar width 1 viewport content scroll 'thumb hovered)))

(define (place-items type shown middle width)
  (define room (- width name-left margin))
  (define measure (type-measure type))
  (define name (shorten type 'ui (place-name shown) room 'end))
  (define file-room (- room (measure 'ui name) gap))
  (define file (if (> file-room 60) (shorten type 'small (place-file shown) file-room 'start) ""))
  (list (if (place-span shown)
            (words (+ margin 3) middle "λ" 'ui 'dim)
            (icon margin middle icon-size (kind-of-file (place-name shown))))
        (words name-left middle name 'ui 'text)
        (words (- width margin (measure 'small file)) middle file 'small 'dim)))

(module+ test
  (require racket/match
           rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 17)))
  (define found
    (for/list ([index 1000])
      (place (format "name-~a" index) "folder/file.rkt" (string->path "/folder/file.rkt") #f #f)))
  (define-values (viewport content) (places-extent fixed 1000 400))
  (define (view scroll #:width [width 400] #:found [found found])
    (places-view fixed width 400 #:found found #:selected 3 #:message #f #:status "" #:hovered #f #:scroll scroll))
  (define (rows items)
    (filter target? (append-map clip-items (filter clip? items))))

  (test-case "only visible places are laid out, the selected one can be brought into view"
    (for ([scroll (list -0.0 5.0 500 (- content viewport))])
      (check-true (<= (length (rows (view scroll))) (+ 2 (ceiling (/ viewport (place-height fixed)))))))
    (define shown
      (findf (λ (t) (equal? (target-value t) (last found)))
             (rows (view (offset-to-show fixed 999 viewport 0)))))
    (check-true (<= (+ (target-y shown) (place-height fixed)) viewport)))

  (test-case "few places need no scrollbar"
    (check-true (andmap struct? (view 0 #:found (take found 3))))
    (check-false (memq 'thumb (filter-map (λ (item) (and (target? item) (target-value item))) (view 0 #:found '())))))

  (test-case "a long name never runs into its file"
    (define long (place (make-string 80 #\n) (make-string 80 #\f) (string->path "/f") "" '(0 1)))
    (for ([width '(120 300 700 1400)])
      (match-define (list _ name file)
        (filter words? (append-map clip-items (filter clip? (view 0 #:width width #:found (list long))))))
      (check-true (<= (+ (words-x name) (* 7 (string-length (words-text name)))) (words-x file))))))
