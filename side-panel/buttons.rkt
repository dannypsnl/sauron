#lang racket/gui

(provide add-side-panel-buttons!)

(require "../drawing/small-button.rkt")

(define (box left top right bottom)
  (list (cons left top) (cons right top) (cons right bottom) (cons left bottom) (cons left top)))
(define (circle x y radius)
  (for/list ([step (in-range 17)])
    (define angle (* step (/ pi 8)))
    (cons (+ x (* radius (cos angle))) (+ y (* radius (sin angle))))))

(define tree-lines
  (list '((7 . 5) (7 . 17) (12 . 17)) '((7 . 9) (12 . 9)) (box 12 7 18 11) (box 12 15 18 19)))
(define branch-lines
  (list '((8 . 5) (8 . 14.5)) (circle 8 17 2.3) (circle 16 7.5 2.3) '((16 . 10) (15.5 . 11.7) (14 . 12.6) (8 . 13.5))))

(define (add-side-panel-buttons! bar #:key key #:get-shown get-shown #:toggle! toggle!)
  (define buttons
    (for/list ([page '(files changes)] [label '("Files" "Version Control")] [lines (list tree-lines branch-lines)])
      (new small-button% [parent bar] [label (λ () (if (eq? (get-shown) page) (format "Close ~a" label) label))]
           [key (λ () (and (eq? (get-shown) page) key))] [lines lines]
           [lit? (λ () (eq? (get-shown) page))] [act! (λ () (toggle! page))])))
  (send bar change-children (λ (children) (append buttons (remq* buttons children))))
  (λ () (for ([button (in-list buttons)]) (send button refresh))))

(module+ test
  (require rackunit)

  (define bar (new horizontal-panel% [parent (new frame% [label ""])]))
  (define language (new message% [parent bar] [label "language"]))
  (define toggled '())
  (void (add-side-panel-buttons! bar #:key "key" #:get-shown (λ () 'files) #:toggle! (λ (page) (set! toggled (cons page toggled)))))
  (match-define (list files changes last) (send bar get-children))

  (test-case "the buttons are left of everything else in the bar, each acts on its own page"
    (check-eq? last language)
    (for* ([button (list files changes)] [kind '(left-down left-up)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12])))
    (check-equal? toggled '(changes files))))
