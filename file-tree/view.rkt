#lang racket/base

(provide tree-view
         name-box
         name-height
         tree-extent
         offset-to-show)

(require racket/list
         racket/math
         racket/path
         "entries.rkt"
         "model.rkt"
         "../drawing/layout.rkt")

(define-values (around-rows edge indent icon-size name-gap) (values 4 10 18 15 7))
(define-values (name-height name-inset) (values 24 5))

(define (tree-row-height type) (+ ((type-line-height type) 'ui) 9))

(define (tree-extent type count height)
  (values (max 0 (- height 1))
          (+ (* count (tree-row-height type)) (* 2 around-rows))))

(define (offset-to-show type index viewport scroll)
  (define height (tree-row-height type))
  (define bottom (+ (* (add1 index) height) (* 2 around-rows)))
  (max (min scroll (* index height)) (- bottom viewport)))

(define (row-top type index scroll)
  (+ 1 around-rows (- scroll) (* index (tree-row-height type))))

(define (name-box type width index shown searching? scroll)
  (define left (- (+ (icon-left (if searching? 0 (row-depth shown))) icon-size name-gap) name-inset))
  (values left
          (+ (row-top type index scroll) (/ (- (tree-row-height type) name-height) 2))
          (max 60 (- width left edge))))

(define (tree-view type width height
                   #:rows rows #:selected selected #:searching? searching? #:activity activity
                   #:naming [naming #f] #:trouble [trouble #f]
                   #:message message #:hovered hovered #:scroll scroll)
  (define-values (viewport content) (tree-extent type (length rows) height))
  (define each (tree-row-height type))
  (define above (max 0 (exact-floor (/ (- scroll around-rows) each))))
  (define visible (take-at-most (drop rows (min above (length rows))) (+ 2 (exact-ceiling (/ viewport each)))))
  (append
   (list
    (separator 0 width)
    (clip 0 1 width viewport
          (append
           (append*
            (for/list ([shown (in-list visible)] [index (in-naturals above)])
              (define top (row-top type index scroll))
              (define middle (+ top (/ each 2)))
              (append
               (background-items shown (equal? index selected) hovered top width each)
               (if searching? '() (guide-items shown top each))
               (cond
                 [(equal? index naming)
                  (list (icon (icon-left (if searching? 0 (row-depth shown))) middle icon-size (kind-of shown)))]
                 [searching? (found-items type shown middle width)]
                 [else (row-items type shown middle width (and (zero? index) activity))])
               (list (target 0 top width each shown)))))
           (if naming
               (name-items type width naming (list-ref rows naming) searching? scroll trouble)
               '()))))
   (if message
       (append (wrapped-words type message edge (* viewport 1/4) (max 1 (- width (* 2 edge))) 'ui 'dim)
               (list (target 0 0 width height 'message)))
       '())
   (scrollbar width 1 viewport content scroll 'thumb hovered)))

(define (name-items type width index shown searching? scroll trouble)
  (define-values (left top box-width) (name-box type width index shown searching? scroll))
  (define (box top color)
    (list (fill left top box-width name-height 4 color)
          (fill (+ left 1) (+ top 1) (- box-width 2) (- name-height 2) 3 'background)))
  (append (box top (if trouble 'danger 'accent))
          (if trouble
              (let ([below (+ top name-height 2)])
                (append (box below 'border)
                        (list (words (+ left name-inset) (+ below (/ name-height 2))
                                     (shorten type 'small trouble (- box-width (* 2 name-inset)) 'end)
                                     'small 'danger))))
              '())))

(define (background-items shown selected? hovered top width height)
  (define color (cond [selected? 'selected] [(equal? shown hovered) 'hovered] [else #f]))
  (if color (list (fill 4 top (- width 8) height 4 color)) '()))

(define (icon-left depth) (+ edge (* indent depth)))

(define (guide-items shown top height)
  (for/list ([depth (in-range (row-depth shown))])
    (fill (+ (icon-left depth) (quotient icon-size 2)) top 1 height 0 'border)))

(define (row-items type shown middle width activity)
  (define found (row-entry shown))
  (define left (icon-left (row-depth shown)))
  (define name-left (+ left icon-size name-gap))
  (define activity-left (- width edge (if activity ((type-measure type) 'small activity) 0)))
  (list* (icon left middle icon-size (kind-of shown))
         (words name-left middle
                (shorten type 'ui (entry-name found) (- activity-left name-left) 'end)
                'ui (if (entry-ignored? found) 'faint 'text))
         (if activity (list (words activity-left middle activity 'small 'dim)) '())))

(define (found-items type shown middle width)
  (define name-left (+ edge icon-size name-gap))
  (cons (icon edge middle icon-size (kind-of shown))
        (path-words type (entry-name (row-entry shown)) name-left middle (- width name-left edge) 'ui)))

(define (kind-of shown)
  (define path (entry-path (row-entry shown)))
  (define name (path->string (file-name-from-path path)))
  (cond
    [(draft? (row-entry shown)) (if (entry-folder? (row-entry shown)) 'folder 'document)]
    [(row-open? shown) 'open-folder]
    [(entry-folder? (row-entry shown)) 'folder]
    [(regexp-match? #rx"^[.]git" name) 'git]
    [(regexp-match? #px"(?i:[.](rkt[ld]?|scrbl|ss|scm|rhm|js|ts|jsx|tsx|css|html|json|py|rb|rs|go|c|h|cc|cpp|hpp|java|sh|lean))$" name) 'code]
    [(regexp-match? #px"(?i:[.](md|markdown))$" name) 'book]
    [(regexp-match? #px"(?i:[.](txt|log|org|tex))$" name) 'text]
    [else 'document]))

(define (take-at-most items most)
  (if (> (length items) most) (take items most) items))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 17)))
  (define (file name #:depth [depth 0]) (row (entry (string->path name) name #f #f) depth #f))
  (define rows (for/list ([index 1000]) (file (format "file-~a" index))))
  (define-values (viewport content) (tree-extent fixed 1000 400.0))
  (define (view scroll #:rows [rows rows] #:naming [naming #f] #:trouble [trouble #f])
    (tree-view fixed 200 400 #:rows rows #:selected 3 #:searching? #f #:activity #f
               #:naming naming #:trouble trouble
               #:message #f #:hovered #f #:scroll scroll))
  (define (row-targets items)
    (filter (λ (item) (and (target? item) (row? (target-value item))))
            (append-map clip-items (filter clip? items))))

  (test-case "only visible rows are laid out, wherever the tree is scrolled"
    (for ([scroll (list -0.0 5.0 500 (- content viewport))])
      (define targets (row-targets (view scroll)))
      (check-true (<= (length targets) (+ 2 (ceiling (/ viewport (tree-row-height fixed))))))
      (check-true (<= (target-y (first targets)) (+ 1 around-rows)))
      (check-true (>= (+ (target-y (last targets)) (tree-row-height fixed)) (- 400 around-rows)))))

  (test-case "the row under the mouse is the one that is drawn there"
    (define scroll (offset-to-show fixed 500 viewport 0))
    (define shown (findf (λ (t) (equal? (target-value t) (list-ref rows 500))) (row-targets (view scroll))))
    (check-equal? (target-at (view scroll) 50 (+ 1 (target-y shown))) (list-ref rows 500))
    (check-true (<= (+ (target-y shown) (tree-row-height fixed)) 400)))

  (test-case "the name that is typed takes the place of the old one, why it cannot be used is told below"
    (define (texts items)
      (for/list ([item (append-map clip-items (filter clip? items))] #:when (words? item)) (words-text item)))
    (check-not-false (member "file-2" (texts (view 0))))
    (check-false (member "file-2" (texts (view 0 #:naming 2))))
    (check-equal? (last (texts (view 0 #:naming 2 #:trouble "Taken"))) "Taken"))

  (test-case "each kind of file has its icon"
    (check-equal? (for/list ([name '("a.rkt" "a.SCRBL" "README.md" "notes.txt" ".gitignore" "LICENSE")]) (kind-of (file name)))
                  '(code code book text git document))
    (define folder (entry (string->path "lib.rkt") "lib.rkt" #t #f))
    (check-equal? (list (kind-of (row folder 0 #f)) (kind-of (row folder 0 #t))) '(folder open-folder))))
