#lang racket/base

(provide tree-view
         tree-extent
         offset-to-show)

(require racket/list
         racket/math
         "entries.rkt"
         "model.rkt"
         "../drawing/layout.rkt"
         "../project/shortcuts.rkt")

(define-values (around-rows edge indent chevron-width) (values 6 10 14 14))

(define (tree-extent type count height)
  (values (max 0 (- height header-height))
          (+ (* count (row-height type)) (* 2 around-rows))))

(define (offset-to-show type index viewport scroll)
  (define height (row-height type))
  (define bottom (+ (* (add1 index) height) (* 2 around-rows)))
  (max (min scroll (* index height)) (- bottom viewport)))

(define (tree-view type width height
                   #:project project #:activity activity #:rows rows #:selected selected #:searching? searching?
                   #:message message #:hovered hovered #:scroll scroll)
  (define-values (viewport content) (tree-extent type (length rows) height))
  (define each (row-height type))
  (define above (max 0 (exact-floor (/ (- scroll around-rows) each))))
  (define visible (take-at-most (drop rows (min above (length rows))) (+ 2 (exact-ceiling (/ viewport each)))))
  (append
   (header-items type width project activity hovered)
   (list
    (clip 0 header-height width viewport
          (append*
           (for/list ([shown (in-list visible)] [index (in-naturals above)])
             (define top (+ header-height around-rows (- scroll) (* index each)))
             (append
              (background-items shown (equal? index selected) hovered top width each)
              (if searching?
                  (path-words type (entry-name (row-entry shown)) edge (+ top (/ each 2)) (- width (* 2 edge)) 'ui)
                  (row-items type shown (+ top (/ each 2)) width))
              (list (target 0 top width each shown)))))))
   (if message
       (wrapped-words type message edge (+ header-height (* viewport 1/4)) (max 1 (- width (* 2 edge))) 'ui 'dim)
       '())
   (scrollbar width header-height viewport content scroll 'thumb hovered)))

(define (header-items type width project activity hovered)
  (define middle (/ header-height 2))
  (define shown-activity (or activity ""))
  (define activity-left (- width edge ((type-measure type) 'small shown-activity)))
  (list (fill 0 0 width header-height 0 (if (eq? hovered 'project) 'hovered 'header))
        (separator (sub1 header-height) width)
        (words edge middle (shorten type 'bold (or project "No project") (- activity-left (* 2 edge)) 'end)
               'bold (if project 'text 'dim))
        (words activity-left middle shown-activity 'small 'dim)
        (tipped 0 0 width header-height (tip "Switch to another project" toggle-window-key))
        (target 0 0 width header-height 'project)))

(define (background-items shown selected? hovered top width height)
  (define color (cond [selected? 'selected] [(equal? shown hovered) 'hovered] [else #f]))
  (if color (list (fill 4 top (- width 8) height 4 color)) '()))

(define (row-items type shown middle width)
  (define left (+ edge (* indent (row-depth shown))))
  (define name-left (+ left chevron-width))
  (define folder? (entry-folder? (row-entry shown)))
  (append
   (if folder? (list (words left middle (if (row-open? shown) "▾" "▸") 'chevron 'dim)) '())
   (list (words name-left middle
                (shorten type 'ui (entry-name (row-entry shown)) (- width name-left edge) 'end)
                'ui 'text))))

(define (take-at-most items most)
  (if (> (length items) most) (take items most) items))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 17)))
  (define rows
    (for/list ([index 1000]) (row (entry (format "/p/~a" index) (format "file-~a" index) #f) 0 #f)))
  (define-values (viewport content) (tree-extent fixed 1000 400.0))
  (define (view scroll)
    (tree-view fixed 200 400 #:project "p" #:activity #f #:rows rows #:selected 3 #:searching? #f
               #:message #f #:hovered #f #:scroll scroll))
  (define (row-targets items)
    (filter (λ (item) (and (target? item) (row? (target-value item))))
            (append-map clip-items (filter clip? items))))

  (test-case "only visible rows are laid out, wherever the tree is scrolled"
    (for ([scroll (list -0.0 5.0 500 (- content viewport))])
      (define targets (row-targets (view scroll)))
      (check-true (<= (length targets) (+ 2 (ceiling (/ viewport (row-height fixed))))))
      (check-true (<= (target-y (first targets)) (+ header-height around-rows)))
      (check-true (>= (+ (target-y (last targets)) (row-height fixed)) (- 400 around-rows)))))

  (test-case "the row under the mouse is the one that is drawn there"
    (define scroll (offset-to-show fixed 500 viewport 0))
    (define shown (findf (λ (t) (equal? (target-value t) (list-ref rows 500))) (row-targets (view scroll))))
    (check-equal? (target-at (view scroll) 50 (+ 1 (target-y shown))) (list-ref rows 500))
    (check-true (<= (+ (target-y shown) (row-height fixed)) 400))))
