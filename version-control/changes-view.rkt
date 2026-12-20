#lang racket/base

(provide changes-view
         changes-extent
         offset-to-show
         footer-view
         footer-height
         (struct-out row)
         (struct-out tick))

(require racket/list
         racket/match
         "../drawing/layout.rkt"
         "parse-git.rkt"
         "shortcuts.rkt")

(struct row (change) #:transparent)
(struct tick (change) #:transparent)

(define footer-height 44)
(define checkbox-size 14)
(define name-left (+ margin checkbox-size 10))
(define letter-room 34)

(define initialize-label "Initialize")

(define letters
  (hasheq 'added "A" 'modified "M" 'deleted "D" 'renamed "R" 'conflict "U"))

(define (change-height type changed)
  (+ (row-height type)
     (if (change-renamed-from changed) ((type-line-height type) 'small) 0)))

(define (changes-extent type changes height)
  (values (max 0 (- height (row-height type)))
          (for/sum ([changed (in-list changes)]) (change-height type changed))))

(define (offset-to-show type changes changed height scroll)
  (define-values (viewport _content) (changes-extent type changes height))
  (define top
    (for/sum ([above (in-list changes)] #:break (equal? above changed)) (change-height type above)))
  (max (min scroll top) (- (+ top (change-height type changed)) viewport)))

(define (changes-view type width height
                      #:changes changes #:staged staged #:selected selected
                      #:hovered hovered #:scroll scroll
                      #:why-empty why-empty #:can-initialize? can-initialize?)
  (define list-top (row-height type))
  (define-values (viewport content) (changes-extent type changes height))
  (append
   (if (null? changes)
       (empty-items type (or why-empty "") can-initialize? hovered width (/ viewport 2))
       (bulk-items type (length changes) staged width))
   (list (clip 0 list-top width viewport
               (for/fold ([items '()] [top (- list-top scroll)] #:result items)
                         ([changed (in-list changes)])
                 (define bottom (+ top (change-height type changed)))
                 (values (if (and (> bottom list-top) (< top (+ list-top viewport)))
                             (append items (change-items type changed (equal? changed selected) hovered top width))
                             items)
                         bottom))))
   (scrollbar width list-top viewport content scroll 'thumb hovered)))

(define (empty-items type why can-initialize? hovered width top)
  (define lines (wrapped-words type why margin top (max 1 (- width (* 2 margin))) 'ui 'dim))
  (define below (+ top (* (length lines) ((type-line-height type) 'ui)) 26))
  (append
   lines
   (if can-initialize?
       (button type initialize-label (/ (+ width ((type-measure type) 'ui initialize-label) (* 2 margin)) 2) below 'initialize
               #:tip (tip "Create a git repository in the folder of this project" #f) #:look 'outlined #:hovered hovered)
       '())))

(define (bulk-items type count staged width)
  (define height (row-height type))
  (define middle (/ height 2))
  (list (checkbox margin middle checkbox-size staged)
        (words name-left middle (if (= count 1) "1 file" (format "~a files" count)) 'ui 'dim)
        (target 0 0 width height 'all)))

(define (change-items type changed selected? hovered top width)
  (match-define (change kind staged filename renamed-from) changed)
  (define height (change-height type changed))
  (define middle (+ top (/ (row-height type) 2)))
  (define hovered? (or (equal? hovered (row changed)) (equal? hovered (tick changed))))
  (define name-room (- width name-left letter-room))
  (append
   (cond
     [selected? (list (fill 4 top (- width 8) height 4 'selected))]
     [hovered? (list (fill 4 top (- width 8) height 4 'hovered))]
     [else '()])
   (list (checkbox margin middle checkbox-size staged))
   (path-words type filename name-left middle name-room 'ui)
   (list (words (- width letter-room -8) middle (hash-ref letters kind) 'letter kind))
   (if renamed-from
       (list (words name-left (+ top (row-height type) (/ ((type-line-height type) 'small) 2) -3)
                    (shorten type 'small (string-append "← " renamed-from) name-room 'start)
                    'small 'dim))
       '())
   (list (target 0 top width height (row changed))
         (target 0 top (- name-left 4) height (tick changed)))))

(define (footer-view type width #:any? any? #:committable? committable?
                     #:hovered hovered)
  (define middle (/ footer-height 2))
  (define discard-label "Discard all…")
  (append (if any?
              (button type discard-label (+ ((type-measure type) 'ui discard-label) (* 2 margin)) middle 'discard-all
                      #:tip (tip "Undo every change, after asking" #f) #:look 'plain #:hovered hovered)
              '())
          (button type "Commit" (- width margin) middle 'commit
                  #:tip (tip (if committable? "Commit the staged files" "Needs staged files and a message") commit-key)
                  #:look (if committable? 'primary 'disabled) #:hovered hovered)))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) (if (eq? font 'small) 14 17))))
  (define changes
    (cons (change 'renamed 'part "new" "old")
          (for/list ([i 100]) (change 'modified 'none (format "file-~a" i) #f))))

  (define (view #:scroll scroll)
    (changes-view fixed 300 400 #:changes changes #:staged 'none #:selected #f #:hovered #f #:scroll scroll
                  #:why-empty #f #:can-initialize? #f))
  (define (flatten-clips items)
    (append-map (λ (item) (if (clip? item) (flatten-clips (clip-items item)) (list item))) items))
  (define list-top (row-height fixed))

  (test-case "only visible rows are laid out, wherever the list is scrolled"
    (define-values (viewport content) (changes-extent fixed changes 400))
    (for ([scroll (list 0 500 (- content viewport))])
      (define rows (filter (λ (item) (and (target? item) (row? (target-value item)))) (flatten-clips (view #:scroll scroll))))
      (check-true (<= (length rows) (add1 (ceiling (/ viewport (row-height fixed))))))
      (check-true (<= (target-y (first rows)) list-top))
      (check-true (>= (+ (target-y (last rows)) (target-height (last rows))) 400)))))
