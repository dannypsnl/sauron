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
         sauron/version-control/layout
         sauron/version-control/repository
         sauron/version-control/parse-git)

(struct row (change) #:transparent)
(struct tick (change) #:transparent)

(define footer-height 44)
(define checkbox-size 14)
(define name-left (+ margin checkbox-size 10))
(define letter-room 34)

(define letters
  (hasheq 'added "A" 'modified "M" 'deleted "D" 'renamed "R" 'conflict "U"))

(define (change-height type changed)
  (+ (row-height type)
     (if (change-renamed-from changed) ((type-line-height type) 'small) 0)))

(define (changes-extent type changes height)
  (values (max 0 (- height header-height (row-height type) 1))
          (for/sum ([changed (in-list changes)]) (change-height type changed))))

(define (offset-to-show type changes changed height scroll)
  (define-values (viewport _content) (changes-extent type changes height))
  (define top
    (for/sum ([above (in-list changes)] #:break (equal? above changed)) (change-height type above)))
  (max (min scroll top) (- (+ top (change-height type changed)) viewport)))

(define (changes-view type width height
                      #:branch branch #:changes changes #:staged staged #:selected selected
                      #:shown shown #:status status #:hovered hovered #:scroll scroll)
  (define list-top (+ header-height (row-height type)))
  (define-values (viewport content) (changes-extent type changes height))
  (append
   (if branch (branch-items type branch shown status hovered width) '())
   (list (separator (sub1 header-height) width)
         (separator (sub1 height) width))
   (if (null? changes) '() (bulk-items type (length changes) staged width))
   (list (clip 0 list-top width viewport
               (for/fold ([items '()] [top (- list-top scroll)] #:result items)
                         ([changed (in-list changes)])
                 (define bottom (+ top (change-height type changed)))
                 (values (if (and (> bottom list-top) (< top (+ list-top viewport)))
                             (append items (change-items type changed (equal? changed selected) hovered top width))
                             items)
                         bottom))))
   (scrollbar width list-top viewport content scroll 'thumb hovered)))

(define (branch-items type branch shown status hovered width)
  (define middle (/ header-height 2))
  (define (count-of commits) (if (= (length commits) most-commits) "1000+" (length commits)))
  (define controls
    (list (list 'outgoing
                (if (or (branch-destination branch) (branch-detached? branch) (not (branch-remote? branch)))
                    (format "↑~a" (count-of (branch-outgoing branch)))
                    "↑ Publish")
                (and (branch-remote? branch) (not (branch-detached? branch))
                     (or (not (branch-destination branch)) (pair? (branch-outgoing branch)))))
          (list 'incoming
                (format "↓~a" (count-of (branch-incoming branch)))
                (pair? (branch-incoming branch)))))
  (define (control-width control) (+ 14 ((type-measure type) 'ui (second control))))
  (define name
    (shorten type 'bold (branch-name branch)
             (max 60 (- width (* 2 margin) 10 (apply + (map control-width controls)))) 'end))
  (define controls-left (+ margin ((type-measure type) 'bold name) 10))
  (define-values (items right)
    (for/fold ([items '()] [left controls-left]) ([control (in-list controls)])
      (match-define (list value label promising?) control)
      (define control-right (+ left (control-width control)))
      (define background (cond [(equal? hovered value) 'hovered] [(eq? shown value) 'selected] [else 'header]))
      (values (list* (fill left (- middle 11) (- control-right left) 22 5 background)
                     (words (+ left 7) middle label 'ui (if promising? 'accent-text 'faint))
                     (target left 0 (- control-right left) header-height value)
                     items)
              control-right)))
  (append (list (fill 0 0 width header-height 0 'header)
                (words margin middle name 'bold 'text))
          items
          (status-items type status (+ right 10) middle width)))

(define (status-items type status left middle width)
  (match status
    [#f '()]
    [(cons kind text)
     (define shown (shorten type 'small text (- width left margin) 'end))
     (cons (words left middle shown 'small (if (eq? kind 'failed) 'danger 'dim))
           (if (eq? kind 'failed)
               (list (target left 0 (- width left) header-height 'failure))
               '()))]))

(define (bulk-items type count staged width)
  (define height (row-height type))
  (define middle (+ header-height (/ height 2)))
  (list (checkbox margin middle checkbox-size staged)
        (words name-left middle (if (= count 1) "1 file" (format "~a files" count)) 'ui 'dim)
        (target 0 header-height width height 'all)))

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

(define (footer-view type width #:any? any? #:staged-count staged-count #:committable? committable?
                     #:hovered hovered)
  (define middle (/ footer-height 2))
  (define label (if (zero? staged-count) "Commit" (format "Commit ~a" staged-count)))
  (define discard-label "Discard all…")
  (append (if any?
              (button type discard-label (+ ((type-measure type) 'ui discard-label) (* 2 margin)) middle 'discard-all
                      #:look 'plain #:hovered hovered)
              '())
          (button type label (- width margin) middle 'commit
                  #:look (if committable? 'primary 'disabled) #:hovered hovered)))

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) (if (eq? font 'small) 14 17))))
  (define tracked (branch "develop" #f #t "origin/develop" "origin/develop" (list (commit "a" "b" "c")) '()))
  (define changes
    (cons (change 'renamed 'part "new" "old")
          (for/list ([i 100]) (change 'modified 'none (format "file-~a" i) #f))))

  (define (view #:branch [branch tracked] #:changes [changes changes] #:scroll [scroll 0] #:status [status #f]
                #:hovered [hovered #f] #:selected [selected #f])
    (changes-view fixed 300 400 #:branch branch #:changes changes #:staged 'none #:selected selected
                  #:shown 'diff #:status status #:hovered hovered #:scroll scroll))
  (define (flatten-clips items)
    (append-map (λ (item) (if (clip? item) (flatten-clips (clip-items item)) (list item))) items))
  (define (texts items)
    (for/list ([item (flatten-clips items)] #:when (words? item)) (words-text item)))
  (define (color-of text items)
    (for/first ([item (flatten-clips items)] #:when (and (words? item) (equal? (words-text item) text)))
      (words-color item)))
  (define list-top (+ header-height (row-height fixed)))

  (test-case "only visible rows are laid out, wherever the list is scrolled"
    (define-values (viewport content) (changes-extent fixed changes 400))
    (for ([scroll (list 0 500 (- content viewport))])
      (define rows (filter (λ (item) (and (target? item) (row? (target-value item)))) (flatten-clips (view #:scroll scroll))))
      (check-true (<= (length rows) (add1 (ceiling (/ viewport (row-height fixed))))))
      (check-true (<= (target-y (first rows)) list-top))
      (check-true (>= (+ (target-y (last rows)) (target-height (last rows))) (sub1 400)))))

  (test-case "the checkbox and the rest of a row are told apart"
    (define second-row (+ list-top (change-height fixed (first changes)) 5))
    (check-equal? (target-at (view) 15 second-row) (tick (second changes)))
    (check-equal? (target-at (view) 100 second-row) (row (second changes)))
    (check-equal? (target-at (view) 100 (+ list-top 30)) (row (first changes)))
    (check-equal? (target-at (view) 15 (+ header-height 5)) 'all)
    (check-equal? (target-at (view #:scroll 60) 15 (+ header-height 5)) 'all))

  (test-case "a renamed file shows its old path"
    (check-not-false (member "← old" (texts (view)))))

  (test-case "the smallest scroll that shows a row"
    (define (offset index scroll) (offset-to-show fixed changes (list-ref changes index) 400 scroll))
    (check-equal? (offset 2 0) 0)
    (check-equal? (offset 0 500) 0)
    (define down (offset 50 0))
    (check-not-false (member "file-49" (texts (view #:scroll down))))
    (check-false (member "file-50" (texts (view #:scroll down))))
    (check-equal? (offset 45 down) down))

  (test-case "the counts of commits are controls, dimmed when there is nothing to do"
    (check-equal? (color-of "↑1" (view)) 'accent-text)
    (check-equal? (color-of "↓0" (view)) 'faint)
    (define new-branch (struct-copy branch tracked [destination #f] [outgoing '()]))
    (check-equal? (color-of "↑ Publish" (view #:branch new-branch)) 'accent-text)
    (check-equal? (color-of "↑0" (view #:branch (struct-copy branch new-branch [remote? #f]))) 'faint)
    (define values-in-header
      (remove-duplicates (filter symbol? (for/list ([x 300]) (target-at (view #:status '(failed . "Push failed")) x 10)))))
    (check-equal? values-in-header '(outgoing incoming failure))
    (check-equal? (count (λ (item) (and (fill? item) (eq? (fill-color item) 'hovered))) (view #:hovered 'incoming)) 1))

  (test-case "a long branch name leaves room for the controls"
    (define items (view #:branch (struct-copy branch tracked [name (make-string 200 #\x)])))
    (check-true (for/and ([item items] #:when (target? item))
                  (<= (+ (target-x item) (target-width item)) 300))))

  (test-case "commit can be pressed only when it would do something"
    (define (pressed #:committable? committable? #:any? any?)
      (define items (footer-view fixed 300 #:any? any? #:staged-count 2 #:committable? committable? #:hovered #f))
      (check-not-false (member "Commit 2" (texts items)))
      (remove-duplicates (filter values (for/list ([x 300]) (target-at items x 20)))))
    (check-equal? (pressed #:committable? #t #:any? #t) '(discard-all commit))
    (check-equal? (pressed #:committable? #f #:any? #f) '())))
