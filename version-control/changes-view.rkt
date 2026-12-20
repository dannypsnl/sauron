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
         "repository.rkt"
         "parse-git.rkt"
         "shortcuts.rkt")

(struct row (change) #:transparent)
(struct tick (change) #:transparent)

(define footer-height 44)
(define checkbox-size 14)
(define branch-icon-size 15)
(define arrow-room 14)
(define name-left (+ margin checkbox-size 10))
(define letter-room 34)

(define initialize-label "Initialize")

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
                      #:shown shown #:status status #:hovered hovered #:scroll scroll
                      #:why-empty why-empty #:can-initialize? can-initialize?)
  (define list-top (row-height type))
  (define-values (viewport content) (changes-extent type changes height))
  (append
   (if branch (branch-items type branch shown status hovered width (- height header-height 1)) '())
   (list (separator (sub1 height) width))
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

(define (branch-items type branch shown status hovered width top)
  (define middle (+ top (/ header-height 2)))
  (define button-items
    (match (remote-button branch status)
      [(list value label look explanation)
       (button type label (- width margin) middle value #:tip (tip explanation #f) #:look look
               #:hovered (if (eq? value shown) value hovered))]
      [#f '()]))
  (define button-left (if (null? button-items) (- width margin) (- (fill-x (first button-items)) 6)))
  (define name-left (+ margin branch-icon-size 6))
  (define room (max 0 (- button-left name-left 4 arrow-room)))
  (define failure (match status [(cons 'failed text) text] [_ #f]))
  (define name (shorten type 'bold (branch-name branch) (if failure (/ room 2) room) 'end))
  (define name-right (+ name-left ((type-measure type) 'bold name)))
  (append
   (list (fill 0 top width header-height 0 'header)
         (separator top width))
   (if (eq? hovered 'branch)
       (list (fill 4 (+ top 5) (+ (- name-right 4) arrow-room) (- header-height 10) 4 'hovered))
       '())
   (list (tipped 0 top (+ name-right arrow-room) header-height (tip "Switch to another branch, or create one" #f))
         (target 0 top (+ name-right arrow-room) header-height 'branch)
         (icon margin middle branch-icon-size 'git)
         (words name-left middle name 'bold 'text)
         (words (+ name-right 3) middle "▾" 'ui 'dim))
   (if failure
       (failure-items type failure (+ name-right arrow-room) button-left middle)
       '())
   button-items))

(define (remote-button branch status)
  (define (count-of commits) (if (= (length commits) most-commits) "1000+" (length commits)))
  (define reachable? (and (branch-remote? branch) (not (branch-detached? branch))))
  (match status
    [(cons 'working text) (list #f text 'disabled text)]
    [(cons 'told text) #:when (not reachable?) (list #f text 'disabled text)]
    [_ #:when (not reachable?) #f]
    [_ #:when (pair? (branch-incoming branch))
       (list 'incoming (format "Pull ~a" (count-of (branch-incoming branch))) 'outlined "Show the commits to pull")]
    [_ #:when (not (branch-destination branch))
       (list 'outgoing "Publish" 'outlined "Show the commits, and create the branch on the remote")]
    [_ #:when (pair? (branch-outgoing branch))
       (list 'outgoing (format "Push ~a" (count-of (branch-outgoing branch))) 'outlined "Show the commits to push")]
    [(cons 'told text) (list 'incoming text 'outlined "Look for new commits on the remote")]
    [_ (list 'incoming "Fetch" 'outlined "Look for new commits on the remote")]))

(define (failure-items type failure left right middle)
  (define room (max 0 (- right left)))
  (list (words left middle (shorten type 'small failure room 'end) 'small 'danger)
        (tipped left (- middle 11) room 22 (tip failure #f))
        (target left (- middle 11) room 22 'failure)))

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
  (define tracked (branch "develop" #f #t "origin/develop" "origin/develop" (list (commit "a" "b" "c")) '()))
  (define changes
    (cons (change 'renamed 'part "new" "old")
          (for/list ([i 100]) (change 'modified 'none (format "file-~a" i) #f))))

  (define (view #:branch [branch tracked] #:changes [changes changes] #:scroll [scroll 0] #:status [status #f]
                #:hovered [hovered #f] #:selected [selected #f])
    (changes-view fixed 300 400 #:branch branch #:changes changes #:staged 'none #:selected selected
                  #:shown 'diff #:status status #:hovered hovered #:scroll scroll
                  #:why-empty #f #:can-initialize? #f))
  (define (flatten-clips items)
    (append-map (λ (item) (if (clip? item) (flatten-clips (clip-items item)) (list item))) items))
  (define list-top (row-height fixed))
  (define branch-top (- 400 header-height 1))

  (test-case "only visible rows are laid out, wherever the list is scrolled"
    (define-values (viewport content) (changes-extent fixed changes 400))
    (for ([scroll (list 0 500 (- content viewport))])
      (define rows (filter (λ (item) (and (target? item) (row? (target-value item)))) (flatten-clips (view #:scroll scroll))))
      (check-true (<= (length rows) (add1 (ceiling (/ viewport (row-height fixed))))))
      (check-true (<= (target-y (first rows)) list-top))
      (check-true (>= (+ (target-y (last rows)) (target-height (last rows))) branch-top))))

  (define (buttons #:branch [branch tracked] #:status [status #f])
    (define items (view #:branch branch #:status status))
    (for/list ([item (in-list items)]
               #:when (and (tipped? item) (> (tipped-y item) branch-top) (positive? (tipped-x item))))
      (define label
        (for/first ([inner (in-list items)]
                    #:when (and (words? inner) (<= (tipped-x item) (words-x inner) (+ (tipped-x item) (tipped-width item)))
                                (> (words-middle inner) branch-top)))
          (words-text inner)))
      (cons label (target-at items (+ (tipped-x item) 3) (+ (tipped-y item) 3)))))
  (define (with #:ahead [ahead 0] #:behind [behind 0] #:destination [destination "origin/develop"]
                #:remote? [remote? #t] #:detached? [detached? #f])
    (define (commits count) (for/list ([i count]) (commit "a" "b" "c")))
    (branch "develop" detached? remote? destination destination (commits ahead) (commits behind)))

  (test-case "the button next to the branch is what can be done with the remote"
    (check-equal? (buttons #:branch (with)) '(("Fetch" . incoming)))
    (check-equal? (buttons #:branch (with #:ahead 2)) '(("Push 2" . outgoing)))
    (check-equal? (buttons #:branch (with #:behind 1)) '(("Pull 1" . incoming)))
    (check-equal? (buttons #:branch (with #:ahead 2 #:behind 1)) '(("Pull 1" . incoming)))
    (check-equal? (buttons #:branch (with #:destination #f)) '(("Publish" . outgoing))))

  (test-case "without a remote or a branch there is no button"
    (check-equal? (buttons #:branch (with #:remote? #f #:destination #f #:ahead 3)) '())
    (check-equal? (buttons #:branch (with #:detached? #t #:destination #f)) '()))

  (test-case "the button tells what is going on and how it ended, only then it can be clicked again"
    (check-equal? (buttons #:branch (with) #:status '(working . "Fetching…")) '(("Fetching…" . #f)))
    (check-equal? (buttons #:branch (with) #:status '(told . "Up to date")) '(("Up to date" . incoming))))

  (test-case "a failure is told next to the branch, the button stays"
    (check-equal? (buttons #:status '(failed . "Push failed")) '(("Push failed" . failure) ("Push 1" . outgoing)))))
