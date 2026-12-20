#lang racket/base

(provide branch-view)

(require racket/list
         racket/match
         "../drawing/layout.rkt"
         "repository.rkt")

(define branch-icon-size 15)
(define arrow-room 14)

(define (branch-view type width #:branch branch #:shown shown #:status status #:hovered hovered)
  (define middle (/ header-height 2))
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
   (list (fill 0 0 width header-height 0 'header)
         (separator 0 width)
         (separator header-height width))
   (if (eq? hovered 'branch)
       (list (fill 4 5 (+ (- name-right 4) arrow-room) (- header-height 10) 4 'hovered))
       '())
   (list (tipped 0 0 (+ name-right arrow-room) header-height (tip "Switch to another branch, or create one" #f))
         (target 0 0 (+ name-right arrow-room) header-height 'branch)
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

(module+ test
  (require rackunit)

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) (if (eq? font 'small) 14 17))))
  (define tracked (branch "develop" #f #t "origin/develop" "origin/develop" (list (commit "a" "b" "c")) '()))

  (define (buttons #:branch [branch tracked] #:status [status #f])
    (define items (branch-view fixed 300 #:branch branch #:shown 'diff #:status status #:hovered #f))
    (for/list ([item (in-list items)]
               #:when (and (tipped? item) (positive? (tipped-x item))))
      (define label
        (for/first ([inner (in-list items)]
                    #:when (and (words? inner) (<= (tipped-x item) (words-x inner) (+ (tipped-x item) (tipped-width item)))))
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
