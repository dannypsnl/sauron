#lang racket/base

(provide branch-view)

(require racket/list
         racket/match
         "../drawing/layout.rkt"
         "repository.rkt")

(define branch-icon-size 15)
(define arrow-room 14)
(define arrow-padding 7)
(define arrow-height 24)

(define (branch-view type width #:branch branch #:shown shown #:status status #:hovered hovered)
  (define middle (/ header-height 2))
  (define-values (button-items button-left) (remote-items type branch shown status hovered (- width margin) middle))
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

(define (remote-items type branch shown status hovered right middle)
  (define-values (incoming outgoing destination)
    (values (branch-incoming branch) (branch-outgoing branch) (branch-destination branch)))
  (define reachable? (and (branch-remote? branch) (not (branch-detached? branch))))
  (define (look-at value) (if (eq? value shown) value hovered))
  (define (count-of commits) (if (= (length commits) most-commits) "1000+" (length commits)))
  (define (note text)
    (define left (- right ((type-measure type) 'small text)))
    (values (list (words left middle text 'small 'dim)) (- left 6)))
  (match status
    [(cons 'working text) (note text)]
    [(cons 'told text) #:when (and (null? incoming) (or (null? outgoing) (not reachable?))) (note text)]
    [_ #:when (not reachable?) (values '() right)]
    [_
     (define up
       (cond
         [(not destination) (arrow-items type "↑" right middle 'outgoing "Publish: create this branch on the remote" (look-at 'outgoing))]
         [(pair? outgoing)
          (arrow-items type (format "↑ ~a" (count-of outgoing)) right middle 'outgoing "Show the commits to push" (look-at 'outgoing))]
         [else (arrow-items type "↑" right middle #f "Nothing to push" #f)]))
     (define up-left (tipped-x (findf tipped? up)))
     (define down
       (if (pair? incoming)
           (arrow-items type (format "↓ ~a" (count-of incoming)) (- up-left 4) middle 'incoming "Show the commits to pull" (look-at 'incoming))
           (arrow-items type "↓" (- up-left 4) middle #f "Nothing to pull" #f)))
     (values (append down up) (- (tipped-x (findf tipped? down)) 6))]))

(define (arrow-items type label right middle value explanation hovered)
  (define width (+ ((type-measure type) 'ui label) (* 2 arrow-padding)))
  (define-values (left top) (values (- right width) (- middle (/ arrow-height 2))))
  (append (if value
              (list (fill left top width arrow-height 5 'border)
                    (fill (+ left 1) (+ top 1) (- width 2) (- arrow-height 2) 4 (if (eq? hovered value) 'hovered 'background))
                    (target left top width arrow-height value))
              '())
          (list (words (+ left arrow-padding) middle label 'ui (if value 'text 'faint))
                (tipped left top width arrow-height (tip explanation #f)))))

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

  (test-case "the arrows count the commits to pull and to push, without any they cannot be clicked"
    (check-equal? (buttons #:branch (with)) '(("↓" . #f) ("↑" . #f)))
    (check-equal? (buttons #:branch (with #:ahead 2)) '(("↓" . #f) ("↑ 2" . outgoing)))
    (check-equal? (buttons #:branch (with #:behind 1)) '(("↓ 1" . incoming) ("↑" . #f)))
    (check-equal? (buttons #:branch (with #:ahead 2 #:behind 1)) '(("↓ 1" . incoming) ("↑ 2" . outgoing))))

  (test-case "a branch that was never pushed can be published"
    (check-equal? (buttons #:branch (with #:destination #f)) '(("↓" . #f) ("↑" . outgoing))))

  (test-case "without a remote or a branch there are no arrows"
    (check-equal? (buttons #:branch (with #:remote? #f #:destination #f #:ahead 3)) '())
    (check-equal? (buttons #:branch (with #:detached? #t #:destination #f)) '()))

  (define (told branch status)
    (define items (branch-view fixed 300 #:branch branch #:shown 'diff #:status status #:hovered #f))
    (for/list ([item (in-list items)] #:when (and (words? item) (eq? (words-font item) 'small))) (words-text item)))

  (test-case "what is going on takes the place of the arrows, how it ended only while there is nothing to do"
    (check-equal? (buttons #:branch (with #:ahead 1) #:status '(working . "Pushing…")) '())
    (check-equal? (told (with #:ahead 1) '(working . "Pushing…")) '("Pushing…"))
    (check-equal? (told (with) '(told . "Pushed")) '("Pushed"))
    (check-equal? (buttons #:branch (with #:behind 1) #:status '(told . "Pushed")) '(("↓ 1" . incoming) ("↑" . #f))))

  (test-case "a failure is told next to the branch, the arrows stay"
    (check-equal? (buttons #:status '(failed . "Push failed")) '(("Push failed" . failure) ("↓" . #f) ("↑ 1" . outgoing)))))
