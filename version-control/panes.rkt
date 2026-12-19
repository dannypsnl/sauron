#lang racket/base

(provide changes-pane%
         footer-pane%
         page-pane%)

(require racket/class
         racket/match
         sauron/version-control/model
         sauron/version-control/repository
         sauron/version-control/layout
         sauron/version-control/changes-view
         sauron/version-control/page-view)

(define settling-time 30)

(define pane%
  (class object%
    (init-field model redraw)
    (super-new)

    (field [type #f] [width 0] [height 0] [hovered #f] [pressed #f] [scroll 0] [shown-scroll 0])
    (define thumb-grab #f)
    (define last-frame-time #f)

    (abstract view viewport+content)
    (define/public (activate! value) (void))
    (define/public (drag! value x) (void))

    (define/public (items new-type new-width new-height now)
      (set!-values (type width height) (values new-type new-width new-height))
      (scroll-to! scroll)
      (settle! now)
      (cons (fill 0 0 width height 0 'background) (view)))

    (define/private (furthest)
      (define-values (viewport content) (viewport+content))
      (max 0 (- content viewport)))

    (define/public (scroll-to! offset #:at-once? [at-once? #f])
      (set! scroll (max 0 (min offset (furthest))))
      (set! shown-scroll (if at-once? scroll (min shown-scroll (furthest)))))

    (define/public (scroll-by! _distance-x distance-y)
      (when type
        (scroll-to! (+ scroll distance-y))
        (redraw)))

    (define/public (settling?) (not (= scroll shown-scroll)))

    (define/private (settle! now)
      (define elapsed (if last-frame-time (min 100 (- now last-frame-time)) 16))
      (define distance (* (- scroll shown-scroll) (exp (- (/ elapsed settling-time)))))
      (set! shown-scroll (if (< (abs distance) 0.5) scroll (- scroll distance)))
      (set! last-frame-time (and (settling?) now)))

    (define/private (value-at x y)
      (and type (target-at (view) x y)))

    (define/public (point! x y)
      (cond
        [thumb-grab
         (match-define (cons grabbed-y grabbed-scroll) thumb-grab)
         (define-values (viewport content) (viewport+content))
         (scroll-to! (+ grabbed-scroll (* (- y grabbed-y) (scrollbar-step viewport content))) #:at-once? #t)
         (redraw)]
        [pressed (drag! pressed x)]
        [else (hover! (value-at x y))]))

    (define/public (leave!)
      (unless pressed (hover! #f)))

    (define/private (hover! value)
      (unless (equal? value hovered)
        (set! hovered value)
        (redraw)))

    (define/public (press! x y)
      (set! pressed (value-at x y))
      (when (eq? pressed 'thumb)
        (set! thumb-grab (cons y shown-scroll))))

    (define/public (release! x y)
      (when (and pressed (equal? pressed (value-at x y)))
        (activate! pressed))
      (set! pressed #f)
      (set! thumb-grab #f)
      (hover! (value-at x y)))))

(define changes-pane%
  (class pane%
    (inherit-field model redraw type width height hovered pressed scroll shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define/override (viewport+content)
      (changes-extent type (send model changes) height))

    (define/override (view)
      (define repository (send model get-repository))
      (define activity (send model get-activity))
      (define failure (send model get-failure))
      (changes-view type width height
                    #:branch (and repository (repository-branch repository))
                    #:changes (send model changes)
                    #:staged (send model staged-in-bulk)
                    #:selected (and (eq? (send model get-shown) 'diff) (send model get-selected))
                    #:shown (send model get-shown)
                    #:status (cond [activity (cons 'working activity)] [failure (cons 'failed failure)] [else #f])
                    #:hovered hovered
                    #:scroll (round shown-scroll)))

    (define/public (move! steps)
      (send model move! steps)
      (define selected (send model get-selected))
      (when (and type selected)
        (scroll-to! (offset-to-show type (send model changes) selected height scroll)))
      (redraw))

    (define/override (press! x y)
      (super press! x y)
      (when (row? pressed)
        (send model select! (row-change pressed))))

    (define/override (activate! value)
      (match value
        ['all (send model toggle-all!)]
        [(tick changed) (send model toggle! changed)]
        [(or 'outgoing 'incoming) (send model show-commits! value)]
        ['failure (send model show-failure!)]
        [_ (void)]))

    (define/public (change-at x y)
      (match (and type (target-at (view) x y))
        [(or (row changed) (tick changed)) changed]
        [_ #f]))))

(define footer-pane%
  (class pane%
    (init-field get-message commit)
    (inherit-field model type width hovered)
    (super-new)

    (define/override (viewport+content) (values 0 0))

    (define/override (view)
      (footer-view type width
                   #:any? (pair? (send model changes))
                   #:staged-count (send model staged-count)
                   #:committable? (send model can-commit? (get-message))
                   #:hovered hovered))

    (define/override (activate! value)
      (case value
        [(commit) (commit)]
        [(discard-all) (send model ask-discard-all!)]))))

(define page-pane%
  (class pane%
    (init-field resize)
    (inherit-field model redraw type width height hovered shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define scroll-x 0)
    (define shown-key #f)

    (define/private (extent)
      (page-extent type (page-rows (send model current-page)) width height))
    (define/override (viewport+content)
      (define-values (viewport content _) (extent))
      (values viewport content))

    (define/override (items new-type new-width new-height now)
      (define key (page-key (send model current-page)))
      (unless (equal? key shown-key)
        (set! shown-key key)
        (set! scroll-x 0)
        (set!-values (type width height) (values new-type new-width new-height))
        (scroll-to! 0 #:at-once? #t))
      (super items new-type new-width new-height now))

    (define/override (view)
      (page-view type width height (send model current-page)
                 #:hovered hovered #:scroll (round shown-scroll) #:scroll-x scroll-x))

    (define/override (scroll-by! distance-x distance-y)
      (when type
        (define-values (_viewport _content furthest-x) (extent))
        (set! scroll-x (max 0 (min (+ scroll-x distance-x) furthest-x))))
      (super scroll-by! distance-x distance-y))

    (define/override (drag! value x)
      (when (eq? value 'divider) (resize x)))

    (define/override (activate! value)
      (when (eq? value 'go-ahead) (send model go-ahead!)))))

(module+ test
  (require rackunit
           racket/async-channel
           racket/file
           racket/list
           racket/string
           sauron/version-control/parse-git
           "test-repository.rkt")

  (define fixed (type (λ (font text) (* 7 (string-length text))) (λ (font) 17)))
  (define now 0)
  (define (draw! pane [width 300] [height 300])
    (set! now (+ now 16))
    (send pane items fixed width height now))

  (define posted (make-async-channel))
  (define (open-model)
    (define model (new model% [post (λ (thunk) (async-channel-put posted thunk))] [on-change void]))
    (send model refresh!)
    (settle! model)
    model)
  (define (settle! model)
    (unless (send model idle?)
      ((or (sync/timeout 20 posted) (error 'settle! "git did not answer")))
      (settle! model)))

  (define (find-target items wanted?)
    (for/or ([item items])
      (cond
        [(clip? item) (find-target (clip-items item) wanted?)]
        [(and (target? item) (wanted? (target-value item))) item]
        [else #f])))
  (define (point-of pane wanted?)
    (define found (or (find-target (draw! pane) wanted?) (error 'point-of "not on the screen")))
    (values (+ (target-x found) (/ (target-width found) 2)) (+ (target-y found) (/ (target-height found) 2))))
  (define (click! pane wanted)
    (define-values (x y) (point-of pane (if (procedure? wanted) wanted (λ (value) (equal? value wanted)))))
    (send pane point! x y)
    (send pane press! x y)
    (send pane release! x y))
  (define ((tick-of name) value)
    (and (tick? value) (equal? (change-filename (tick-change value)) name)))
  (define ((row-of name) value)
    (and (row? value) (equal? (change-filename (row-change value)) name)))
  (define (staged-files) (string-split (git "diff" "--cached" "--name-only") "\n"))

  (define (call-with-files names use)
    (call-with-repository
     (λ ()
       (for ([name names]) (display-to-file "line\n" name))
       (define model (open-model))
       (use model (new changes-pane% [model model] [redraw void])))))

  (test-case "clicking checkboxes stages, clicking a row selects"
    (call-with-files '("a" "b" "c")
      (λ (model pane)
        (click! pane (tick-of "b"))
        (settle! model)
        (check-equal? (staged-files) '("b"))
        (check-equal? (change-filename (send model get-selected)) "a")
        (click! pane (row-of "c"))
        (check-equal? (change-filename (send model get-selected)) "c")
        (click! pane 'all)
        (settle! model)
        (check-equal? (staged-files) '("a" "b" "c")))))

  (test-case "all of a pane is painted over"
    (call-with-files '("a")
      (λ (model pane)
        (check-equal? (first (draw! pane 300 200)) (fill 0 0 300 200 0 'background)))))

  (test-case "releasing elsewhere cancels a click"
    (call-with-files '("a" "b")
      (λ (model pane)
        (define-values (x y) (point-of pane (tick-of "a")))
        (send pane press! x y)
        (send pane release! x (+ y 24))
        (check-equal? (send model staged-count) 0))))

  (test-case "pointing at something is shown, only changes are drawn again"
    (call-with-files '("a" "b")
      (λ (model _pane)
        (define redrawn 0)
        (define pane (new changes-pane% [model model] [redraw (λ () (set! redrawn (add1 redrawn)))]))
        (define-values (x y) (point-of pane (row-of "a")))
        (send pane point! x y)
        (send pane point! (add1 x) y)
        (check-equal? redrawn 1)
        (send pane leave!)
        (check-equal? redrawn 2))))

  (test-case "moving through the list keeps the selected row visible"
    (call-with-files (for/list ([i 40]) (format "file-~a" (+ 10 i)))
      (λ (model pane)
        (draw! pane)
        (for ([_ 30]) (send pane move! 1))
        (for ([_ 100]) (draw! pane))
        (check-false (send pane settling?))
        (check-not-false (find-target (draw! pane) (row-of "file-40")))
        (check-false (find-target (draw! pane) (row-of "file-10")))
        (for ([_ 100]) (send pane move! -1))
        (for ([_ 100]) (draw! pane))
        (check-not-false (find-target (draw! pane) (row-of "file-10"))))))

  (test-case "scrolling glides to its end and stops at the end of the list"
    (call-with-files (for/list ([i 40]) (format "file-~a" (+ 10 i)))
      (λ (model pane)
        (draw! pane)
        (send pane scroll-by! 0 100)
        (define offsets (for/list ([_ 30]) (draw! pane) (get-field shown-scroll pane)))
        (check-true (apply < (take offsets 5)))
        (check-equal? (last offsets) 100)
        (check-false (send pane settling?))
        (send pane scroll-by! 0 100000)
        (for ([_ 100]) (draw! pane))
        (check-not-false (find-target (draw! pane) (row-of "file-49")))
        (send pane scroll-by! 0 -100000)
        (for ([_ 100]) (draw! pane))
        (check-equal? (get-field shown-scroll pane) 0))))

  (test-case "events that come before the first drawing are ignored"
    (call-with-files '("a")
      (λ (model pane)
        (for ([unseen (list pane (new page-pane% [model model] [redraw void] [resize void]))])
          (send unseen scroll-by! 10 10)
          (send unseen press! 10 50)
          (send unseen point! 10 50)
          (send unseen release! 10 50)
          (check-equal? (get-field scroll unseen) 0)))))

  (test-case "rows stay on whole pixels while the list glides"
    (call-with-files (for/list ([i 40]) (format "file-~a" (+ 10 i)))
      (λ (model pane)
        (draw! pane)
        (send pane scroll-by! 0 100)
        (for ([_ 5])
          (define top (target-y (find-target (draw! pane) (row-of "file-20"))))
          (check-= top (round top) 0)))))

  (test-case "dragging the scrollbar to its end shows the last row"
    (call-with-files (for/list ([i 40]) (format "file-~a" (+ 10 i)))
      (λ (model pane)
        (define-values (x y) (point-of pane (λ (value) (eq? value 'thumb))))
        (send pane press! x y)
        (send pane point! x (+ y 1000))
        (send pane release! x (+ y 1000))
        (check-not-false (find-target (draw! pane) (row-of "file-49"))))))

  (test-case "the footer commits only when there is something to commit"
    (call-with-files '("a")
      (λ (model _pane)
        (define committed 0)
        (define footer
          (new footer-pane% [model model] [redraw void]
               [get-message (λ () "message")] [commit (λ () (set! committed (add1 committed)))]))
        (check-exn #rx"not on the screen" (λ () (click! footer 'commit)))
        (git "add" "a")
        (send model refresh!)
        (settle! model)
        (click! footer 'commit)
        (check-equal? committed 1)
        (check-equal? (dialogs-during (λ () (click! footer 'discard-all) (settle! model)) #:answer 2)
                      (list (dialog "Discard All Changes"
                                    "1 file will be reverted or deleted. This cannot be undone.\n\na"
                                    '("Discard All" "Cancel" #f) '(default=2 caution)))))))

  (test-case "another page starts at the top, the same page keeps its place"
    (call-with-repository
     (λ ()
       (for ([name '("a" "b")])
         (display-lines-to-file (for/list ([i 100]) (make-string 200 #\x)) name))
       (define model (open-model))
       (define page (new page-pane% [model model] [redraw void] [resize void]))
       (define (texts-left) (for/first ([item (draw! page)] #:when (clip? item))
                              (words-x (first (clip-items (last (clip-items item)))))))
       (define start (texts-left))
       (send page scroll-by! 50 200)
       (for ([_ 100]) (draw! page))
       (send model refresh!)
       (settle! model)
       (draw! page)
       (check-equal? (get-field shown-scroll page) 200)
       (check-equal? (- start (texts-left)) 50)
       (send model move! 1)
       (settle! model)
       (draw! page)
       (check-equal? (get-field shown-scroll page) 0)
       (check-equal? (texts-left) start))))

  (test-case "the divider is dragged, going ahead needs a click on the button"
    (call-with-clone #:ahead '("a")
      (λ ()
        (define model (open-model))
        (define resized '())
        (define pane (new changes-pane% [model model] [redraw void]))
        (define page (new page-pane% [model model] [redraw void] [resize (λ (x) (set! resized (cons x resized)))]))
        (click! pane 'outgoing)
        (settle! model)
        (send page items fixed 300 300 0)
        (send page press! 2 150)
        (send page point! -40 150)
        (send page release! -40 150)
        (check-equal? resized '(-40))
        (check-equal? (length (branch-outgoing (repository-branch (send model get-repository)))) 1)
        (click! page 'go-ahead)
        (settle! model)
        (check-equal? (branch-outgoing (repository-branch (send model get-repository))) '())))))
