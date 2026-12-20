#lang racket/base

(provide changes-pane%
         branch-pane%
         choices-pane%
         footer-pane%
         page-pane%)

(require racket/class
         racket/match
         "model.rkt"
         "repository.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "branch-choices.rkt"
         "branch-view.rkt"
         "changes-view.rkt"
         "page-view.rkt")

(define changes-pane%
  (class pane%
    (init-field model [page-shown? (λ () #t)])
    (inherit-field redraw type width height hovered pressed scroll shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define/override (viewport+content)
      (changes-extent type (send model changes) height))

    (define/override (view)
      (changes-view type width height
                    #:changes (send model changes)
                    #:staged (send model staged-in-bulk)
                    #:selected (and (page-shown?) (eq? (send model get-shown) 'diff) (send model get-selected))
                    #:hovered hovered
                    #:scroll (round shown-scroll)
                    #:why-empty (send model why-empty)
                    #:can-initialize? (send model can-initialize?)))

    (define/public (move! steps)
      (send model move! (if (page-shown?) steps 0))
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
        ['initialize (send model initialize!)]
        [_ (void)]))

    (define/public (change-at x y)
      (match (and type (target-at (view) x y))
        [(or (row changed) (tick changed)) changed]
        [_ #f]))))

(define branch-pane%
  (class pane%
    (init-field model [page-shown? (λ () #t)] [choose-branch! void])
    (inherit-field type width hovered)
    (super-new)

    (define/override (viewport+content) (values 0 0))

    (define/override (view)
      (define repository (send model get-repository))
      (define activity (send model get-activity))
      (define failure (send model get-failure))
      (define notice (send model get-notice))
      (if repository
          (branch-view type width
                       #:branch (repository-branch repository)
                       #:shown (and (page-shown?) (send model get-shown))
                       #:status (cond [activity (cons 'working activity)] [failure (cons 'failed failure)] [notice (cons 'told notice)] [else #f])
                       #:hovered hovered)
          (list (separator header-height width))))

    (define/override (activate! value)
      (match value
        ['branch (choose-branch!)]
        [(or 'outgoing 'incoming) (send model show-commits! value)]
        ['failure (send model show-failure!)]
        [_ (void)]))))

(define choices-pane%
  (class pane%
    (init-field model leave!)
    (inherit-field redraw type width height hovered scroll shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define typed "")
    (define selected 0)

    (define/private (choices)
      (define repository (send model get-repository))
      (if repository (branch-choices (repository-branches repository) typed) '()))

    (define/override (viewport+content)
      (choices-extent type (length (choices)) height))

    (define/override (view)
      (define repository (send model get-repository))
      (choices-view type width height
                    #:choices (choices)
                    #:message (if repository "Type a name to create a branch" (send model why-empty))
                    #:current (and repository (branch-name (repository-branch repository)))
                    #:selected selected #:hovered hovered #:scroll (round shown-scroll)))

    (define/public (search! text)
      (set! typed text)
      (select! 0))
    (define/public (move! steps)
      (select! (max 0 (min (+ selected steps) (sub1 (length (choices)))))))
    (define/private (select! index)
      (set! selected index)
      (when type
        (scroll-to! (offset-to-show-choice type index height scroll)))
      (redraw))

    (define/public (choose-selected!)
      (define offered (choices))
      (when (< selected (length offered))
        (activate! (list-ref offered selected))))

    (define/override (activate! value)
      (match value
        [(choice kind name)
         (leave!)
         (cond
           [(eq? kind 'create) (send model create-branch! name)]
           [(not (equal? name (branch-name (repository-branch (send model get-repository)))))
            (send model switch-branch! name)])]
        [_ (void)]))))

(define footer-pane%
  (class pane%
    (init-field model get-message commit)
    (inherit-field type width hovered)
    (super-new)

    (define/override (viewport+content) (values 0 0))

    (define/override (view)
      (footer-view type width
                   #:any? (pair? (send model changes))
                   #:committable? (send model can-commit? (get-message))
                   #:hovered hovered))

    (define/override (activate! value)
      (case value
        [(commit) (commit)]
        [(discard-all) (send model ask-discard-all!)]))))

(define page-pane%
  (class pane%
    (init-field model [leave! void])
    (inherit-field redraw type width height hovered shown-scroll)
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

    (define/override (activate! value)
      (case value
        [(go-ahead) (send model go-ahead!)]
        [(leave) (leave!)]))))

(module+ test
  (require framework/preferences
           rackunit
           racket/async-channel
           racket/file
           racket/list
           racket/string
           "parse-git.rkt"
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

  (test-case "releasing elsewhere cancels a click"
    (call-with-files '("a" "b")
      (λ (model pane)
        (define-values (x y) (point-of pane (tick-of "a")))
        (send pane press! x y)
        (send pane release! x (+ y 24))
        (check-equal? (send model staged-count) 0))))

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

  (test-case "events that come before the first drawing are ignored"
    (call-with-files '("a")
      (λ (model pane)
        (for ([unseen (list pane (new page-pane% [model model] [redraw void]))])
          (send unseen scroll-by! 10 10)
          (send unseen press! 10 50)
          (send unseen point! 10 50)
          (send unseen release! 10 50)
          (check-equal? (get-field scroll unseen) 0)))))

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
       (define page (new page-pane% [model model] [redraw void]))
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

  (test-case "commits are sent only after a click on the button, the cross leaves the page"
    (call-with-clone #:ahead '("a")
      (λ ()
        (define model (open-model))
        (define left? #f)
        (define pane (new branch-pane% [model model] [redraw void]))
        (define page (new page-pane% [model model] [redraw void] [leave! (λ () (set! left? #t))]))
        (click! pane 'outgoing)
        (settle! model)
        (check-equal? (length (branch-outgoing (repository-branch (send model get-repository)))) 1)
        (click! page 'go-ahead)
        (settle! model)
        (check-equal? (branch-outgoing (repository-branch (send model get-repository))) '())
        (check-false left?)
        (click! page 'leave)
        (check-true left?))))

  (test-case "a project that is not a git repository says so, a click on the button initializes it"
    (call-with-files '()
      (λ (model pane)
        (define plain (make-temporary-directory))
        (define (shown-text)
          (string-join (for/list ([item (draw! pane)] #:when (words? item)) (words-text item))))
        (check-regexp-match #rx"No changes to commit" (shown-text))
        (check-false (find-target (draw! pane) (λ (value) (eq? value 'initialize))))
        (display-to-file "" (build-path plain "a.rkt"))
        (preferences:set 'current-project plain)
        (send model refresh!)
        (settle! model)
        (check-regexp-match #rx"not a git repository" (shown-text))
        (click! pane 'initialize)
        (settle! model)
        (check-true (directory-exists? (build-path plain ".git")))
        (check-not-false (find-target (draw! pane) (row-of "a.rkt")))
        (delete-directory/files plain))))

  (test-case "nothing is marked while the code is shown, the first step shows the selected file"
    (call-with-files '("a" "b")
      (λ (model _pane)
        (define shown? #f)
        (define pane (new changes-pane% [model model] [redraw void] [page-shown? (λ () shown?)]))
        (define (marked?)
          (for*/or ([item (draw! pane)] #:when (clip? item) [inner (clip-items item)])
            (and (fill? inner) (eq? (fill-color inner) 'selected))))
        (check-false (marked?))
        (send pane move! 1)
        (check-equal? (change-filename (send model get-selected)) "a")
        (set! shown? #t)
        (check-true (marked?))
        (send pane move! 1)
        (check-equal? (change-filename (send model get-selected)) "b")))))
