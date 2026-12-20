#lang racket/gui

(provide changes-panel%
         page-panel%)

(require "../drawing/mixin.rkt"
         "../drawing/shortcut.rkt"
         "../drawing/text-editor.rkt"
         "../theme.rkt"
         "changes-view.rkt"
         "panes.rkt"
         "parse-git.rkt"
         "repository.rkt"
         "shortcuts.rkt")

(define message-height 92)

(define (ask-branch-name parent)
  (get-text-from-user "New Branch" "Name:" parent "" #:validate (λ (name) (non-empty-string? (string-trim name)))))

(define changes-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field model open-file leave! page-shown? [choose-name ask-branch-name])
    (super-new)
    (inherit open-drawing! add-canvas! redraw! focus-on! get-tips get-top-level-window)

    (define changes-canvas #f)
    (define footer-canvas #f)

    (define message
      (new text-editor% [placeholder "Commit message…"] [on-edit (λ () (redraw! footer-canvas))]))
    (define/public (get-message) message)
    (define/public (get-changes-pane) changes-pane)
    (define/public (get-footer-canvas) footer-canvas)

    (define content (new vertical-panel% [parent this]))
    (define changes-pane
      (new changes-pane% [model model] [page-shown? page-shown?]
           [redraw (λ () (redraw! changes-canvas))] [choose-branch! (λ () (show-branches!))]))
    (define message-canvas
      (new themed-editor-canvas% [parent content] [editor message] [min-height message-height]
           [stretchable-height #f] [style '(no-border no-hscroll auto-vscroll)]
           [horizontal-inset 12] [vertical-inset 8]))
    (define footer-pane
      (new footer-pane% [model model] [redraw (λ () (redraw! footer-canvas))]
           [get-message (λ () (send message get-text))] [commit (λ () (commit!))]))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! changes-canvas
            (add-canvas! content changes-pane
                         #:on-double-click (λ (_x _y) (when (row? (get-field pressed changes-pane)) (open-selected!)))
                         #:on-right-click (λ (x y) (show-menu! x y))))
      (set! footer-canvas (add-canvas! content footer-pane))
      (send footer-canvas min-height footer-height)
      (send footer-canvas stretchable-height #f)
      (send content change-children (λ (_) (list changes-canvas message-canvas footer-canvas))))

    (define/public (open!)
      (open-drawing!)
      (send model refresh!))
    (define/public (focus-list!) (focus-on! changes-canvas))

    (define (commit!)
      (define text (send message get-text))
      (send model commit-staged! text
            (λ () (when (equal? text (send message get-text)) (send message erase)))))

    (define (open-selected!)
      (define selected (send model get-selected))
      (when selected
        (define path (build-path (repository-root (send model get-repository)) (change-filename selected)))
        (when (file-exists? path)
          (open-file path))))

    (define/public (menu-for changed)
      (define menu (new popup-menu%))
      (new menu-item% [parent menu] [label "Discard Changes…"]
           [callback (λ (_item _event) (send model ask-discard! changed))])
      menu)
    (define (show-menu! x y)
      (define changed (send changes-pane change-at x y))
      (when changed
        (send model select! changed)
        (send changes-canvas popup-menu (menu-for changed) x y)))

    (define/public (branch-menu)
      (define repository (send model get-repository))
      (define current (branch-name (repository-branch repository)))
      (define menu (new popup-menu%))
      (for ([name (in-list (repository-branches repository))])
        (define item
          (new checkable-menu-item% [parent menu] [label (string-replace name "&" "&&")]
               [callback (λ (_item _event) (unless (equal? name current) (send model switch-branch! name)))]))
        (send item check (equal? name current)))
      (unless (null? (repository-branches repository))
        (new separator-menu-item% [parent menu]))
      (new menu-item% [parent menu] [label "New Branch…"]
           [callback (λ (_item _event)
                       (define name (choose-name (get-top-level-window)))
                       (when name (send model create-branch! name)))])
      menu)
    (define (show-branches!)
      (send changes-canvas popup-menu (branch-menu) 4 (send changes-canvas get-height)))

    (define/public (press-key! receiver event)
      (define in-message? (eq? receiver message-canvas))
      (define key (send event get-key-code))
      (define (press action) (action) #t)
      (cond
        [(pressed? leave-key event) (press leave!)]
        [(pressed? commit-key event) (press commit!)]
        [(eqv? key #\tab)
         (press (λ () (if in-message? (focus-list!) (send message-canvas focus))))]
        [in-message? #f]
        [(eq? key 'up) (press (λ () (send changes-pane move! -1)))]
        [(eq? key 'down) (press (λ () (send changes-pane move! 1)))]
        [(and (pressed? stage-key event) (send model get-selected))
         => (λ (selected) (press (λ () (send model toggle! selected))))]
        [(pressed? open-key event) (press open-selected!)]
        [else #f]))
    (define/override (on-subwindow-char receiver event)
      (send (get-tips) dismiss!)
      (or (press-key! receiver event)
          (super on-subwindow-char receiver event)))))

(define page-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field model leave! press-key!)
    (super-new)
    (inherit add-canvas! redraw! get-tips)

    (define canvas #f)
    (define content (new vertical-panel% [parent this]))
    (define pane (new page-pane% [model model] [leave! leave!] [redraw (λ () (redraw! canvas))]))
    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas (add-canvas! content pane)))
    (define/override (on-subwindow-char receiver event)
      (send (get-tips) dismiss!)
      (or (press-key! receiver event)
          (super on-subwindow-char receiver event)))))

(module+ test
  (require rackunit
           "../drawing/layout.rkt"
           "model.rkt"
           "test-repository.rkt")

  (define opened '())
  (define left 0)
  (define (call-with-panel files use)
    (call-with-repository
     (λ ()
       (set!-values (opened left) (values '() 0))
       (for ([name files]) (display-to-file "line\n" name))
       (define model (new model% [post (λ (act) (queue-callback act))] [on-change void]))
       (define panel
         (new changes-panel% [parent (new frame% [label ""])] [model model] [page-shown? (λ () #t)]
              [open-file (λ (path) (set! opened (cons path opened)))] [leave! (λ () (set! left (add1 left)))]
              [choose-name (λ (_parent) "new")]))
       (send panel open!)
       (settle! model)
       (use panel model (send panel get-message))
       (send panel close-canvases!))))
  (define (settle! model)
    (define deadline (+ (current-inexact-milliseconds) 20000))
    (let wait ()
      (unless (send model idle?)
        (when (> (current-inexact-milliseconds) deadline)
          (error 'settle! "git did not answer"))
        (unless (yield) (sleep 0.01))
        (wait))))
  (define (press! panel key #:in [receiver panel] #:command? [command? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (send panel on-subwindow-char receiver
          (new key-event% [key-code key]
               [meta-down (and command? mac?)] [control-down (and command? (not mac?))])))
  (define (message-canvas-of message) (send message get-canvas))
  (define (selected-name model) (change-filename (send model get-selected)))

  (test-case "the keyboard chooses, stages and opens files"
    (call-with-panel '("a" "b" "c")
      (λ (panel model message)
        (for ([key '(down down down up)]) (press! panel key))
        (check-equal? (selected-name model) "b")
        (press! panel #\space)
        (settle! model)
        (check-equal? (git "diff" "--cached" "--name-only") "b\n")
        (press! panel #\return)
        (check-equal? (map file-name-from-path opened) (list (string->path "b")))
        (delete-file "b")
        (press! panel #\return)
        (check-equal? (length opened) 1))))

  (test-case "keys typed into the message do not act on the list"
    (call-with-panel '("a" "b")
      (λ (panel model message)
        (for ([key '(down #\space #\return)])
          (press! panel key #:in (message-canvas-of message)))
        (check-equal? (selected-name model) "a")
        (check-equal? (send model staged-count) 0)
        (check-equal? opened '()))))

  (test-case "the message is cleared by a commit, and kept by a failed one"
    (call-with-panel '("a" "b")
      (λ (panel model message)
        (define (commit! text)
          (send message erase)
          (send message insert text)
          (press! panel #\return #:command? #t #:in (message-canvas-of message))
          (settle! model))
        (commit! "nothing is staged")
        (check-equal? (send message get-text) "nothing is staged")
        (press! panel #\space)
        (settle! model)
        (commit! "first")
        (check-equal? (send message get-text) "")
        (check-equal? (git "log" "--format=%s") "first\n")
        (press! panel #\space)
        (settle! model)
        (git "config" "--global" "--unset" "user.email")
        (git "config" "--global" "user.useConfigOnly" "true")
        (commit! "second")
        (check-equal? (send message get-text) "second")
        (check-equal? (page-title (send model current-page)) "Commit failed"))))

  (test-case "a message changed while git commits is not thrown away"
    (call-with-panel '("a")
      (λ (panel model message)
        (press! panel #\space)
        (settle! model)
        (send message insert "first")
        (press! panel #\return #:command? #t)
        (send message insert " and more")
        (settle! model)
        (check-equal? (send message get-text) "first and more"))))

  (define (choose! panel label)
    (define item
      (findf (λ (item) (and (is-a? item labelled-menu-item<%>) (equal? (send item get-label) label)))
             (send (send panel branch-menu) get-items)))
    (send item command (new control-event% [event-type 'menu])))
  (define (menu-branches panel)
    (for/list ([item (send (send panel branch-menu) get-items)] #:when (is-a? item checkable-menu-item%))
      (cons (send item get-label) (send item is-checked?))))

  (test-case "the menu of the branch creates one, switches to it, and marks the current one"
    (call-with-panel '()
      (λ (panel model _message)
        (git "commit" "--allow-empty" "-m" "first")
        (git "branch" "-m" "old&odd")
        (send model refresh!)
        (settle! model)
        (check-equal? (menu-branches panel) '(("old&&odd" . #t)))
        (choose! panel "New Branch…")
        (settle! model)
        (check-equal? (git "branch" "--show-current") "new\n")
        (check-equal? (sort (menu-branches panel) string<? #:key car) '(("new" . #t) ("old&&odd" . #f)))
        (choose! panel "old&&odd")
        (settle! model)
        (check-equal? (git "branch" "--show-current") "old&odd\n"))))

  (test-case "resting on the commit button tells what it does and its shortcut"
    (call-with-panel '("a")
      (λ (panel model message)
        (define footer (send panel get-footer-canvas))
        (define tips (send panel get-tips))
        (define pane (get-field pane footer))
        (send pane items (send (send panel get-painter) get-type) 300 footer-height 0)
        (define (move-mouse! x)
          (send footer on-event (new mouse-event% [event-type 'motion] [x x] [y 22])))
        (move-mouse! 270)
        (check-false (send tips get-shown))
        (send tips open!)
        (check-equal? (send tips get-shown) (tip "Needs staged files and a message" commit-key))
        (move-mouse! 150)
        (check-false (send tips get-shown)))))

  (test-case "escape leaves, from the list and from the message, the message is kept"
    (call-with-panel '("a")
      (λ (panel _model message)
        (send message insert "draft")
        (press! panel 'escape)
        (press! panel 'escape #:in (message-canvas-of message))
        (check-equal? left 2)
        (check-equal? (send message get-text) "draft")))))
