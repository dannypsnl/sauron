#lang racket/gui

(provide changes-panel%
         page-panel%)

(require "../drawing/field.rkt"
         "../drawing/layout.rkt"
         "../drawing/mixin.rkt"
         "../drawing/shortcut.rkt"
         "../drawing/text-editor.rkt"
         "../theme.rkt"
         "changes-view.rkt"
         "panes.rkt"
         "parse-git.rkt"
         "repository.rkt"
         "shortcuts.rkt")

(define message-height 92)
(define field-height 40)

(define changes-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field model open-file leave! page-shown?)
    (super-new)
    (inherit open-drawing! add-canvas! redraw! focus-on! get-tips)

    (define changes-canvas #f)
    (define branch-canvas #f)
    (define choices-canvas #f)
    (define choosing? #f)
    (define footer-canvas #f)

    (define message
      (new text-editor% [placeholder "Commit message…"] [on-edit (λ () (redraw! footer-canvas))]))
    (define/public (get-message) message)
    (define/public (get-changes-pane) changes-pane)
    (define/public (get-footer-canvas) footer-canvas)

    (define content (new vertical-panel% [parent this]))
    (define changes-pane
      (new changes-pane% [model model] [page-shown? page-shown?]
           [redraw (λ () (redraw! changes-canvas))]))
    (define branch-pane
      (new branch-pane% [model model] [page-shown? page-shown?] [redraw (λ () (redraw! branch-canvas))]
           [choose-branch! (λ () (choose-branch!))]))
    (define choices-pane
      (new choices-pane% [model model] [redraw (λ () (redraw! choices-canvas))] [leave! (λ () (show-choices! #f))]))
    (define branch-field
      (new field-editor% [placeholder "Switch to or create a branch"]
           [on-edit (λ () (send choices-pane search! (send branch-field get-line)))]))
    (define branch-field-canvas
      (new field-canvas% [parent content] [editor branch-field] [field-height field-height]
           [min-height field-height] [stretchable-height #f]))
    (define/public (get-branch-field) branch-field)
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
      (set! choices-canvas (add-canvas! content choices-pane #:takes-focus? #f))
      (set! branch-canvas (add-canvas! content branch-pane))
      (send branch-canvas min-height (add1 header-height))
      (send branch-canvas stretchable-height #f)
      (set! footer-canvas (add-canvas! content footer-pane))
      (send footer-canvas min-height footer-height)
      (send footer-canvas stretchable-height #f)
      (arrange!))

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

    (define/public (choose-branch!)
      (show-choices! (not choosing?)))
    (define (show-choices! on?)
      (set! choosing? on?)
      (send branch-field fill! "")
      (arrange!)
      (if on? (send branch-field-canvas focus) (focus-list!)))
    (define (arrange!)
      (send content change-children
            (λ (_)
              (append (if choosing? (list branch-field-canvas choices-canvas) (list changes-canvas))
                      (list branch-canvas message-canvas footer-canvas)))))

    (define/public (press-key! receiver event)
      (define in-message? (eq? receiver message-canvas))
      (define key (send event get-key-code))
      (define (press action) (action) #t)
      (cond
        [(eq? receiver branch-field-canvas) (press-in-branch-field! event)]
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
    (define (press-in-branch-field! event)
      (case (send event get-key-code)
        [(escape) (show-choices! #f) #t]
        [(up) (send choices-pane move! -1) #t]
        [(down) (send choices-pane move! 1) #t]
        [(#\return numpad-enter) (send choices-pane choose-selected!) #t]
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
              [open-file (λ (path) (set! opened (cons path opened)))] [leave! (λ () (set! left (add1 left)))]))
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

  (define (current-branch) (string-trim (git "branch" "--show-current")))
  (define (type-branch! panel text . keys)
    (send panel choose-branch!)
    (define field (send panel get-branch-field))
    (send field insert text)
    (for ([key (in-list keys)]) (press! panel key #:in (send field get-canvas))))

  (test-case "a branch is created by typing its name, and switched to by typing a part of it"
    (call-with-panel '()
      (λ (panel model _message)
        (git "commit" "--allow-empty" "-m" "first")
        (git "branch" "-M" "main")
        (send model refresh!)
        (settle! model)
        (type-branch! panel "new idea" #\return)
        (settle! model)
        (check-equal? (current-branch) "new-idea")
        (type-branch! panel "ma" #\return)
        (settle! model)
        (check-equal? (current-branch) "main")
        (type-branch! panel "new" 'down #\return)
        (settle! model)
        (check-equal? (current-branch) "new"))))

  (test-case "escape closes the branches and changes nothing"
    (call-with-panel '("a")
      (λ (panel model _message)
        (git "commit" "--allow-empty" "-m" "first")
        (define before (current-branch))
        (define usual (send (send panel get-content) get-children))
        (type-branch! panel "other")
        (check-not-equal? (send (send panel get-content) get-children) usual)
        (press! panel 'escape #:in (send (send panel get-branch-field) get-canvas))
        (settle! model)
        (check-equal? (send (send panel get-content) get-children) usual)
        (check-equal? (current-branch) before)
        (check-equal? left 0))))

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
