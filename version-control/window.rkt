#lang racket/gui

(provide show-version-control)

(require framework
         "../drawing/frame.rkt"
         "../drawing/shortcut.rkt"
         "../drawing/split.rkt"
         "../drawing/text-editor.rkt"
         "../theme.rkt"
         "changes-view.rkt"
         "model.rkt"
         "panes.rkt"
         "parse-git.rkt"
         "repository.rkt"
         "shortcuts.rkt")

(define message-height 92)

(define content-panel%
  (class split-panel%
    (super-new [left-width 360] [narrowest-left 260] [narrowest-right 320])
    (define/override (place-left width height)
      (define message-top (- height footer-height message-height))
      (list (list 0 0 width message-top)
            (list 0 message-top width message-height)
            (list 0 (- height footer-height) width footer-height)))))

(define version-control-frame%
  (class drawn-frame%
    (init-field [open-file handler:edit-file])
    (super-new [label "Version Control"] [width 1000] [height 640] [style '(fullscreen-aux)])
    (inherit show open-drawing! add-canvas! redraw! redraw-all! focus-on! dismiss!)

    (define changes-canvas #f)
    (define footer-canvas #f)
    (define page-canvas #f)

    (define model
      (new model% [post (λ (thunk) (queue-callback thunk))] [on-change (λ () (redraw-all!))]))
    (define message
      (new text-editor% [placeholder "Commit message…"] [on-edit (λ () (redraw! footer-canvas))]))
    (define/public (get-model) model)
    (define/public (get-message) message)
    (define/public (get-changes-pane) changes-pane)
    (define/public (get-footer-canvas) footer-canvas)

    (define content (new content-panel% [parent this]))
    (define changes-pane
      (new changes-pane% [model model] [redraw (λ () (redraw! changes-canvas))]))
    (define message-canvas
      (new themed-editor-canvas% [parent content] [editor message]
           [style '(no-border no-hscroll auto-vscroll)] [horizontal-inset 12] [vertical-inset 8]))
    (define footer-pane
      (new footer-pane% [model model] [redraw (λ () (redraw! footer-canvas))]
           [get-message (λ () (send message get-text))] [commit (λ () (commit!))]))
    (define page-pane
      (new page-pane% [model model] [redraw (λ () (redraw! page-canvas))]
           [resize (λ (x) (send content resize! (+ (send page-canvas get-x) x)))]))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! changes-canvas
            (add-canvas! content changes-pane
                         #:on-double-click (λ (_x _y) (when (row? (get-field pressed changes-pane)) (open-selected!)))
                         #:on-right-click (λ (x y) (show-menu! x y))))
      (set! footer-canvas (add-canvas! content footer-pane))
      (set! page-canvas (add-canvas! content page-pane))
      (send content change-children
            (λ (_) (list changes-canvas message-canvas footer-canvas page-canvas))))

    (define/public (open! direction)
      (open-drawing!)
      (send model refresh!)
      (when direction
        (send model show-commits! direction))
      (show #t)
      (focus-on! changes-canvas))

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

    (define/override (on-activate active?)
      (super on-activate active?)
      (when active?
        (send model refresh!)))

    (define/override (press-key! receiver event)
      (define in-message? (eq? receiver message-canvas))
      (define key (send event get-key-code))
      (define (press action) (action) #t)
      (cond
        [(pressed? toggle-window-key event) (press (λ () (dismiss!)))]
        [(pressed? commit-key event) (press commit!)]
        [(pressed? outgoing-key event) (press (λ () (send model show-commits! 'outgoing)))]
        [(pressed? incoming-key event) (press (λ () (send model show-commits! 'incoming)))]
        [(eqv? key #\tab)
         (press (λ () (if in-message? (focus-on! changes-canvas) (send message-canvas focus))))]
        [in-message? #f]
        [(eq? key 'up) (press (λ () (send changes-pane move! -1)))]
        [(eq? key 'down) (press (λ () (send changes-pane move! 1)))]
        [(and (pressed? stage-key event) (send model get-selected))
         => (λ (selected) (press (λ () (send model toggle! selected))))]
        [(pressed? open-key event) (press open-selected!)]
        [else #f]))))

(define window #f)
(define (show-version-control [direction #f])
  (unless window
    (set! window (new version-control-frame%))
    (send window center))
  (send window open! direction))

(module+ main
  (require "dialog.rkt"
           "test-repository.rkt")
  (define ask (current-message-box))
  (define (put name . lines)
    (make-parent-directory* name)
    (display-lines-to-file lines name #:exists 'truncate))
  (define (functions count)
    (for/list ([i count]) (format "(define (function-~a x) (+ x ~a))" i i)))

  (define (start-project)
    (put "main.rkt" "#lang racket" "" "(define (greet name)" "  (printf \"hi ~a\\n\" name))" "" "(greet \"world\")")
    (put "src/shapes.rkt" "#lang racket" "(define (area width height)" "  (+ width height))")
    (put "old-name.txt" "one" "two" "three" "four")
    (put "notes.txt" "buy milk" "call home")
    (put "unused.txt" "nobody reads this")
    (git "add" ".")
    (git "commit" "-m" "start the project")
    (git "push" "origin" "main"))
  (define (change-project)
    (put "main.rkt" "#lang racket" "" "(define (greet name)" "  (printf \"你好 ~a 🎉\\n\" name))" "" "(greet \"world\")" "(greet \"臺灣\")")
    (put "src/shapes.rkt" "#lang racket" "(define (area width height)" "  (* width height))")
    (git "mv" "old-name.txt" "new-name.txt")
    (git "rm" "unused.txt")
    (put "notes.txt" "buy milk and eggs" "call home")
    (git "add" "notes.txt")
    (put "notes.txt" "buy milk and eggs" "call home" "water the plants")
    (put "it's new 中文.txt" "新的檔案")
    (apply put "long.rkt" "#lang racket" (functions 10000)))

  (call-with-clone
   (λ ()
     (start-project)
     (parameterize ([current-directory "../colleague"])
       (git "pull" "origin" "main")
       (commit-file "from-a-colleague.txt")
       (git "push" "origin" "main"))
     (commit-file "from-me.txt")
     (git "fetch")
     (change-project)
     (parameterize ([current-message-box ask])
       (show-version-control)
       (let wait ()
         (when (ormap (λ (w) (send w is-shown?)) (get-top-level-windows))
           (sleep/yield 0.2)
           (wait))))))
  (exit))

(module+ test
  (require rackunit
           racket/runtime-path
           "../drawing/layout.rkt"
           "test-repository.rkt")

  (define hidden-frame%
    (class version-control-frame%
      (super-new [open-file (λ (path) (set! opened (cons path opened)))])
      (define/override (show _) (void))))
  (define opened '())
  (define (call-with-window files use)
    (call-with-repository
     (λ ()
       (set! opened '())
       (for ([name files]) (display-to-file "line\n" name))
       (define frame (new hidden-frame%))
       (send frame open! #f)
       (settle! frame)
       (use frame (send frame get-model) (send frame get-message))
       (send frame close-canvases!))))
  (define (settle! frame)
    (define deadline (+ (current-inexact-milliseconds) 20000))
    (let wait ()
      (unless (send (send frame get-model) idle?)
        (when (> (current-inexact-milliseconds) deadline)
          (error 'settle! "git did not answer"))
        (unless (yield) (sleep 0.01))
        (wait))))
  (define (press! frame key #:in [receiver frame] #:command? [command? #f] #:shift? [shift? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (send frame on-subwindow-char receiver
          (new key-event% [key-code key] [shift-down shift?]
               [meta-down (and command? mac?)] [control-down (and command? (not mac?))])))
  (define (message-canvas-of message) (send message get-canvas))
  (define (selected-name model) (change-filename (send model get-selected)))

  (define-runtime-path root "..")
  (test-case "drracket starts without loading skia, it waits for the first opening"
    (define here (current-namespace))
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (for ([library '(racket/gui framework)])
        (namespace-attach-module here library))
      (for ([start (cons (build-path root "shortcut.rkt")
                         (directory-list (build-path root "tool") #:build? #t))]
            #:when (path-has-extension? start #".rkt"))
        (dynamic-require start (void)))
      (check-true (module-declared? (simplify-path (build-path root "version-control" "window.rkt")) #f))
      (check-false (module-declared? 'skia #f))
      (check-false (module-declared? 'skia/gpu-gui #f))))

  (test-case "the keyboard chooses, stages and opens files"
    (call-with-window '("a" "b" "c")
      (λ (frame model message)
        (for ([key '(down down down up)]) (press! frame key))
        (check-equal? (selected-name model) "b")
        (press! frame #\space)
        (settle! frame)
        (check-equal? (git "diff" "--cached" "--name-only") "b\n")
        (press! frame #\return)
        (check-equal? (map file-name-from-path opened) (list (string->path "b")))
        (delete-file "b")
        (press! frame #\return)
        (check-equal? (length opened) 1))))

  (test-case "keys typed into the message do not act on the list"
    (call-with-window '("a" "b")
      (λ (frame model message)
        (for ([key '(down #\space #\return)])
          (press! frame key #:in (message-canvas-of message)))
        (check-equal? (selected-name model) "a")
        (check-equal? (send model staged-count) 0)
        (check-equal? opened '()))))

  (test-case "the message is cleared by a commit, and kept by a failed one"
    (call-with-window '("a" "b")
      (λ (frame model message)
        (define (commit! text)
          (send message erase)
          (send message insert text)
          (press! frame #\return #:command? #t #:in (message-canvas-of message))
          (settle! frame))
        (commit! "nothing is staged")
        (check-equal? (send message get-text) "nothing is staged")
        (press! frame #\space)
        (settle! frame)
        (commit! "first")
        (check-equal? (send message get-text) "")
        (check-equal? (git "log" "--format=%s") "first\n")
        (press! frame #\space)
        (settle! frame)
        (git "config" "--global" "--unset" "user.email")
        (git "config" "--global" "user.useConfigOnly" "true")
        (commit! "second")
        (check-equal? (send message get-text) "second")
        (check-equal? (page-title (send model current-page)) "Commit failed"))))

  (test-case "a message changed while git commits is not thrown away"
    (call-with-window '("a")
      (λ (frame model message)
        (press! frame #\space)
        (settle! frame)
        (send message insert "first")
        (press! frame #\return #:command? #t)
        (send message insert " and more")
        (settle! frame)
        (check-equal? (send message get-text) "first and more"))))

  (test-case "closing releases the fonts, opening again keeps the message and the canvases"
    (call-with-window '("a")
      (λ (frame model message)
        (define (canvases) (send (first (send frame get-children)) get-children))
        (define before (canvases))
        (send message insert "draft")
        (press! frame 'escape)
        (check-false (send frame get-painter))
        (send frame open! 'outgoing)
        (settle! frame)
        (check-equal? (send model get-shown) 'outgoing)
        (check-not-false (send frame get-painter))
        (check-equal? (canvases) before)
        (check-equal? (send message get-text) "draft"))))

  (test-case "the mouse over a window whose fonts are released does nothing"
    (call-with-window '("a")
      (λ (frame model message)
        (define pane (send frame get-changes-pane))
        (define painter (send frame get-painter))
        (send pane items (send painter get-type) 300 300 0)
        (define (move-mouse!)
          (send pane point! 20 60)
          (send pane scroll-by! 0 10)
          (send pane leave!))
        (press! frame 'escape)
        (check-not-exn move-mouse!)
        (send frame open! #f)
        (settle! frame)
        (send pane items (send (send frame get-painter) get-type) 300 300 0)
        (check-not-exn move-mouse!))))

  (test-case "cmd+k closes the window it opened"
    (call-with-window '("a")
      (λ (frame model message)
        (press! frame #\k #:command? #t #:in (message-canvas-of message))
        (check-false (send frame get-painter)))))

  (test-case "resting on the commit button tells what it does and its shortcut"
    (call-with-window '("a")
      (λ (frame model message)
        (define footer (send frame get-footer-canvas))
        (define tips (send frame get-tips))
        (define pane (get-field pane footer))
        (send pane items (send (send frame get-painter) get-type) 300 footer-height 0)
        (define (move-mouse! x)
          (send footer on-event (new mouse-event% [event-type 'motion] [x x] [y 22])))
        (move-mouse! 270)
        (check-false (send tips get-shown))
        (send tips open!)
        (check-equal? (send tips get-shown) (tip "Needs staged files and a message" commit-key))
        (move-mouse! 150)
        (check-false (send tips get-shown)))))

  (test-case "another color scheme brings new colors"
    (call-with-window '("a")
      (λ (frame model message)
        (define before (send frame get-painter))
        (define mode (preferences:get 'framework:white-on-black-mode?))
        (preferences:set 'framework:white-on-black-mode? (not (color-prefs:white-on-black-color-scheme?)))
        (let drain () (when (yield) (drain)))
        (check-not-eq? (send frame get-painter) before)
        (preferences:set 'framework:white-on-black-mode? mode)
        (let drain () (when (yield) (drain))))))

  (test-case "the reason is told when skia or the gpu cannot be used, the next opening tries again"
    (call-with-window '("a")
      (λ (frame model message)
        (define (children) (send frame get-children))
        (define usual (children))
        (send frame show-unavailable! "no Metal device")
        (check-regexp-match #rx"Skia.*\n\nno Metal device$" (send (send (first (children)) get-editor) get-text))
        (send frame open! #f)
        (settle! frame)
        (check-equal? (children) usual)))))
