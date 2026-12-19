#lang racket/gui

(provide show-version-control)

(require framework
         racket/lazy-require
         sauron/theme
         sauron/version-control/changes-view
         sauron/version-control/message-editor
         sauron/version-control/model
         sauron/version-control/panes
         sauron/version-control/parse-git
         sauron/version-control/repository)
(lazy-require [sauron/version-control/pane-canvas (make-painter make-pane-canvas)])

(define unavailable
  "Version control is drawn by Skia on the GPU, which does not work here.\n\n~a")

(define message-height 92)
(define narrowest-changes 260)
(define narrowest-page 320)
(define theme-preferences
  '(framework:standard-style-list:font-size framework:standard-style-list:font-name))
(define theme-colors
  '(framework:basic-canvas-background framework:default-text-color))

(define split-panel%
  (class panel%
    (inherit container-flow-modified)
    (super-new)
    (define changes-width 360)

    (define/public (resize! width)
      (set! changes-width width)
      (container-flow-modified))
    (define/override (container-size _)
      (values (+ narrowest-changes narrowest-page) 320))
    (define/override (place-children info width height)
      (define left (max narrowest-changes (min changes-width (- width narrowest-page))))
      (define message-top (- height footer-height message-height))
      (take (list (list 0 0 left message-top)
                  (list 0 message-top left message-height)
                  (list 0 (- height footer-height) left footer-height)
                  (list left 0 (- width left) height))
            (length info)))))

(define version-control-frame%
  (class frame%
    (init-field [open-file handler:edit-file])
    (super-new [label "Version Control"] [width 1000] [height 640] [style '(fullscreen-aux)])
    (inherit show iconize is-iconized? change-children)

    (define painter #f)
    (define changes-canvas #f)
    (define footer-canvas #f)
    (define page-canvas #f)
    (define (redraw! . canvases)
      (for ([canvas (in-list canvases)] #:when canvas)
        (send canvas request-gpu-render)))
    (define (redraw-all!) (redraw! changes-canvas footer-canvas page-canvas))

    (define model
      (new model% [post (λ (thunk) (queue-callback thunk))] [on-change redraw-all!]))
    (define message (new message-editor% [on-edit (λ () (redraw! footer-canvas))]))
    (define/public (get-model) model)
    (define/public (get-message) message)

    (define content (new split-panel% [parent this]))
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

    (define/public (open! direction)
      (unless painter
        (change-children (λ (_) (list content)))
        (with-handlers ([exn:fail? (λ (e) (show-unavailable! (exn-message e)))])
          (set! painter (make-painter))
          (unless page-canvas
            (add-canvases!))))
      (when (is-iconized?)
        (iconize #f))
      (send model refresh!)
      (when direction
        (send model show-commits! direction))
      (show #t)
      (when changes-canvas
        (send changes-canvas focus)))

    (define (add-canvases!)
      (define (current-painter) painter)
      (set! changes-canvas
            (make-pane-canvas content changes-pane current-painter #:on-error give-up!
                              #:on-double-click (λ (_x _y) (when (row? (get-field pressed changes-pane)) (open-selected!)))
                              #:on-right-click show-menu!))
      (set! footer-canvas (make-pane-canvas content footer-pane current-painter #:on-error give-up!))
      (set! page-canvas (make-pane-canvas content page-pane current-painter #:on-error give-up!))
      (send content change-children
            (λ (_) (list changes-canvas message-canvas footer-canvas page-canvas))))
    (define/public (get-painter) painter)
    (define (give-up! e)
      (queue-callback (λ () (show-unavailable! (exn-message e)))))

    (define (close-painter!)
      (when painter
        (send painter close!))
      (set! painter #f))

    (define/public (close-canvases!)
      (for ([canvas (in-list (list changes-canvas footer-canvas page-canvas))] #:when canvas)
        (send canvas close)
        (send content delete-child canvas))
      (set!-values (changes-canvas footer-canvas page-canvas) (values #f #f #f))
      (close-painter!))

    (define/public (show-unavailable! reason)
      (close-canvases!)
      (define explanation (new message-editor% [on-edit void]))
      (send explanation insert (format unavailable reason))
      (send explanation lock #t)
      (change-children (λ (_) '()))
      (new themed-editor-canvas% [parent this] [editor explanation] [style '(no-border no-hscroll auto-vscroll)]
           [horizontal-inset 16] [vertical-inset 16]))

    (define (recolor! . _)
      (queue-callback
       (λ ()
         (when painter
           (send painter close!)
           (set! painter (make-painter))
           (redraw-all!)))))
    (for ([name (in-list theme-colors)])
      (color-prefs:register-color-scheme-entry-change-callback name recolor! #t))
    (for ([name (in-list theme-preferences)])
      (preferences:add-callback name recolor! #t))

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

    (define/augment (on-close)
      (inner (void) on-close)
      (close-painter!))
    (define (dismiss!)
      (send this on-close)
      (show #f))

    (define/override (on-activate active?)
      (super on-activate active?)
      (when active?
        (send model refresh!)))

    (define/override (on-subwindow-char receiver event)
      (define in-message? (eq? receiver message-canvas))
      (define command?
        (if (eq? (system-type 'os) 'macosx) (send event get-meta-down) (send event get-control-down)))
      (define shifted? (send event get-shift-down))
      (define selected (send model get-selected))
      (match (send event get-key-code)
        ['escape (dismiss!) #t]
        [(or #\w #\W) #:when command? (dismiss!) #t]
        [(or #\return 'numpad-enter) #:when command? (commit!) #t]
        [(or #\k #\K) #:when (and command? shifted?) (send model show-commits! 'outgoing) #t]
        [(or #\p #\P) #:when (and command? shifted?) (send model show-commits! 'incoming) #t]
        [#\tab #:when painter (send (if in-message? changes-canvas message-canvas) focus) #t]
        [_ #:when (or in-message? command?) (super on-subwindow-char receiver event)]
        ['up (send changes-pane move! -1) #t]
        ['down (send changes-pane move! 1) #t]
        [#\space #:when selected (send model toggle! selected) #t]
        [(or #\return 'numpad-enter) (open-selected!) #t]
        [_ (super on-subwindow-char receiver event)]))))

(define window #f)
(define (show-version-control [direction #f])
  (unless window
    (set! window (new version-control-frame%))
    (send window center))
  (send window open! direction))

(module+ main
  (require sauron/version-control/dialog
           sauron/version-control/test-repository)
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
           sauron/version-control/layout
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
      (check-true (module-declared? 'sauron/version-control/window #f))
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

  (test-case "a double click on a file opens it, on its checkbox it does not"
    (call-with-window '("a" "b")
      (λ (frame model message)
        (send frame reflow-container)
        (define canvas (first (send (first (send frame get-children)) get-children)))
        (define pane (get-field pane canvas))
        (define type (send (send frame get-painter) get-type))
        (define (double-click! wanted?)
          (define spot
            (for*/first ([item (send pane items type 360 400 0)] #:when (clip? item)
                         [inner (clip-items item)] #:when (and (target? inner) (wanted? (target-value inner))))
              inner))
          (for* ([_ 2] [kind '(left-down left-up)])
            (send canvas on-event
                  (new mouse-event% [event-type kind]
                       [x (exact-round (+ (target-x spot) (/ (target-width spot) 2)))]
                       [y (exact-round (+ (target-y spot) 5))]))))
        (double-click! tick?)
        (settle! frame)
        (check-equal? opened '())
        (double-click! row?)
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

  (test-case "the shortcuts of push and pull show their commits"
    (call-with-window '()
      (λ (frame model message)
        (for ([key '(#\K #\p)] [shown '(outgoing incoming)])
          (press! frame key #:command? #t #:shift? #t)
          (check-equal? (send model get-shown) shown))
        (settle! frame))))

  (test-case "the menu of a file discards only this file"
    (call-with-window '("a" "b")
      (λ (frame model message)
        (define item (first (send (send frame menu-for (first (send model changes))) get-items)))
        (check-equal? (send item get-label) "Discard Changes…")
        (define asked
          (dialogs-during (λ () (send item command (new control-event% [event-type 'menu]))) #:answer 1))
        (settle! frame)
        (check-equal? (map dialog-title asked) '("Discard Changes"))
        (check-equal? (map change-filename (send model changes)) '("b")))))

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
