#lang racket/gui

(provide side-panel%)

(require framework/preferences
         "bar.rkt"
         "../drawing/mixin.rkt"
         "../file-tree/panel.rkt"
         "../version-control/model.rkt"
         "../version-control/panel.rkt")

(define fetch-every (* 3 60 1000))
(define refresh-every (* 60 1000))

(define side-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field open-file switch-project! focus-code! get-editors get-code-panel)
    (super-new)
    (inherit open-drawing! add-canvas! redraw! close-canvases! get-top-level-window)

    (define open? #f)
    (define shown 'files)
    (define page #f)
    (define page-shown? #f)

    (define bar-canvas #f)
    (define bar-pane
      (new bar-pane% [get-shown (λ () shown)] [redraw (λ () (redraw! bar-canvas))]
           [choose! (λ (chosen) (if (eq? chosen 'files) (show-files!) (show-changes!)))]))
    (define content (new vertical-panel% [parent this]))
    (define files
      (new file-tree-panel% [parent content] [open-file (λ (path) (show-code!) (open-file path))]
           [switch-project! switch-project!] [leave! (λ () (leave!))] [get-editors get-editors]))
    (define model
      (new model% [post (λ (act) (queue-callback act))] [fetch-every fetch-every]
           [on-change (λ ()
                        (send changes redraw-all!)
                        (when page (send page redraw-all!)))]
           [on-show (λ () (show-page!))]
           [on-hide (λ () (if (in-page?) (leave!) (show-code!)))]))
    (define changes
      (new changes-panel% [parent content] [style '(deleted)] [model model]
           [open-file (λ (path) (show-code!) (open-file path))]
           [leave! (λ () (leave!))] [page-shown? (λ () page-shown?)]))
    (define/public (get-files) files)
    (define/public (get-changes) changes)
    (define/public (get-page) page)
    (define/public (get-model) model)
    (define/public (get-bar-pane) bar-pane)
    (define/public (get-shown) shown)

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! bar-canvas (add-canvas! content bar-pane #:takes-focus? #f))
      (send bar-canvas min-height bar-height)
      (send bar-canvas stretchable-height #f)
      (place-shown!))
    (define (place-shown!)
      (send content change-children
            (λ (_) (list bar-canvas (if (eq? shown 'files) files changes)))))

    (define/public (open!)
      (set! open? #t)
      (send refresher start refresh-every)
      (open-drawing!)
      (send (if (eq? shown 'files) files changes) open!))
    (define/public (rest!)
      (set! open? #f)
      (send refresher stop)
      (show-code!)
      (send files rest!))
    (define/public (close!)
      (rest!)
      (send files close!)
      (send changes close-canvases!)
      (when page (send page close-canvases!))
      (close-canvases!))

    (define/public (follow! path) (send files follow! path))
    (define/public (refresh!)
      (when (and open? (eq? shown 'changes))
        (send model refresh!)))
    (define refresher (new timer% [notify-callback (λ () (refresh!))]))
    (define (project-changed! _key _project) (queue-callback (λ () (refresh!))))
    (preferences:add-callback 'current-project project-changed! #t)

    (define (turn-to! chosen)
      (unless (eq? chosen shown)
        (set! shown chosen)
        (send files stop-naming!)
        (send changes stop-naming!)
        (when bar-canvas
          (place-shown!)
          (redraw! bar-canvas)))
      (open!))
    (define/public (show-files!)
      (show-code!)
      (turn-to! 'files)
      (send (send (send files get-search) get-canvas) focus))
    (define/public (show-changes! [direction #f])
      (turn-to! 'changes)
      (when direction
        (send model show-commits! direction))
      (send changes focus-list!))
    (define/public (reopen!)
      (if (eq? shown 'files) (show-files!) (show-changes!)))

    (define (show-page!)
      (unless page-shown?
        (define code (get-code-panel))
        (unless page
          (set! page (new page-panel% [parent (send code get-parent)] [style '(deleted)] [model model]
                          [leave! (λ () (leave!))]
                          [press-key! (λ (receiver event) (send changes press-key! receiver event))])))
        (set! page-shown? #t)
        (swap! code page)
        (send page open-drawing!)))
    (define (inside? window area)
      (and window area (or (eq? window area) (inside? (send window get-parent) area))))
    (define (in-page?)
      (and page-shown?
           (inside? (send (get-top-level-window) get-edit-target-window) page)))
    (define/public (press-key! receiver event otherwise)
      (cond
        [(not (or (inside? receiver this) (inside? receiver page))) (otherwise)]
        [(not (or (send event get-meta-down) (send event get-control-down))) #f]
        [else (or (if (eq? shown 'files) (send files press-key! event) (send changes press-key! receiver event))
                  (otherwise))]))
    (define/public (show-code!)
      (when page-shown?
        (set! page-shown? #f)
        (swap! page (get-code-panel))
        (send page close-drawing!)
        (send changes redraw-all!)))
    (define (swap! old new)
      (send (send new get-parent) change-children
            (λ (children) (append (remq* (list old new) children) (list new)))))
    (define/public (leave!)
      (show-code!)
      (focus-code!))))

(module+ test
  (require framework
           rackunit
           racket/runtime-path
           "../version-control/parse-git.rkt"
           "../version-control/test-repository.rkt")

  (define (call-with-side-panel files use #:in [call-within call-with-repository])
    (call-within
     (λ ()
       (for ([name files]) (display-to-file "line\n" name))
       (preferences:set-default 'files-viewer:workspaces '() list?)
       (preferences:set-default 'sauron:recent-projects '() list?)
       (define frame (new frame% [label ""]))
       (define row (new horizontal-panel% [parent frame]))
       (define events '())
       (define (note! event) (set! events (append events (list event))))
       (define side-panel
         (new side-panel% [parent row]
              [open-file (λ (path) (note! (path->string (file-name-from-path path))))]
              [switch-project! void] [focus-code! (λ () (note! 'code))] [get-editors (λ () '())]
              [get-code-panel (λ () code)]))
       (define right (new vertical-panel% [parent row]))
       (define tabs (new message% [parent right] [label "tabs"]))
       (define code (new vertical-panel% [parent right]))
       (define (right-side)
         (for/list ([child (send right get-children)])
           (cond [(eq? child tabs) 'tabs] [(eq? child code) 'code] [(eq? child (send side-panel get-page)) 'page])))
       (send side-panel open!)
       (use side-panel right-side (λ () (begin0 events (set! events '()))))
       (send side-panel close!))))
  (define (settle! side-panel)
    (define model (send side-panel get-model))
    (let wait ([tries 2000])
      (when (zero? tries) (error 'settle! "git did not answer"))
      (unless (send model idle?)
        (unless (yield) (sleep 0.01))
        (wait (sub1 tries)))))
  (define (show-changes! side-panel)
    (send side-panel show-changes!)
    (settle! side-panel))
  (define (press! side-panel key)
    (define changes (send side-panel get-changes))
    (send changes on-subwindow-char changes (new key-event% [key-code key])))
  (define (pages side-panel)
    (for/list ([child (send (first (send side-panel get-children)) get-children)])
      (cond [(eq? child (send side-panel get-files)) 'files]
            [(eq? child (send side-panel get-changes)) 'changes]
            [else 'bar])))

  (define-runtime-path root "..")
  (test-case "drracket starts without loading skia, it waits for the panel to open"
    (define here (current-namespace))
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (for ([library '(racket/gui framework)])
        (namespace-attach-module here library))
      (for ([start (cons (build-path root "shortcut.rkt")
                         (directory-list (build-path root "tool") #:build? #t))]
            #:when (path-has-extension? start #".rkt"))
        (dynamic-require start (void)))
      (check-true (module-declared? (simplify-path (build-path root "side-panel" "panel.rkt")) #f))
      (check-false (module-declared? 'skia #f))
      (check-false (module-declared? 'skia/gpu-gui #f))))

  (test-case "the bar switches between files and changes, the code stays"
    (call-with-side-panel '("a")
      (λ (side-panel right-side _events)
        (check-equal? (pages side-panel) '(bar files))
        (send (send side-panel get-bar-pane) activate! 'changes)
        (settle! side-panel)
        (check-equal? (pages side-panel) '(bar changes))
        (check-equal? (right-side) '(tabs code))
        (send (send side-panel get-bar-pane) activate! 'files)
        (check-equal? (pages side-panel) '(bar files)))))

  (test-case "choosing a file shows its diff in place of the code and below the tabs, escape brings the code back"
    (call-with-side-panel '("a" "b")
      (λ (side-panel right-side events)
        (show-changes! side-panel)
        (press! side-panel 'down)
        (check-equal? (right-side) '(tabs page))
        (check-equal? (change-filename (send (send side-panel get-model) get-selected)) "a")
        (press! side-panel 'down)
        (check-equal? (change-filename (send (send side-panel get-model) get-selected)) "b")
        (press! side-panel 'escape)
        (check-equal? (right-side) '(tabs code))
        (check-equal? (events) '(code)))))

  (test-case "the code comes back when a file is opened, when files are shown, and when the panel is hidden"
    (call-with-side-panel '("a")
      (λ (side-panel right-side events)
        (for ([act! (list (λ () (press! side-panel #\return))
                          (λ () (send side-panel show-files!))
                          (λ () (send side-panel rest!)))])
          (show-changes! side-panel)
          (press! side-panel 'down)
          (check-equal? (right-side) '(tabs page))
          (act!)
          (check-equal? (right-side) '(tabs code)))
        (check-equal? (events) '("a")))))

  (test-case "the commits to pull are shown in place of the code, pulling them brings the code back"
    (call-with-side-panel '() #:in (λ (use) (call-with-clone #:behind '("b") use))
      (λ (side-panel right-side _events)
        (send side-panel show-changes! 'incoming)
        (settle! side-panel)
        (check-equal? (right-side) '(tabs page))
        (send (send side-panel get-model) go-ahead!)
        (settle! side-panel)
        (check-true (file-exists? "b"))
        (check-equal? (right-side) '(tabs code)))))

  (test-case "the code comes back when the last change is gone, and in a project without a repository"
    (define plain (make-temporary-directory))
    (call-with-side-panel '("a")
      (λ (side-panel right-side _events)
        (define (refresh!)
          (send side-panel refresh!)
          (settle! side-panel))
        (show-changes! side-panel)
        (press! side-panel 'down)
        (check-equal? (right-side) '(tabs page))
        (delete-file "a")
        (refresh!)
        (check-equal? (right-side) '(tabs code))
        (display-to-file "" "b")
        (refresh!)
        (press! side-panel 'down)
        (check-equal? (right-side) '(tabs page))
        (preferences:set 'current-project plain)
        (refresh!)
        (check-equal? (right-side) '(tabs code))))
    (delete-directory plain))

  (test-case "the code stays when there is nothing to push or pull"
    (call-with-side-panel '() #:in call-with-clone
      (λ (side-panel right-side _events)
        (for ([direction '(incoming outgoing)])
          (send side-panel show-changes! direction)
          (check-equal? (right-side) '(tabs code))
          (settle! side-panel)
          (check-equal? (right-side) '(tabs code))))))

  (test-case "the commits to push are shown in place of the code"
    (call-with-side-panel '() #:in (λ (use) (call-with-clone #:ahead '("a") use))
      (λ (side-panel right-side _events)
        (send side-panel show-changes! 'outgoing)
        (settle! side-panel)
        (check-equal? (right-side) '(tabs page))
        (check-equal? (send (send side-panel get-model) get-shown) 'outgoing))))

  (test-case "keys bound for code do not take what is typed into the panel, nor its own shortcuts"
    (call-with-side-panel '("a")
      (λ (side-panel right-side _events)
        (define mac? (eq? (system-type) 'macosx))
        (define (taken-by-code? receiver key #:command? [command? #f])
          (define taken? #f)
          (send side-panel press-key! receiver
                (new key-event% [key-code key] [meta-down (and command? mac?)] [control-down (and command? (not mac?))])
                (λ () (set! taken? #t) #t))
          taken?)
        (define (field-of editor) (send editor get-canvas))
        (check-false (taken-by-code? (field-of (send (send side-panel get-files) get-search)) #\())
        (show-changes! side-panel)
        (define model (send side-panel get-model))
        (send model toggle-all!)
        (settle! side-panel)
        (define message (send (send side-panel get-changes) get-message))
        (check-false (taken-by-code? (field-of message) #\())
        (send message insert "first")
        (check-false (taken-by-code? (field-of message) #\return #:command? #t))
        (settle! side-panel)
        (check-equal? (git "log" "--format=%s") "first\n")
        (check-true (taken-by-code? (field-of message) #\m #:command? #t))
        (define code (last (send (send side-panel get-parent) get-children)))
        (check-true (taken-by-code? code #\()))))

  (test-case "a file that was changed elsewhere is listed after a refresh, not while files are shown"
    (call-with-side-panel '("a")
      (λ (side-panel _right-side _events)
        (define (listed) (map change-filename (send (send side-panel get-model) changes)))
        (show-changes! side-panel)
        (display-to-file "" "b")
        (send side-panel refresh!)
        (settle! side-panel)
        (check-equal? (listed) '("a" "b"))
        (send side-panel show-files!)
        (display-to-file "" "c")
        (send side-panel refresh!)
        (settle! side-panel)
        (check-equal? (listed) '("a" "b"))))))
