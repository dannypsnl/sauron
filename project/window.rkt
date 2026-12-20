#lang racket/gui

(provide show-project-window)

(require framework
         "../drawing/field.rkt"
         "../drawing/frame.rkt"
         "../drawing/layout.rkt"
         "../drawing/shortcut.rkt"
         "home.rkt"
         "new-project.rkt"
         "panes.rkt"
         "projects.rkt"
         "shortcuts.rkt"
         "switcher.rkt"
         "templates.rkt"
         "views.rkt")

(define tiled-panel%
  (class panel%
    (init-field place)
    (super-new)
    (define/override (container-size _) (values 420 320))
    (define/override (place-children info width height)
      (take (place width height) (length info)))))

(define (place-list-page width height)
  (list (list 0 0 width search-height)
        (list 0 search-height width (- height search-height))))

(define (place-form-page width height)
  (define-values (name-top location-top rest-top)
    (let ([top (+ header-height above-fields)])
      (values top (+ top field-height) (+ top (* 2 field-height)))))
  (define choose-left (- width choose-width))
  (list (list 0 0 width name-top)
        (list 0 name-top label-width (* 2 field-height))
        (list label-width name-top (- width label-width) field-height)
        (list label-width location-top (- choose-left label-width) field-height)
        (list choose-left location-top choose-width field-height)
        (list 0 rest-top width (- height rest-top))))

(define (request-templates-for-window receive)
  (request-templates (λ (templates) (queue-callback (λ () (receive templates))))))

(define project-window%
  (class drawn-frame%
    (init-field open-project
                [choose-folder (λ (parent) (get-directory #f parent))]
                [choose-name (λ (parent name) (get-text-from-user "Rename Project" "Name:" parent name))]
                [receive-templates request-templates-for-window])
    (super-new [label "Projects"] [width 600] [height 420] [style '(fullscreen-aux)])
    (inherit open-drawing! add-canvas! redraw! redraw-all! dismiss! center is-shown? set-label show)

    (define list-canvas #f)
    (define form-canvas #f)

    (define content (new vertical-panel% [parent this]))
    (define list-page (new tiled-panel% [parent content] [style '(deleted)] [place place-list-page]))
    (define form-page (new tiled-panel% [parent content] [style '(deleted)] [place place-form-page]))

    (define switcher
      (new switcher% [on-change (λ () (send list-pane show-selected!) (redraw! list-canvas))]))
    (define form
      (new new-project% [receive-templates receive-templates]
           [created (λ (folder) (add-and-open! folder))]
           [on-change (λ ()
                        (for ([editor (list name location)]) (send editor lock (send form creating?)))
                        (send form-pane show-selected!)
                        (redraw! form-canvas))]))
    (define/public (get-switcher) switcher)
    (define/public (get-form) form)

    (define search
      (new field-editor% [placeholder "Search projects"]
           [on-edit (λ () (send switcher filter! (send search get-line)))]))
    (define (edit-form!)
      (send form edit! (send name get-line) (send location get-line)))
    (define name (new field-editor% [placeholder "Folder name"] [on-edit (λ () (edit-form!))]))
    (define location (new field-editor% [placeholder "Folder"] [on-edit (λ () (edit-form!))]))
    (define/public (get-search) search)
    (define/public (get-name) name)
    (define/public (get-location) location)

    (define search-canvas (new field-canvas% [parent list-page] [editor search] [field-height search-height]))
    (define-values (name-canvas location-canvas)
      (apply values
             (for/list ([editor (list name location)])
               (new field-canvas% [parent form-page] [editor editor] [field-height field-height] [boxed? #t]))))

    (define list-pane
      (new list-pane% [model switcher] [redraw (λ () (redraw! list-canvas))]
           [open! (λ (project) (open-listed! project))]
           [open-folder! (λ () (open-folder!))]
           [new-project! (λ () (show-form!))]))
    (define form-pane (new form-pane% [model form] [redraw (λ () (redraw! form-canvas))]))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (define (drawn page pane) (add-canvas! page pane #:takes-focus? #f))
      (define (drawn-part draw [press! void])
        (drawn form-page (new fixed-pane% [draw draw] [press! press!] [redraw (λ () (redraw-all!))])))
      (set! list-canvas
            (add-canvas! list-page list-pane #:takes-focus? #f
                         #:on-right-click (λ (x y) (show-menu! x y))))
      (send list-page change-children (λ (_) (list search-canvas list-canvas)))
      (define header (drawn-part form-header-view (λ () (leave-form!))))
      (define labels (drawn-part (λ (_type _width _hovered) (form-labels-view))))
      (define choose-button (drawn-part choose-button-view (λ () (choose-location!))))
      (set! form-canvas (drawn form-page form-pane))
      (send form-page change-children
            (λ (_) (list header labels name-canvas location-canvas choose-button form-canvas))))

    (define (turn-to! page label focused)
      (send content change-children (λ (_) (list page)))
      (set-label label)
      (send focused focus))
    (define (form-shown?) (memq form-page (send content get-children)))
    (define (show-list!) (turn-to! list-page "Projects" search-canvas))

    (define/public (open!)
      (open-drawing!)
      (unless (is-shown?)
        (send switcher start!)
        (send search fill! "")
        (show-list!))
      (show #t))
    (define/augment (on-close)
      (inner (void) on-close)
      (send form cancel!))

    (define (switch-to! path)
      (dismiss!)
      (open-project path))
    (define (open-listed! project)
      (send switcher choose! project switch-to!))
    (define (rename! project)
      (define name (choose-name this (project-name project)))
      (when (and name (not (string=? (string-trim name) "")))
        (rename-project! (project-path project) (string-trim name))))
    (define/public (menu-for project)
      (define menu (new popup-menu%))
      (new menu-item% [parent menu] [label "Rename…"] [callback (λ (_item _event) (rename! project))])
      (new menu-item% [parent menu] [label "Remove from This List"]
           [callback (λ (_item _event) (send switcher remove! project))])
      menu)
    (define (show-menu! x y)
      (define project (send list-pane project-at x y))
      (when project
        (send switcher select! project)
        (send list-canvas popup-menu (menu-for project) x y)))
    (define (add-and-open! folder)
      (add-project! folder)
      (switch-to! (path->string folder)))
    (define (open-folder!)
      (define folder (choose-folder this))
      (when folder (add-and-open! folder)))

    (define (show-form!)
      (define folder (abbreviate-home (usual-location)))
      (send name fill! (send search get-line))
      (send location fill! folder)
      (send form start! (send name get-line) folder)
      (turn-to! form-page "New Project" name-canvas))
    (define (leave-form!)
      (send form cancel!)
      (show-list!))
    (define (choose-location!)
      (define folder (and (not (send form creating?)) (choose-folder this)))
      (when folder
        (send location fill! (abbreviate-home folder))))

    (define (with-selected act!)
      (define selected (get-field selected switcher))
      (when selected (act! selected)))

    (define/override (press-key! receiver event)
      (define (press action) (action) #t)
      (define key (send event get-key-code))
      (cond
        [(pressed? toggle-window-key event) (press (λ () (dismiss!)))]
        [(form-shown?)
         (cond
           [(pressed? back-key event) (press leave-form!)]
           [(or (pressed? create-key event) (pressed? open-key event)) (press (λ () (send form create!)))]
           [(pressed? open-folder-key event) (press choose-location!)]
           [(eqv? key #\tab)
            (press (λ () (send (if (eq? receiver name-canvas) location-canvas name-canvas) focus)))]
           [(eq? key 'up) (press (λ () (send form move! -1)))]
           [(eq? key 'down) (press (λ () (send form move! 1)))]
           [else #f])]
        [(pressed? open-folder-key event) (press open-folder!)]
        [(pressed? new-project-key event) (press show-form!)]
        [(eqv? key #\tab) #t]
        [(eq? key 'up) (press (λ () (send switcher move! -1)))]
        [(eq? key 'down) (press (λ () (send switcher move! 1)))]
        [(pressed? open-key event) (press (λ () (with-selected open-listed!)))]
        [(pressed? rename-key event) (press (λ () (with-selected rename!)))]
        [(pressed? remove-key event) (press (λ () (with-selected (λ (p) (send switcher remove! p)))))]
        [else #f]))

    (void (exit:insert-on-callback (λ () (send form cancel!))))
    (center)))

(define (usual-location)
  (define folders
    (cons (preferences:get 'current-project) (map project-path (known-projects))))
  (define in-use (findf (λ (folder) (and folder (directory-exists? folder))) folders))
  (define-values (parent _name _must-be-dir?)
    (if in-use (split-path (path->complete-path in-use)) (values #f #f #f)))
  (if (path? parent) parent (find-system-path 'home-dir)))

(define (open-in-drracket path)
  (preferences:set 'current-project path))

(define window #f)
(define make-window (make-parameter (λ () (new project-window% [open-project open-in-drracket]))))
(define (show-project-window)
  (unless window
    (set! window ((make-window))))
  (send window open!))

(module+ main
  (require "../test-preferences.rkt"
           "test-support.rkt")
  (isolate-preferences! #:except look-of-drracket?)
  (color-prefs:register-info-based-color-schemes)

  (define project-view%
    (class frame%
      (inherit set-label)
      (super-new [label ""] [width 420] [height 300] [border 8])
      (new message% [parent this]
        [label (format "Press ~a to switch to another project" (shortcut-label toggle-window-key))])
      (define files (new list-box% [parent this] [label #f] [choices '()]))
      (define/public (show-project path)
        (set-label (format "Current project: ~a" (file-name-from-path path)))
        (send files set (map path->string (directory-list path))))
      (define/override (on-subwindow-char receiver event)
        (cond
          [(pressed? toggle-window-key event) (show-project-window) #t]
          [else (super on-subwindow-char receiver event)]))))

  (call-with-template
   (λ (folder repository)
     (define (example path . files)
       (define project (build-path folder path))
       (make-directory* project)
       (for ([file files]) (display-to-file "#lang racket/base\n" (build-path project file)))
       (list (path->string (file-name-from-path project)) (path->string project)))
     (define blog (example "home/blog" "posts.rkt" "server.rkt" "style.css"))
     (preferences:set-default 'files-viewer:workspaces
                              (list blog
                                    (example "home/game" "main.rkt" "player.rkt" "world.rkt")
                                    (example "work/game" "client.rkt" "protocol.rkt")
                                    (list "deleted" (path->string (build-path folder "home/deleted"))))
                              list?)
     (preferences:set-default 'current-project (second blog) path-string?)
     (track-recent-projects!)
     (define view (new project-view%))
     (preferences:add-callback 'current-project (λ (_ path) (send view show-project path)))
     (send view show-project (second blog))
     (define (offer-example receive)
       (receive (cons (template "example" "Cloned from this computer" repository) built-in-templates)))
     (make-window (λ () (new project-window% [open-project open-in-drracket] [receive-templates offer-example])))
     (send view show #t)
     (let wait ()
       (when (or (send view is-shown?) (and window (send window is-shown?)))
         (sleep/yield 0.2)
         (wait)))))
  (exit))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "test-support.rkt")

  (isolate-preferences!)

  (define hidden-window%
    (class project-window%
      (super-new)
      (define shown? #f)
      (define/override (show on?) (set! shown? on?))
      (define/override (is-shown?) shown?)))

  (define app-in-work '("app" "/work/app"))
  (define app-in-play '("app" "/play/app"))

  (define opened '())
  (define (call-with-window use
                            #:workspaces [workspaces '()]
                            #:current-project [current-project #f]
                            #:choose [choose (λ () (error "no folder should be chosen"))]
                            #:name [choose-name (λ (_name) (error "no name should be asked"))]
                            #:templates [templates built-in-templates])
    (set! opened '())
    (call-with-test-preferences
     #:workspaces workspaces
     #:current-project current-project
     (λ ()
       (define window
         (new hidden-window%
              [open-project (λ (path) (set! opened (cons path opened)))]
              [choose-folder (λ (_parent) (choose))]
              [choose-name (λ (_parent name) (choose-name name))]
              [receive-templates (λ (receive) (receive templates))]))
       (send window open!)
       (use window)
       (send window close-canvases!))))

  (define (press! window key #:in [editor (send window get-search)] #:command? [command? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (define event
      (new key-event% [key-code key]
           [meta-down (and command? mac?)] [control-down (and command? (not mac?))]))
    (unless (send window on-subwindow-char (send editor get-canvas) event)
      (send editor on-char event)))
  (define (type! window text #:in [editor (send window get-search)])
    (send editor erase)
    (for ([c (in-string text)]) (press! window c #:in editor)))
  (define (shown window)
    (map project-path (get-field found (send window get-switcher))))
  (define (message window) (status-text (send (send window get-form) current-status)))

  (test-case "enter goes back to the previous project"
    (call-with-folder
     (λ (folder)
       (define path (path->string folder))
       (call-with-window
        #:workspaces (list app-in-work (list "previous" path))
        #:current-project "/work/app"
        (λ (window)
          (press! window #\return)
          (check-equal? opened (list path))
          (check-false (send window is-shown?)))))))

  (test-case "typing filters, the arrows select and cmd+backspace removes"
    (call-with-window
     #:workspaces (list app-in-work '("raco-mod" "/repo/raco-mod") app-in-play)
     (λ (window)
       (type! window "ap")
       (check-equal? (shown window) '("/work/app" "/play/app"))
       (press! window 'down)
       (press! window #\backspace #:command? #t)
       (check-equal? (shown window) '("/work/app"))
       (check-equal? (send (send window get-search) get-text) "ap"))))

  (test-case "cmd+r renames the selected project, an empty name changes nothing"
    (define answer " game ")
    (call-with-window
     #:workspaces (list app-in-work app-in-play)
     #:name (λ (name) (check-equal? name "app") answer)
     (λ (window)
       (define (names) (map project-name (get-field found (send window get-switcher))))
       (press! window 'down)
       (press! window #\r #:command? #t)
       (check-equal? (names) '("app" "game"))
       (check-equal? (project-path (get-field selected (send window get-switcher))) "/play/app")
       (press! window 'up)
       (for ([nothing (list "  " #f)])
         (set! answer nothing)
         (press! window #\r #:command? #t))
       (check-equal? (names) '("app" "game")))))

  (test-case "escape and cmd+m close the window, opening it again clears the search"
    (call-with-window
     #:workspaces (list app-in-work)
     (λ (window)
       (for ([key '(escape #\m)] [command? '(#f #t)])
         (type! window "zz")
         (check-equal? (shown window) '())
         (press! window key #:command? command?)
         (check-false (send window is-shown?))
         (send window open!)
         (check-equal? (send (send window get-search) get-text) "")
         (check-equal? (shown window) '("/work/app"))))))

  (test-case "an opened folder becomes a project, choosing none changes nothing"
    (call-with-folder
     (λ (folder)
       (define chosen #f)
       (call-with-window
        #:choose (λ () chosen)
        (λ (window)
          (press! window #\o #:command? #t)
          (check-true (send window is-shown?))
          (set! chosen folder)
          (press! window #\o #:command? #t)
          (check-equal? opened (list (path->string folder)))
          (check-equal? (map project-path (known-projects)) (list (path->string folder))))))))

  (define (call-with-form use #:choose [choose (λ () #f)])
    (call-with-template
     (λ (folder repository)
       (define repo (path->string (build-path folder "two words")))
       (make-directory repo)
       (call-with-window
        #:choose choose
        #:templates (list (template "broken" "Cannot be cloned" "/nowhere")
                          (template "local" "From this computer" repository))
        (λ (window)
          (type! window "my app")
          (press! window #\n #:command? #t)
          (type! window repo #:in (send window get-location))
          (use window repo))))))

  (test-case "the searched name becomes a new project, created and opened"
    (call-with-form
     (λ (window repo)
       (define project-folder (string-append repo "/my app"))
       (define name (send window get-name))
       (check-equal? (message window) (format "Creates ~a" project-folder))
       (press! window 'down #:in name)
       (press! window #\return #:command? #t #:in name)
       (press! window #\x #:in name)
       (check-equal? (send name get-text) "my app")
       (check-true (eventually? (λ () (pair? opened))))
       (check-equal? opened (list project-folder))
       (check-equal? (map project-path (known-projects)) (list project-folder)))))

  (test-case "escape stops the creation and goes back to the same search"
    (call-with-form
     (λ (window repo)
       (press! window 'down #:in (send window get-name))
       (press! window #\return #:in (send window get-name))
       (press! window 'escape #:in (send window get-name))
       (sleep/yield 0.1)
       (check-equal? (list opened (known-projects) (directory-list repo)) '(() () ()))
       (check-true (send window is-shown?))
       (check-equal? (send (send window get-search) get-text) "my app"))))

  (test-case "choosing a location, or not"
    (define chosen #f)
    (call-with-form
     #:choose (λ () chosen)
     (λ (window repo)
       (define location (send window get-location))
       (press! window #\o #:command? #t #:in location)
       (check-equal? (send location get-text) repo)
       (set! chosen (find-system-path 'home-dir))
       (press! window #\o #:command? #t #:in location)
       (check-equal? (send location get-text) "~"))))

  (test-case "new projects go next to the current one"
    (call-with-folder
     (λ (folder)
       (define app (build-path folder "app"))
       (call-with-test-preferences
        #:current-project (path->string app)
        (λ ()
          (check-equal? (usual-location) (find-system-path 'home-dir))
          (make-directory app)
          (check-equal? (usual-location) (path->directory-path folder))))))))
