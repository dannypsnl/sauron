#lang racket/gui

(provide file-tree-panel%)

(require framework/preferences
         "entries.rkt"
         "model.rkt"
         "pane.rkt"
         "../drawing/field.rkt"
         "../drawing/mixin.rkt"
         "../drawing/shortcut.rkt"
         "../path/renamer.rkt"
         "../version-control/dialog.rkt")

(define search-height 40)
(define open-key (shortcut #\return))
(define leave-key (shortcut 'escape))
(define rename-key (shortcut 'f2))

(define (ask-name parent title name valid?)
  (get-text-from-user title "Name:" parent name #:validate valid?))

(define file-tree-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field open-file switch-project! leave! get-editors
                [choose-name ask-name])
    (super-new)
    (inherit open-drawing! add-canvas! redraw! close-canvases! get-top-level-window)

    (define canvas #f)
    (define content (new vertical-panel% [parent this]))
    (define search
      (new field-editor% [placeholder "Search files"]
           [on-edit (λ ()
                      (send tree search! (send search get-line))
                      (send pane show-selected!))]))
    (define search-canvas
      (new field-canvas% [parent content] [editor search] [field-height search-height]
           [min-height search-height] [stretchable-height #f]))
    (define tree
      (new tree% [post (λ (event) (queue-callback event #f))]
           [on-change (λ () (redraw! canvas))]))
    (define pane
      (new tree-pane% [model tree] [switch-project! switch-project!] [redraw (λ () (redraw! canvas))]))
    (define/public (get-tree) tree)
    (define/public (get-search) search)
    (define/public (get-pane) pane)

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas
            (add-canvas! content pane #:takes-focus? #f
                         #:on-double-click (λ (x y) (open-at! x y))
                         #:on-right-click (λ (x y) (show-menu! x y)))))

    (define/public (open!)
      (open-drawing!)
      (send tree start!))
    (define/public (follow! path)
      (send tree follow! path)
      (send pane show-selected!))
    (define/public (rest!) (send tree stop!))
    (define/public (close!)
      (rest!)
      (close-canvases!))

    (define (open-at! x y)
      (define shown (send pane row-at x y))
      (when shown
        (send pane ignore-press!)
        (unless (entry-folder? (row-entry shown))
          (open-text! (entry-path (row-entry shown))))))
    (define (open-selected!)
      (define shown (send tree selected-row))
      (when shown
        (define path (entry-path (row-entry shown)))
        (if (entry-folder? (row-entry shown))
            (send tree toggle! path)
            (open-text! path))))
    (define (open-text! path)
      (if (text-file? path)
          (open-file path)
          (tell "Open" (format "~a is not a text file." (file-name-from-path path)))))

    (define (show-menu! x y)
      (define shown (send pane row-at x y))
      (when (get-field root tree)
        (send tree select! (and shown (entry-path (row-entry shown))))
        (send canvas popup-menu (menu-for (and shown (row-entry shown))) x y)))
    (define/public (menu-for chosen)
      (define menu (new popup-menu%))
      (define (add! label action)
        (new menu-item% [parent menu] [label label] [callback (λ (_item _event) (action))]))
      (add! "New File…" (λ () (create! "New File" create-file!)))
      (add! "New Folder…" (λ () (create! "New Folder" make-directory)))
      (define project? (or (not chosen) (project-itself? chosen)))
      (unless project?
        (new separator-menu-item% [parent menu])
        (add! "Rename…" (λ () (rename! (entry-path chosen))))
        (add! "Delete…" (λ () (delete! chosen))))
      (when (or project? (entry-folder? chosen))
        (new separator-menu-item% [parent menu]))
      (cond
        [project? (add! "Switch Project…" switch-project!)]
        [(entry-folder? chosen)
         (add! "Set as Current Project"
               (λ () (preferences:set 'current-project (path->string (entry-path chosen)))))])
      menu)

    (define (tell title message)
      ((current-message-box) title message "OK" #f #f (get-top-level-window) '(default=1 caution)))
    (define (attempt title action)
      (with-handlers ([exn:fail:filesystem? (λ (e) (tell title (exn-message e)) #f)])
        (action)
        #t))

    (define (create! title make!)
      (define folder (send tree chosen-folder))
      (define name (choose-name (get-top-level-window) title "" (λ (name) (usable-name? folder name))))
      (when name
        (define path (build-path folder name))
        (when (attempt title (λ () (make! path)))
          (send search fill! "")
          (send tree reveal! path)
          (send pane show-selected!)
          (when (file-exists? path)
            (open-file path)))))

    (define (project-itself? chosen)
      (equal? (entry-path chosen) (get-field root tree)))
    (define (rename-selected!)
      (define shown (send tree selected-row))
      (unless (or (not shown) (project-itself? (row-entry shown)))
        (rename! (entry-path (row-entry shown)))))
    (define (rename! path)
      (define-values (folder old-name _folder?) (split-path path))
      (define old (path->string old-name))
      (define name
        (choose-name (get-top-level-window) "Rename" old
                     (λ (name) (or (string-ci=? name old) (usable-name? folder name)))))
      (when (and name (not (string=? name old)) (not (get-field activity pane)))
        (define new-path (build-path folder name))
        (send pane show-activity! "Renaming…")
        (rename-updating-requires!
         path new-path
         #:project (get-field root tree) #:get-editors get-editors #:post queue-callback
         #:done (λ (missed)
                  (send pane show-activity! #f)
                  (send tree moved! path new-path)
                  (unless (null? missed)
                    (tell "Rename" (format "Some requires of ~a could not be updated in:\n\n~a" old
                                           (string-join (map path->string missed) "\n")))))
         #:failed (λ (reason)
                    (send pane show-activity! #f)
                    (tell "Rename" reason)))))

    (define (delete! chosen)
      (define path (entry-path chosen))
      (when (confirm? "Delete"
                      (format "Delete ~a~a?\n\nThis cannot be undone."
                              (path->string (file-name-from-path path))
                              (if (entry-folder? chosen) " and everything in it" ""))
                      "Delete")
        (attempt "Delete" (λ () (delete-directory/files path)))
        (send tree refresh!)))

    (define/override (on-subwindow-char receiver event)
      (define (press action) (action) (send pane show-selected!) #t)
      (define nothing-typed? (not (send tree searching?)))
      (define key
        (and (not (or (send event get-meta-down) (send event get-control-down) (send event get-alt-down)))
             (send event get-key-code)))
      (cond
        [(pressed? open-key event) (press open-selected!)]
        [(pressed? leave-key event) (if nothing-typed? (leave!) (send search fill! "")) #t]
        [(pressed? rename-key event) (press rename-selected!)]
        [(eq? key 'up) (press (λ () (send tree move! -1)))]
        [(eq? key 'down) (press (λ () (send tree move! 1)))]
        [(and nothing-typed? (eq? key 'right)) (press (λ () (send tree step-in!)))]
        [(and nothing-typed? (eq? key 'left)) (press (λ () (send tree step-out!)))]
        [else (super on-subwindow-char receiver event)]))))

(define (create-file! path)
  (call-with-output-file path
    (λ (out)
      (when (path-has-extension? path #".rkt")
        (write-string "#lang racket\n" out)))))

(define (text-file? path)
  (define start
    (with-handlers ([exn:fail:filesystem? (λ (_) #"")])
      (call-with-input-file path (λ (in) (read-bytes 1024 in)))))
  (or (eof-object? start) (not (regexp-match? #rx#"\0" start))))

(define (usable-name? folder name)
  (and (not (string=? (string-trim name) ""))
       (not (regexp-match? #rx"[/\\\0]" name))
       (not (member name '("." "..")))
       (let ([path (build-path folder name)])
         (not (or (file-exists? path) (directory-exists? path) (link-exists? path))))))

(module+ test
  (require racket/file
           rackunit
           "../project/test-support.rkt")

  (define (call-with-panel use #:name [name (λ (_old) (error "no name should be asked"))] . files)
    (call-with-folder
     (λ (folder)
       (define project (normalize-path folder))
       (for ([file (in-list files)])
         (define path (build-path project file))
         (make-parent-directory* path)
         (display-to-file "#lang racket/base\n" path))
       (call-with-test-preferences
        #:current-project (path->string project)
        (λ ()
          (define events '())
          (define (note! . event) (set! events (append events (list event))))
          (define panel
            (new file-tree-panel% [parent (new frame% [label ""])]
                 [open-file (λ (path) (note! 'open (path->string (find-relative-path project path))))]
                 [switch-project! (λ () (note! 'switch))]
                 [leave! (λ () (note! 'leave))]
                 [get-editors (λ () '())]
                 [choose-name (λ (_parent _title old valid?)
                                (define chosen (name old))
                                (and chosen (valid? chosen) chosen))]))
          (send panel open!)
          (use panel project (λ () (begin0 events (set! events '()))))
          (send panel close!))))))
  (define (press! panel . keys)
    (for ([key (in-list keys)])
      (send panel on-subwindow-char (send (send panel get-search) get-canvas) (new key-event% [key-code key]))))
  (define (shown panel)
    (for/list ([r (get-field rows (send panel get-tree))] #:unless (and (zero? (row-depth r)) (row-open? r)))
      (entry-name (row-entry r))))
  (define (choose! panel label)
    (define selected (send (send panel get-tree) selected-row))
    (define item
      (findf (λ (item) (and (is-a? item labelled-menu-item<%>) (equal? (send item get-label) label)))
             (send (send panel menu-for (and selected (row-entry selected))) get-items)))
    (send item command (new control-event% [event-type 'menu])))

  (test-case "the keyboard opens folders and files, escape clears the search before leaving"
    (call-with-panel
     (λ (panel _project events)
       (press! panel 'down 'down #\return 'down #\return)
       (check-equal? (shown panel) '("lib" "one.rkt" "main.rkt"))
       (check-equal? (events) '((open "lib/one.rkt")))
       (send (send panel get-search) fill! "main")
       (check-true (eventually? (λ () (equal? (shown panel) '("main.rkt")))))
       (press! panel #\return 'escape)
       (check-equal? (shown panel) '("lib" "one.rkt" "main.rkt"))
       (check-equal? (events) '((open "main.rkt")))
       (press! panel 'escape)
       (check-equal? (events) '((leave))))
     "lib/one.rkt" "main.rkt"))

  (test-case "a click opens a folder, a double click opens a file and does not close a folder"
    (call-with-panel
     (λ (panel _project events)
       (define pane (send panel get-pane))
       (define canvas (last (send (first (send panel get-children)) get-children)))
       (send pane items (send (send panel get-painter) get-type) 200 400 0)
       (define (row-middle index)
         (for/first ([y (in-range 400)]
                     #:when (equal? (send pane row-at 50 y)
                                    (list-ref (get-field rows (send panel get-tree)) (add1 index))))
           (+ y 5)))
       (define time 0)
       (define (click! index #:times [times 1])
         (define y (row-middle index))
         (set! time (+ time 100000))
         (for ([turn times] #:when #t [kind '(left-down left-up)])
           (send canvas on-event
                 (new mouse-event% [event-type kind] [x 50] [y y] [time-stamp (+ time (* 10 turn))]))))
       (click! 0)
       (check-equal? (shown panel) '("lib" "one.rkt" "main.rkt"))
       (click! 2)
       (check-equal? (events) '())
       (click! 2 #:times 2)
       (check-equal? (events) '((open "main.rkt")))
       (click! 0)
       (click! 0 #:times 2)
       (check-equal? (shown panel) '("lib" "one.rkt" "main.rkt")))
     "lib/one.rkt" "main.rkt"))

  (test-case "a new file goes into the selected folder and is opened"
    (define answer "two.rkt")
    (call-with-panel
     #:name (λ (_old) answer)
     (λ (panel project events)
       (press! panel 'down 'down)
       (choose! panel "New File…")
       (check-equal? (shown panel) '("lib" "one.rkt" "two.rkt"))
       (check-equal? (file->string (build-path project "lib" "two.rkt")) "#lang racket\n")
       (check-equal? (events) '((open "lib/two.rkt")))
       (for ([unusable '("one.rkt" "a/b.rkt" " " "..")])
         (set! answer unusable)
         (choose! panel "New File…"))
       (check-equal? (shown panel) '("lib" "one.rkt" "two.rkt"))
       (set! answer "deep")
       (choose! panel "New Folder…")
       (check-equal? (shown panel) '("lib" "deep" "one.rkt" "two.rkt"))
       (check-equal? (events) '()))
     "lib/one.rkt"))

  (test-case "a renamed file stays selected"
    (call-with-panel
     #:name (λ (old) (string-append "new-" old))
     (λ (panel _project _events)
       (press! panel 'down 'f2 'down 'down 'f2)
       (check-true (eventually? (λ () (equal? (shown panel) '("a.rkt" "new-b.rkt")))))
       (check-equal? (send (send panel get-tree) selected-index) 2)
       (check-false (get-field activity (send panel get-pane))))
     "a.rkt" "b.rkt"))

  (test-case "the project itself is not renamed or deleted from its tree"
    (call-with-panel
     (λ (panel _project events)
       (define (labels)
         (define selected (send (send panel get-tree) selected-row))
         (for/list ([item (send (send panel menu-for (and selected (row-entry selected))) get-items)]
                    #:when (is-a? item labelled-menu-item<%>))
           (send item get-label)))
       (check-equal? (labels) '("New File…" "New Folder…" "Switch Project…"))
       (press! panel 'down)
       (check-equal? (labels) '("New File…" "New Folder…" "Switch Project…"))
       (choose! panel "Switch Project…")
       (check-equal? (events) '((switch)))
       (press! panel 'down)
       (check-equal? (labels) '("New File…" "New Folder…" "Rename…" "Delete…" "Set as Current Project")))
     "lib/one.rkt"))

  (test-case "deleting asks first"
    (call-with-panel
     (λ (panel _project _events)
       (press! panel 'down 'down)
       (define (delete! answer)
         (parameterize ([current-message-box (λ _ answer)])
           (choose! panel "Delete…")))
       (delete! 2)
       (check-equal? (shown panel) '("lib" "main.rkt"))
       (delete! 1)
       (check-equal? (shown panel) '("main.rkt")))
     "lib/one.rkt" "main.rkt"))

  (test-case "a file that is not text is not opened"
    (call-with-panel
     (λ (panel project events)
       (display-to-file #"\211PNG\0" (build-path project "logo.png"))
       (send (send panel get-tree) refresh!)
       (define told #f)
       (parameterize ([current-message-box (λ (_title message . _) (set! told message) 1)])
         (press! panel 'down 'down #\return))
       (check-equal? told "logo.png is not a text file.")
       (check-equal? (events) '()))))

  (test-case "the file of the current tab is brought into view"
    (define names (for/list ([index 60]) (format "file-~a.rkt" (+ 100 index))))
    (apply call-with-panel
           (λ (panel project _events)
             (define pane (send panel get-pane))
             (define tree (send panel get-tree))
             (define (in-view? name)
               (for ([frame 40])
                 (send pane items (send (send panel get-painter) get-type) 200 400 (* 100 frame)))
               (for/or ([y 400])
                 (define shown (send pane row-at 50 y))
                 (and shown (equal? (entry-name (row-entry shown)) name))))
             (check-false (in-view? (last names)))
             (send panel follow! (build-path project (last names)))
             (check-true (in-view? (last names)))
             (check-equal? (entry-name (row-entry (send tree selected-row))) (last names)))
           names)))
