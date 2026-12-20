#lang racket/gui
(provide show-references
         show-not-analyzed)
(require framework
         "../drawing/shortcut.rkt"
         "../drawing/split.rkt"
         "group.rkt"
         "jump.rkt"
         "model.rkt"
         "panes.rkt"
         "place.rkt"
         "preview.rkt"
         "../collect/api.rkt"
         "../drawing/layout.rkt"
         "../theme.rkt")

(define longest-label 200)
(define toggle-window-key (shortcut #\b #:command? #t))

(define content-panel%
  (class split-panel%
    (super-new [narrowest-left 240] [narrowest-right 320])
    (define/override (place-right left width height)
      (list (list left 0 width header-height)
            (list left header-height width (- height header-height))))))

(define references-window%
  (class placed-frame%
    (super-new [label "References"])
    (inherit open-drawing! add-canvas! redraw! redraw-all! focus-on! dismiss!
             get-left-width set-left-width! set-label show)

    (define list-canvas #f)
    (define header-canvas #f)
    (define model (new references-model% [current-text current-text] [on-change (λ () (show-selected!))]))
    (define/public (get-model) model)

    (define content (new content-panel% [parent this] [left-width (get-left-width)]))
    (define preview (new preview%))
    (define/public (get-preview) preview)
    (define preview-canvas
      (new themed-editor-canvas% [parent content] [editor preview]
           [style '(no-border auto-hscroll auto-vscroll)] [horizontal-inset 0] [vertical-inset 8]))
    (define (show-selected!)
      (send preview show! (get-field shown model))
      (redraw-all!))

    (define list-pane
      (new list-pane% [model model] [redraw (λ () (redraw! list-canvas))]
           [resize (λ (x)
                     (send content resize! x)
                     (set-left-width! (send content get-left-width)))]))
    (define header-pane (new code-header-pane% [model model] [redraw (λ () (redraw! header-canvas))]))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! list-canvas
            (add-canvas! content list-pane
                         #:on-double-click (λ (_x _y) (when (reference? (get-field pressed list-pane)) (jump!)))))
      (set! header-canvas (add-canvas! content header-pane))
      (send content change-children (λ (_) (list list-canvas header-canvas preview-canvas))))

    (define/public (present! title detail groups note)
      (define label (format "References: ~a" title))
      (set-label (substring label 0 (min longest-label (string-length label))))
      (open-drawing!)
      (send model present! title detail groups note)
      (send list-pane show-from-start!)
      (show #t)
      (focus-on! list-canvas))

    (define (jump!)
      (define selected (get-field selected model))
      (when selected
        (send model select! selected)
        (jump-to selected)))

    (define/override (press-key! _receiver event)
      (define (press action) (action) #t)
      (case (send event get-key-code)
        [(up) (press (λ () (send list-pane move! -1)))]
        [(down) (press (λ () (send list-pane move! 1)))]
        [(#\return numpad-enter) (press jump!)]
        [else (and (pressed? toggle-window-key event) (press (λ () (dismiss!))))]))))

(define window #f)
(define window-class (make-parameter references-window%))
(define (open-window)
  (unless window
    (set! window (new (window-class))))
  window)

(define (counted count thing)
  (format "~a ~a~a" count thing (if (= count 1) "" "s")))

(define (show-references path id)
  (define unfinished (unfinished-count))
  (define groups
    (group-references (references-to path id)
                      #:current-text current-text
                      #:project (preferences:get 'current-project)
                      #:first-file path))
  (define count (for/sum ([group (in-list groups)]) (length (file-group-references group))))
  (send (open-window) present!
        (format "~a" id)
        (string-append (format "~a in ~a" (counted count "reference") (counted (length groups) "file"))
                       (if (zero? unfinished) "" (format ", ~a still to analyze" (counted unfinished "file"))))
        groups
        (and (null? groups) (if (zero? unfinished) "No references found" "No references found yet"))))

(define (show-not-analyzed path)
  (define-values (_directory name _directory?) (split-path path))
  (send (open-window) present!
        (path->string name) #f '() "Not analyzed yet, try again in a moment"))

(module+ main
  (require compiler/module-suffix
           "../test-preferences.rkt")
  (isolate-preferences! #:except look-of-drracket?)
  (color-prefs:register-info-based-color-schemes)
  (define project (normalize-path (make-temporary-directory "shapes~a")))
  (void (plumber-add-flush! (current-plumber)
                            (λ (_) (delete-directory/files project #:must-exist? #f))))
  (preferences:set-default 'current-project (path->string project) path-string?)

  (define (project-file name . lines)
    (define path (build-path project name))
    (display-lines-to-file lines path)
    path)
  (define shapes
    (project-file "shapes.rkt"
                  "#lang racket/base"
                  "(provide area scale)"
                  ""
                  "(define (area width height)"
                  "  (* width height))"
                  ""
                  "(define (scale factor width height)"
                  "  (area (* factor width) (* factor height)))"))
  (define files
    (list shapes
          (project-file "garden.rkt"
                        "#lang racket/base"
                        "(require \"shapes.rkt\")"
                        ""
                        "(define lawn (area 12 8))"
                        "(define pond (scale 1/2 4 6))"
                        "(define (path-area area) (+ area 1))"
                        "(printf \"to mow: ~a\\n\" (- lawn pond (area 1 8)))")
          (project-file "房間.rkt"
                        "#lang racket/base"
                        "(require \"shapes.rkt\")"
                        ""
                        "(define 客廳 (area 5 4))"
                        "(printf \"客廳 ~a，陽台 ~a\\n\" 客廳 (area 3 1))")))

  (define how-to "Put the cursor on area or scale where it is defined and press cmd+b")
  (define editor-frame%
    (class frame:text%
      (inherit get-area-container get-editor)
      (super-new [width 620] [height 360])
      (define hint (new message% [parent (get-area-container)] [label how-to] [auto-resize #t]))
      (send (get-area-container) change-children (λ (children) (cons hint (remq hint children))))
      (define/override (get-editor%) racket:text%)
      (define/public (find-matching-tab _path) this)
      (define/public (get-defs) (get-editor))
      (define/override (on-subwindow-char receiver event)
        (define command? (if (eq? (system-type 'os) 'macosx)
                             (send event get-meta-down)
                             (send event get-control-down)))
        (cond
          [(and command? (eqv? (send event get-key-code) #\b))
           (define path (normalize-path (send (get-editor) get-filename)))
           (define id (get-def path (send (get-editor) get-start-position)))
           (send hint set-label (if id how-to "This is not a definition, DrRacket would jump to it"))
           (when id (show-references path id))
           #t]
          [else (super on-subwindow-char receiver event)]))))

  (define frame (new editor-frame% [filename shapes]))
  (define definitions (send frame get-editor))
  (handler:insert-format-handler "racket"
                                 (λ (path) (regexp-match? (get-module-suffix-regexp) path))
                                 (λ (path)
                                   (send definitions load-file path)
                                   (send frame set-label (path->string (file-name-from-path path)))
                                   (send frame show #t)
                                   frame))
  (for-each await-record files)
  (send definitions set-position
        (caar (regexp-match-positions #rx"area width" (send definitions get-text))))
  (send frame show #t))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define directory (normalize-path (make-temporary-directory)))
  (preferences:set-default 'current-project (path->string directory) path-string?)
  (define opened '())
  (handler:insert-format-handler "test" (λ (_) #t)
                                 (λ (path) (set! opened (cons path opened)) #f))

  (define hidden-window%
    (class references-window%
      (super-new)
      (define shown? #f)
      (define/override (show on?) (set! shown? on?))
      (define/override (is-shown?) shown?)))
  (window-class hidden-window%)

  (define (file name . lines)
    (define path (build-path directory name))
    (display-lines-to-file lines path #:exists 'truncate)
    path)
  (define defining
    (file "defining.rkt"
          "#lang racket/base" "(provide x unused)" "(define x 1)" "(define unused 2)"
          "(define (f x) (define y x) (+ x y))" "(f x)"))
  (define using
    (file "using.rkt" "#lang racket/base" "\"中文\"" "(require \"defining.rkt\")" "x" "(list x)"))
  (for ([path (list defining using)]) (await-record path))

  (define (press key [command? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (send window on-subwindow-char window
          (new key-event% [key-code key]
               [meta-down (and command? mac?)] [control-down (and command? (not mac?))])))
  (define (of-model get) (get (send window get-model)))
  (define (header) (of-model (λ (model) (list (get-field title model) (get-field detail model)))))
  (define (selected)
    (define r (of-model (λ (model) (get-field selected model))))
    (and r (format "~a: ~a" (add1 (reference-line r)) (reference-text r))))
  (define (shown) (of-model (λ (model) (get-field shown model))))
  (define (previewed)
    (match (and (shown) (code-selected (shown)))
      [(mark start (? values end))
       (define preview (send window get-preview))
       (format "~a: ~a" (add1 (send preview position-paragraph start)) (send preview get-text start end))]
      [_ #f]))

  (test-case "references of a global in two files, without the locals of the same name"
    (show-references defining 'x)
    (check-equal? (header) '("x" "4 references in 2 files"))
    (define steps
      (for/list ([_ (in-range 5)])
        (begin0 (list (selected) (previewed))
                (press 'down))))
    (check-equal? steps
                  '(("2: (provide x unused)" "2: x")
                    ("6: (f x)" "6: x")
                    ("4: x" "4: x")
                    ("5: (list x)" "5: x")
                    ("5: (list x)" "5: x")))
    (check-equal? opened '()))

  (test-case "every reference in the shown file is marked"
    (show-references defining 'x)
    (check-equal? (length (code-marks (shown))) 2))

  (test-case "enter jumps and leaves the window open, escape and cmd+b close it"
    (press #\return)
    (check-equal? opened (list defining))
    (check-true (send window is-shown?))
    (press 'escape)
    (check-false (send window is-shown?))
    (show-references defining 'x)
    (check-true (send window is-shown?))
    (press #\b #t)
    (check-false (send window is-shown?)))

  (test-case "another name refills the window"
    (show-references defining 'x)
    (define first-window window)
    (show-references defining 'f)
    (check-eq? window first-window)
    (check-equal? (header) '("f" "1 reference in 1 file"))
    (check-equal? (list (selected) (previewed)) '("6: (f x)" "6: f")))

  (test-case "without references, the window says so"
    (show-references using 'nothing)
    (check-equal? (header) '("nothing" "0 references in 0 files"))
    (check-equal? (of-model (λ (model) (get-field note model))) "No references found")
    (check-equal? (list (selected) (shown)) '(#f #f))
    (press 'down)
    (press #\return)
    (check-equal? opened (list defining)))

  (test-case "a file that is not analyzed is said to be so"
    (show-not-analyzed (build-path directory "other.rkt"))
    (check-equal? (send window get-label) "References: other.rkt")
    (check-false (selected)))

  (test-case "a file that changes or is deleted while the window is open"
    (show-references defining 'f)
    (file "defining.rkt" "#lang racket/base" "" "(f x)")
    (press #\return)
    (check-equal? (previewed) "3: f")
    (check-false (code-note (shown)))
    (file "defining.rkt" "#lang racket/base" "" "(f 1)")
    (press #\return)
    (check-false (previewed))
    (check-equal? (code-note (shown)) "This line changed after it was analyzed")
    (delete-file defining)
    (press #\return)
    (check-equal? (code-note (shown)) "This file no longer exists")
    (check-equal? (length opened) 3))

  (send window close-canvases!)
  (delete-directory/files directory))
