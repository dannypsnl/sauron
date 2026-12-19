#lang racket/gui
(provide show-references
         show-not-analyzed)
(require framework
         "group.rkt"
         "jump.rkt"
         "list.rkt"
         "place.rkt"
         "preview.rkt"
         "../collect/api.rkt"
         "../theme.rkt")

(define longest-label 200)

(define references-window%
  (class placed-frame%
    (super-new [label "References"])
    (inherit get-divided-panel restore-divider! set-label show)

    (define rows (new reference-list%
                      [on-select (λ (r) (preview-reference r))]
                      [on-open (λ (_) (jump))]))
    (define rows-canvas
      (new themed-editor-canvas% [parent (get-divided-panel)] [editor rows] [style '(no-hscroll)]))
    (define preview-panel (new vertical-panel% [parent (get-divided-panel)]))
    (define preview (new preview%))
    (new themed-editor-canvas% [parent preview-panel] [editor preview])
    (define note (new message% [parent preview-panel] [label ""] [auto-resize #t] [style '(deleted)]))
    (restore-divider!)

    (define/public (get-rows) rows)
    (define/public (get-preview) preview)
    (define/public (get-note)
      (and (memq note (send preview-panel get-children)) (send note get-label)))

    (define/public (present title groups message)
      (set-label (substring title 0 (min longest-label (string-length title))))
      (if (empty? groups)
          (send rows show-message message)
          (send rows show-groups groups))
      (show #t)
      (send rows-canvas focus))

    (define/private (preview-reference r)
      (cond
        [r
         (define current (current-text (reference-path r)))
         (define-values (start end found?) (place-in r (or current (reference-analyzed r))))
         (send preview show-text (or current (reference-analyzed r)) start (and found? end))
         (set-note! (cond
                      [(not current) "This file no longer exists"]
                      [(not found?) "This line changed after it was analyzed"]
                      [else #f]))]
        [else
         (send preview show-nothing)
         (set-note! #f)]))
    (define/private (set-note! text)
      (when text (send note set-label text))
      (send preview-panel change-children
            (λ (children)
              (append (remq note children) (if text (list note) '())))))

    (define/private (jump)
      (define r (send rows selected-reference))
      (when r
        (preview-reference r)
        (jump-to r)))

    (define/override (on-subwindow-char receiver event)
      (case (send event get-key-code)
        [(escape) (show #f) #t]
        [(up) (send rows move-selection -1) #t]
        [(down) (send rows move-selection 1) #t]
        [(#\return numpad-enter) (jump) #t]
        [else (super on-subwindow-char receiver event)]))))

(define window #f)
(define window-class (make-parameter references-window%))
(define (open-window)
  (unless (and window (send window is-shown?))
    (set! window (new (window-class))))
  window)

(define (show-references path id)
  (define unfinished (unfinished-count))
  (define groups
    (group-references (references-to path id)
                      #:current-text current-text
                      #:project (preferences:get 'current-project)
                      #:first-file path))
  (define count (for/sum ([group (in-list groups)]) (length (file-group-references group))))
  (define still-analyzing
    (if (zero? unfinished) "" (format ", ~a more files to analyze" unfinished)))
  (send (open-window) present
        (format "References to ~a (~a)~a" id count still-analyzing)
        groups
        (if (zero? unfinished) "No references found" "No references found yet")))

(define (show-not-analyzed path)
  (define-values (_directory name _directory?) (split-path path))
  (send (open-window) present
        (format "References in ~a" name)
        '()
        "Not analyzed yet, try again in a moment"))

(module+ main
  (require compiler/module-suffix
           "../test-preferences.rkt")
  (isolate-preferences!)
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

  (define (press key) (send window on-subwindow-char window (new key-event% [key-code key])))
  (define (selected)
    (define r (send (send window get-rows) selected-reference))
    (and r (format "~a: ~a" (add1 (reference-line r)) (reference-text r))))
  (define (previewed)
    (define preview (send window get-preview))
    (match (send preview marked-range)
      [(cons start end)
       (format "~a: ~a" (add1 (send preview position-paragraph start))
               (send preview get-text start end))]
      [#f #f]))

  (test-case "references of a global in two files, without the locals of the same name"
    (show-references defining 'x)
    (check-equal? (send window get-label) "References to x (4)")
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

  (test-case "enter jumps and leaves the window open, escape closes it"
    (press #\return)
    (check-equal? opened (list using))
    (check-true (send window is-shown?))
    (press 'escape)
    (check-false (send window is-shown?)))

  (test-case "another name refills the window while it is open"
    (show-references defining 'x)
    (define first-window window)
    (show-references defining 'f)
    (check-eq? window first-window)
    (check-equal? (send window get-label) "References to f (1)")
    (check-equal? (list (selected) (previewed)) '("6: (f x)" "6: f")))

  (test-case "without references, the window says so"
    (show-references defining 'unused)
    (check-equal? (send window get-label) "References to unused (1)")
    (show-references using 'nothing)
    (check-equal? (send window get-label) "References to nothing (0)")
    (check-equal? (list (selected) (previewed)) '(#f #f))
    (check-equal? (send (send window get-preview) get-text) "")
    (press 'down)
    (press #\return)
    (check-equal? opened (list using)))

  (test-case "a file that is not analyzed is said to be so"
    (show-not-analyzed (build-path directory "other.rkt"))
    (check-equal? (send window get-label) "References in other.rkt")
    (check-false (selected)))

  (test-case "a file that changes or is deleted while the window is open"
    (show-references defining 'f)
    (file "defining.rkt" "#lang racket/base" "" "(f x)")
    (press #\return)
    (check-equal? (previewed) "3: f")
    (check-false (send window get-note))
    (file "defining.rkt" "#lang racket/base" "" "(f 1)")
    (press #\return)
    (check-false (previewed))
    (check-equal? (send window get-note) "This line changed after it was analyzed")
    (delete-file defining)
    (press #\return)
    (check-equal? (send window get-note) "This file no longer exists")
    (check-equal? (length opened) 3))

  (delete-directory/files directory))
