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
