#lang racket/base

(provide tree-pane%)

(require racket/class
         racket/math
         racket/string
         "entries.rkt"
         "model.rkt"
         "view.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "../drawing/shortcut.rkt"
         "../project/shortcuts.rkt")

(define tree-pane%
  (class pane%
    (init-field model switch-project! [before-press! (λ () #t)])
    (inherit-field type width height hovered pressed scroll shown-scroll redraw)
    (inherit scroll-to!)
    (super-new)

    (field [activity #f] [trouble #f])
    (define/public (show-activity! text)
      (set! activity text)
      (redraw))
    (define/public (show-trouble! text)
      (set! trouble text)
      (redraw))

    (define/override (viewport+content)
      (tree-extent type (length (get-field rows model)) height))
    (define/override (view)
      (define root (get-field root model))
      (tree-view type width height
                 #:activity activity
                 #:rows (get-field rows model) #:selected (send model selected-index)
                 #:searching? (send model searching?)
                 #:naming (send model naming-index) #:trouble trouble
                 #:message (message root)
                 #:hovered hovered #:scroll (round shown-scroll)))

    (define/private (message root)
      (cond
        [(pair? (get-field rows model)) #f]
        [(not root) (format "Click here or press ~a to open a project" (shortcut-label toggle-window-key))]
        [(not (directory-exists? root)) "The folder of this project no longer exists"]
        [(send model scanning?) "Searching…"]
        [else (format "No file matches “~a”" (string-trim (get-field typed model)))]))

    (define/public (show-selected!)
      (define index (send model selected-index))
      (when (and type index)
        (define-values (viewport _content) (viewport+content))
        (scroll-to! (offset-to-show type index viewport scroll))))

    (define/public (show-name!)
      (define index (send model naming-index))
      (when (and type index)
        (define-values (viewport _content) (viewport+content))
        (scroll-to! (offset-to-show type (add1 index) viewport (min scroll (offset-to-show type index viewport scroll)))
                    #:at-once? #t)))
    (define/public (name-place width)
      (define index (send model naming-index))
      (cond
        [(and type index)
         (define-values (left top box-width)
           (name-box type width index (list-ref (get-field rows model) index) (send model searching?) (round shown-scroll)))
         (map exact-round (list (+ left 1) (+ top 1) (- box-width 2) (- name-height 2)))]
        [else '(0 0 0 0)]))
    (define/override (scroll-by! distance-x distance-y)
      (unless (send model naming-index)
        (super scroll-by! distance-x distance-y)))
    (define/override (press! x y)
      (when (before-press!)
        (super press! x y)))

    (define/public (row-at x y)
      (define value (and type (target-at (view) x y)))
      (and (row? value) value))
    (define/public (ignore-press!) (set! pressed #f))

    (define/override (activate! value)
      (cond
        [(eq? value 'message) (unless (send model searching?) (switch-project!))]
        [(row? value)
         (define pressed-entry (row-entry value))
         (send model select! (entry-path pressed-entry))
         (when (entry-folder? pressed-entry)
           (send model toggle! (entry-path pressed-entry)))]))))
