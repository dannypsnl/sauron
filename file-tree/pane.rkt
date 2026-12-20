#lang racket/base

(provide tree-pane%)

(require racket/class
         racket/string
         "entries.rkt"
         "model.rkt"
         "view.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "../project/projects.rkt")

(define tree-pane%
  (class pane%
    (init-field model switch-project!)
    (inherit-field type width height hovered pressed scroll shown-scroll redraw)
    (inherit scroll-to!)
    (super-new)

    (field [activity #f])
    (define/public (show-activity! text)
      (set! activity text)
      (redraw))

    (define/override (viewport+content)
      (tree-extent type (length (get-field rows model)) height))
    (define/override (view)
      (define root (get-field root model))
      (tree-view type width height
                 #:project (and root (project-title root)) #:activity activity
                 #:rows (get-field rows model) #:selected (send model selected-index)
                 #:searching? (send model searching?)
                 #:message (message root)
                 #:hovered hovered #:scroll (round shown-scroll)))

    (define/private (message root)
      (cond
        [(pair? (get-field rows model)) #f]
        [(not root) "Click above to open a project"]
        [(not (directory-exists? root)) "The folder of this project no longer exists"]
        [(send model scanning?) "Searching…"]
        [(send model searching?) (format "No file matches “~a”" (string-trim (get-field typed model)))]
        [else "This folder is empty"]))

    (define/public (show-selected!)
      (define index (send model selected-index))
      (when (and type index)
        (define-values (viewport _content) (viewport+content))
        (scroll-to! (offset-to-show type index viewport scroll))))

    (define/public (row-at x y)
      (define value (and type (target-at (view) x y)))
      (and (row? value) value))
    (define/public (ignore-press!) (set! pressed #f))

    (define/override (activate! value)
      (cond
        [(eq? value 'project) (switch-project!)]
        [(row? value)
         (define pressed-entry (row-entry value))
         (send model select! (entry-path pressed-entry))
         (when (entry-folder? pressed-entry)
           (send model toggle! (entry-path pressed-entry)))]))))
