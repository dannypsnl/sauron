#lang racket/gui

(provide search-bar%)

(require framework
         "keys.rkt"
         "view.rkt"
         (only-in "pattern.rkt" query-case? query-regexp? query-text query-words?)
         "../drawing/field.rkt"
         "../drawing/mixin.rkt"
         "../drawing/pane.rkt"
         "../drawing/shortcut.rkt"
         "../overlay.rkt")

(define case-preference 'framework:case-sensitive-search?)
(define-values (box-left text-left least-field) (values 8 16 140))

(define search-bar%
  (class (drawing-mixin vertical-panel%)
    (init-field search leave!)
    (super-new [stretchable-height #f])
    (inherit open-drawing! add-canvas! redraw! get-parent get-tips)

    (define canvas #f)
    (define content (new horizontal-panel% [parent this] [stretchable-height #f]))
    (define fields
      (new vertical-panel% [parent content] [min-width least-field] [stretchable-height #f]))
    (define asked
      (new field-editor% [placeholder "Find"]
           [on-edit (λ () (send search ask! #:text (send asked get-text)))]))
    (define asked-canvas
      (new row-canvas% [parent fields] [editor asked] [field-height one-row]
           [min-height one-row] [stretchable-height #f]))
    (define pane
      (new search-pane% [search search] [act! (λ (value) (act! value))] [redraw (λ () (search-changed!))]))
    (define/public (get-pane) pane)
    (define/public (get-field-editor) asked)

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas (add-canvas! content pane #:takes-focus? #f))
      (send canvas min-width least-width)
      (send canvas min-height one-row))

    (define/public (search-changed!) (redraw! canvas))
    (define (follow-case! _name case?) (send search ask! #:case? case?))
    (preferences:add-callback case-preference follow-case! #t)
    (send search ask! #:case? (preferences:get case-preference))

    (define/public (shown?) (and (memq this (send (get-parent) get-children)) #t))
    (define/public (show! on?)
      (send (get-parent) change-children
            (λ (children)
              (define others (remq this children))
              (if on? (list* (first others) this (rest others)) others)))
      (if on? (open-drawing!) (send (get-tips) point-at! #f #f)))
    (define/public (look-for! selected)
      (send asked fill! (if (query-regexp? (send search get-query)) (regexp-quote selected) selected)))
    (define/public (focus-field!)
      (send asked select-all)
      (send asked-canvas focus))
    (define/public (focused?) (send asked-canvas has-focus?))

    (define/public (act! value)
      (define asked-now (send search get-query))
      (case value
        [(case) (preferences:set case-preference (not (query-case? asked-now)))]
        [(words) (send search ask! #:words? (not (query-words? asked-now)))]
        [(regexp) (send search ask! #:regexp? (not (query-regexp? asked-now)))]
        [(next) (send search step! 'forward)]
        [(previous) (send search step! 'backward)]
        [(close) (leave!)])
      (search-changed!))

    (define/override (on-subwindow-char receiver event)
      (define value
        (for/first ([(key value) (in-dict keys)] #:when (pressed? key event)) value))
      (cond
        [value (act! value) #t]
        [else (super on-subwindow-char receiver event)]))))

(define keys
  (list (cons enter-key 'next)
        (cons shift+enter-key 'previous)
        (cons leave-key 'close)
        (cons case-key 'case)
        (cons words-key 'words)
        (cons regexp-key 'regexp)))

(define search-pane%
  (class pane%
    (init-field search act!)
    (super-new)
    (inherit-field type width height hovered)
    (define/override (viewport+content) (values 0 0))
    (define/override (view)
      (define asked (send search get-query))
      (search-view type width height
                   #:case? (query-case? asked) #:words? (query-words? asked) #:regexp? (query-regexp? asked)
                   #:trouble (send search get-trouble) #:asked? (non-empty-string? (query-text asked))
                   #:index (send search get-index) #:count (vector-length (send search get-matches))
                   #:hovered hovered))
    (define/override (activate! value) (act! value))))

(define row-canvas%
  (class field-canvas%
    (inherit get-dc get-client-size horizontal-inset)
    (super-new)
    (horizontal-inset text-left)

    (define/override (on-paint)
      (super on-paint)
      (define-values (width height) (get-client-size))
      (define dc (get-dc))
      (define edge (new dc-path%))
      (send edge rounded-rectangle box-left box-top (+ width 20) box-height box-radius)
      (send edge rounded-rectangle (add1 box-left) (add1 box-top) (+ width 20) (- box-height 2) (sub1 box-radius))
      (call-restoring-dc dc
        (λ ()
          (send dc set-smoothing 'smoothed)
          (send dc set-pen "black" 1 'transparent)
          (send dc set-brush (mix (background-color) (text-color) 0.15) 'solid)
          (send dc draw-path edge 0 0 'odd-even)
          (send dc draw-rectangle 0 (sub1 height) width 1))))))
