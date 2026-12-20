#lang racket/base

(provide bar-pane%
         bar-height)

(require racket/class
         "../drawing/layout.rkt"
         "../drawing/pane.rkt")

(define-values (bar-height padding) (values 36 10))

(define choices
  (list (list 'files "Files" (tip "The files of the project" #f))
        (list 'changes "Changes" (tip "Version control: commit, push and pull" #f))))

(define (bar-view type width shown hovered)
  (define middle (/ bar-height 2))
  (define-values (items _right)
    (for/fold ([items '()] [left (- margin 4)]) ([choice (in-list choices)])
      (define-values (value label about) (apply values choice))
      (define button-width (+ (* 2 padding) ((type-measure type) 'ui label)))
      (define background
        (cond [(eq? value shown) 'selected] [(eq? value hovered) 'hovered] [else 'header]))
      (values (append items
                      (list (fill left (- middle 12) button-width 24 5 background)
                            (words (+ left padding) middle label 'ui (if (eq? value shown) 'text 'dim))
                            (tipped left 0 button-width bar-height about)
                            (target left 0 button-width bar-height value)))
              (+ left button-width 4))))
  (append (list (fill 0 0 width bar-height 0 'header)) items (list (separator (sub1 bar-height) width))))

(define bar-pane%
  (class pane%
    (init-field get-shown choose!)
    (inherit-field type width hovered)
    (super-new)
    (define/override (viewport+content) (values 0 0))
    (define/override (view) (bar-view type width (get-shown) hovered))
    (define/override (activate! value) (choose! value))))
