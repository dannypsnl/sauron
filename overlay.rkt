#lang racket/gui
(provide mix
         background-color
         text-color
         highlight-tint
         plain-character?
         pad-to-show!)
(require framework)

(define (mix from to amount)
  (define (channel get)
    (exact-round (+ (* (- 1 amount) (get from)) (* amount (get to)))))
  (make-color (channel (λ (c) (send c red)))
              (channel (λ (c) (send c green)))
              (channel (λ (c) (send c blue)))))
(define (background-color) (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))
(define (text-color) (color-prefs:lookup-in-color-scheme 'framework:default-text-color))
(define highlight-tint (make-color 70 120 240))

(define (plain-character? event)
  (define key (send event get-key-code))
  (and (char? key)
       (or (char-graphic? key) (char=? key #\space))
       (or (send event get-control+meta-is-altgr)
           (not (or (send event get-meta-down)
                    (send event get-control-down)
                    (and (send event get-alt-down) (not (option-types-characters?))))))))
(define (option-types-characters?)
  (and (eq? (system-type 'os) 'macosx) (not (special-option-key))))

(define (pad-to-show! editor right bottom original-right original-bottom)
  (define-values (pad-left pad-top pad-right pad-bottom) (send editor get-padding))
  (define-values (width height) (values (box 0) (box 0)))
  (send editor get-extent width height)
  (send editor set-padding pad-left pad-top
        (max original-right (- right (- (unbox width) pad-right)))
        (max original-bottom (- bottom (- (unbox height) pad-bottom)))))
