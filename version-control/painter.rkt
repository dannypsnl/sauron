#lang racket/gui

(provide painter%)

(require framework
         (prefix-in sk: skia)
         sauron/overlay
         sauron/version-control/layout
         sauron/version-control/writer)

(define (current-colors)
  (define background (background-color))
  (define (toward color amount) (mix background color amount))
  (define (faded amount) (toward (text-color) amount))
  (define dark? (< (+ (send background red) (send background green) (send background blue)) 384))
  (define (either light dark) (apply make-color (if dark? dark light)))
  (define-values (green red) (values (either '(30 125 50) '(125 200 130)) (either '(200 40 40) '(240 125 125))))
  (hasheq 'background background
          'header (popup-background-color)
          'border (faded 0.15)
          'text (text-color)
          'dim (faded 0.65)
          'faint (faded 0.4)
          'hovered (faded 0.07)
          'selected (popup-selected-color)
          'disabled (faded 0.08)
          'accent highlight-tint
          'accent-hovered (mix highlight-tint (make-color 0 0 0) 0.15)
          'accent-text (either '(40 90 210) '(130 170 255))
          'on-accent (make-color 255 255 255)
          'thumb (faded 0.25)
          'thumb-hovered (faded 0.45)
          'added green
          'deleted red
          'danger red
          'modified (either '(150 100 0) '(225 180 85))
          'renamed (either '(30 95 190) '(125 175 245))
          'conflict (either '(175 80 0) '(240 155 75))
          'added-tint (toward green 0.14)
          'removed-tint (toward red 0.14)))

(define (current-fonts)
  (define (choice font fallback #:smaller [smaller 0] #:weight [weight 'normal])
    (font-choice (or (send font get-face) fallback) (- (send font get-size #t) smaller) weight))
  (define code-font
    (send (send (editor:get-standard-style-list) find-named-style "Standard") get-font))
  (hasheq 'ui (choice normal-control-font "Sans")
          'bold (choice normal-control-font "Sans" #:weight 'semi-bold)
          'letter (choice normal-control-font "Sans" #:smaller 1 #:weight 'semi-bold)
          'small (choice normal-control-font "Sans" #:smaller 2)
          'code (choice code-font "Monospace")))

(define painter%
  (class object%
    (super-new)
    (define writer (new writer% [choices (current-fonts)]))
    (define colors
      (for/hasheq ([(name color) (in-hash (current-colors))])
        (values name (sk:rgba (send color red) (send color green) (send color blue) 255))))
    (define paints
      (for/hasheq ([(name color) (in-hash colors)])
        (values name (sk:make-paint #:color color))))
    (define (make-stroke name width)
      (sk:make-paint #:color (hash-ref colors name) #:style 'stroke #:stroke-width width #:cap 'round))
    (define outline (make-stroke 'faint 1.2))
    (define mark (make-stroke 'on-accent 1.8))

    (define/public (get-type)
      (type (λ (font text) (send writer measure font text))
            (λ (font) (send writer line-height font))))

    (define/public (paint! canvas items)
      (for ([item (in-list items)])
        (match item
          [(fill x y width height 0 color)
           (sk:draw-rect! canvas x y width height (hash-ref paints color))]
          [(fill x y width height radius color)
           (sk:draw-rounded-rect! canvas x y width height radius radius (hash-ref paints color))]
          [(words x middle text font color)
           (send writer write! canvas font text x middle (hash-ref paints color))]
          [(checkbox x middle size staged) (paint-checkbox canvas x (- middle (/ size 2)) size staged)]
          [(clip x y width height inner)
           (sk:canvas-save! canvas)
           (sk:canvas-clip-rect! canvas x y width height)
           (paint! canvas inner)
           (sk:canvas-restore! canvas)]
          [(? target?) (void)])))

    (define/private (paint-checkbox canvas x y size staged)
      (define (at share) (* size share))
      (define (line from-x from-y to-x to-y)
        (sk:draw-line! canvas (+ x (at from-x)) (+ y (at from-y)) (+ x (at to-x)) (+ y (at to-y)) mark))
      (cond
        [(eq? staged 'none)
         (sk:draw-rounded-rect! canvas (+ x 0.6) (+ y 0.6) (- size 1.2) (- size 1.2) 3 3 outline)]
        [else
         (sk:draw-rounded-rect! canvas x y size size 3 3 (hash-ref paints 'accent))
         (cond
           [(eq? staged 'part) (line 0.27 0.5 0.73 0.5)]
           [else
            (line 0.24 0.52 0.42 0.7)
            (line 0.42 0.7 0.76 0.32)])]))

    (define/public (close!)
      (send writer close!)
      (for-each sk:skia-close! (list* outline mark (hash-values paints))))))

(module+ test
  (require rackunit
           sauron/version-control/changes-view
           sauron/version-control/diff
           sauron/version-control/model
           sauron/version-control/page-view
           sauron/version-control/parse-git
           sauron/version-control/repository
           "test-repository.rkt")

  (define (call-with-scheme dark? use)
    (call-with-repository
     (λ ()
       (define before (preferences:get 'framework:white-on-black-mode?))
       (dynamic-wind
        (λ () (preferences:set 'framework:white-on-black-mode? dark?))
        use
        (λ () (preferences:set 'framework:white-on-black-mode? before))))))

  (define (paint items)
    (define painter (new painter%))
    (begin0
      (sk:with-skia ([surface (sk:make-surface 400 400)])
        (send painter paint! (sk:surface-canvas surface) (if (procedure? items) (items (send painter get-type)) items))
        (sk:surface->rgba-bytes surface))
      (send painter close!)))
  (define (pixel pixels x y)
    (bytes->list (subbytes pixels (* 4 (+ x (* y 400))) (+ 3 (* 4 (+ x (* y 400)))))))

  (define changes
    (for/list ([kind '(added modified deleted renamed conflict)] [staged '(all part none all none)])
      (change kind staged (format "folder/~a" kind) (and (eq? kind 'renamed) "old"))))
  (define (changes-in type)
    (changes-view type 400 400
                  #:branch (branch "main" #f #t "origin/main" "origin/main" (list (commit "a" "b" "c")) '())
                  #:changes changes #:staged 'part #:selected (first changes) #:shown 'diff
                  #:status '(failed . "Commit failed") #:hovered 'incoming #:scroll 0))
  (define ((page-in row) type)
    (page-view type 400 400 (page "key" "title" "detail" (action "Push" #t) (vector row) #f)
               #:hovered 'go-ahead #:scroll 0 #:scroll-x 0))

  (for ([dark? '(#t #f)])
    (test-case (format "everything that is laid out can be painted ~a" (if dark? "dark" "light"))
      (call-with-scheme dark?
        (λ ()
          (for ([view (list* changes-in
                             (λ (type) (footer-view type 400 #:any? #t #:staged-count 1 #:committable? #f #:hovered #f))
                             (page-in (commit "abc" "subject" "origin"))
                             (for/list ([kind '(context added removed hunk remark)])
                               (page-in (diff-line kind 1 1 "中文 text"))))])
            (check-true (> (length (remove-duplicates (for/list ([x 400]) (pixel (paint view) x 19)))) 1)))))))

  (test-case "the colors follow the color scheme"
    (define (background-of dark?)
      (call-with-scheme dark? (λ () (apply + (pixel (paint (list (fill 0 0 400 400 0 'background))) 200 200)))))
    (check-true (< (background-of #t) 200))
    (check-true (> (background-of #f) 600)))

  (test-case "what is clipped stays inside, the next items are not clipped"
    (call-with-scheme #f
      (λ ()
        (define pixels
          (paint (list (fill 0 0 400 400 0 'background)
                       (clip 0 0 100 100 (list (fill 0 0 400 400 0 'accent)))
                       (fill 300 300 50 50 0 'accent))))
        (check-equal? (pixel pixels 50 50) '(70 120 240))
        (check-equal? (pixel pixels 320 320) '(70 120 240))
        (check-not-equal? (pixel pixels 200 200) '(70 120 240)))))

  (test-case "checkboxes tell all, part and none apart"
    (define boxes
      (for/list ([staged '(all part none)])
        (paint (list (fill 0 0 400 400 0 'background) (checkbox 10 20 14 staged)))))
    (check-equal? (length (remove-duplicates boxes)) 3)))
