#lang racket/gui

(provide painter%)

(require framework
         (prefix-in sk: skia)
         "../editor/coloring.rkt"
         "../overlay.rkt"
         "icons.rkt"
         "layout.rkt"
         "writer.rkt")

(define (current-colors)
  (define background (background-color))
  (define (toward color amount) (mix background color amount))
  (define (faded amount) (toward (text-color) amount))
  (define dark? (< (+ (send background red) (send background green) (send background blue)) 384))
  (define (either light dark) (apply make-color (if dark? dark light)))
  (define-values (green red) (values (either '(30 125 50) '(125 200 130)) (either '(200 40 40) '(240 125 125))))
  (apply hasheq
          'background background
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
          'removed-tint (toward red 0.14)
          'match (match-color)
          'other-match (other-match-color)
          (code-colors background)))

(define (code-colors background)
  (define styles (new style-list%))
  (define (faded color) (and color (mix background color 0.5)))
  (append*
   (for/list ([kind (in-list code-kinds)])
     (define-values (color backing) (code-color styles kind))
     (define-values (name name-in-comment) (names-of kind))
     (list name color (backing-of name) backing
           name-in-comment (faded color) (backing-of name-in-comment) (faded backing)))))

(define (code-color styles kind)
  (define found
    (color-prefs:lookup-in-color-scheme (string->symbol (format "framework:syntax-color:scheme:~a" kind))))
  (cond
    [(is-a? found color%) (values found #f)]
    [else
     (define style (send styles find-or-create-style (send styles basic-style) found))
     (values (send style get-foreground)
             (and (not (send style get-transparent-text-backing)) (send style get-background)))]))

(define (current-fonts)
  (define (choice font fallback #:smaller [smaller 0] #:weight [weight 'normal])
    (font-choice (or (send font get-face) fallback) (- (send font get-size #t) smaller) weight))
  (define code-font
    (send (send (editor:get-standard-style-list) find-named-style "Standard") get-font))
  (hasheq 'ui (choice normal-control-font "Sans")
          'bold (choice normal-control-font "Sans" #:weight 'semi-bold)
          'letter (choice normal-control-font "Sans" #:smaller 1 #:weight 'semi-bold)
          'small (choice normal-control-font "Sans" #:smaller 2)
          'code (choice code-font "Monospace")
          'code-bold (choice code-font "Monospace" #:weight 'bold)))

(define most-mixed-paints 1024)

(define painter%
  (class object%
    (super-new)
    (define writer (new writer% [choices (current-fonts)]))
    (define colors
      (for/hasheq ([(name color) (in-hash (current-colors))])
        (values name (and color (sk:rgba (send color red) (send color green) (send color blue) 255)))))
    (define paints
      (for/hasheq ([(name color) (in-hash colors)] #:when color)
        (values name (sk:make-paint #:color color))))
    (define mixed-paints (make-hash))
    (define/private (paint-of color)
      (cond
        [(symbol? color) (hash-ref paints color)]
        [(hash-ref mixed-paints color #f)]
        [else
         (when (>= (hash-count mixed-paints) most-mixed-paints)
           (forget-mixed-paints!))
         (define paint (sk:make-paint #:color (sk:rgba (first color) (second color) (third color) 255)))
         (hash-set! mixed-paints color paint)
         paint]))
    (define/private (forget-mixed-paints!)
      (for-each sk:skia-close! (hash-values mixed-paints))
      (hash-clear! mixed-paints))
    (define (make-stroke name width)
      (sk:make-paint #:color (hash-ref colors name) #:style 'stroke #:stroke-width width #:cap 'round))
    (define outline (make-stroke 'faint 1.2))
    (define mark (make-stroke 'on-accent 1.8))
    (define lit (make-stroke 'accent-text 1.2))
    (define icons (new icons% [line (make-stroke 'dim 1.2)] [fill (hash-ref paints 'dim)]))

    (define/public (get-type)
      (type (λ (font text) (send writer measure font text))
            (λ (font) (send writer line-height font))))

    (define/public (paint! canvas items)
      (for ([item (in-list items)])
        (match item
          [(fill _ _ _ _ _ color) #:when (not (hash-ref colors color #t)) (void)]
          [(fill x y width height 0 color)
           (sk:draw-rect! canvas x y width height (paint-of color))]
          [(fill x y width height radius color)
           (sk:draw-rounded-rect! canvas x y width height radius radius (paint-of color))]
          [(words x middle text font color)
           (send writer write! canvas font text x middle (paint-of color))]
          [(checkbox x middle size staged) (paint-checkbox canvas x (- middle (/ size 2)) size staged)]
          [(lit-icon x middle size kind) (send icons draw! canvas kind x (- middle (/ size 2)) size #:line lit)]
          [(icon x middle size kind) (send icons draw! canvas kind x (- middle (/ size 2)) size)]
          [(clip x y width height inner)
           (sk:canvas-save! canvas)
           (sk:canvas-clip-rect! canvas x y width height)
           (paint! canvas inner)
           (sk:canvas-restore! canvas)]
          [(or (? target?) (? tipped?)) (void)])))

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
      (send icons close!)
      (forget-mixed-paints!)
      (for-each sk:skia-close! (list* outline mark lit (hash-values paints))))))

(module+ test
  (require rackunit
           "../test-preferences.rkt"
           "../version-control/branch-view.rkt"
           "../version-control/changes-view.rkt"
           "../version-control/diff.rkt"
           "../version-control/model.rkt"
           "../version-control/page-view.rkt"
           "../version-control/parse-git.rkt"
           "../version-control/repository.rkt"
           "../version-control/test-repository.rkt")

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
                  #:changes changes #:staged 'part #:selected (first changes) #:hovered 'all #:scroll 0
                  #:why-empty #f #:can-initialize? #f))
  (define (branch-in type)
    (branch-view type 400 #:branch (branch "main" #f #t "origin/main" "origin/main" (list (commit "a" "b" "c")) '())
                 #:shown 'diff #:status '(failed . "Commit failed") #:hovered 'branch))
  (define ((page-in row) type)
    (page-view type 400 400 (page "key" "title" "detail" (action "Push" #t) (vector row) #f)
               #:hovered 'go-ahead #:scroll 0 #:scroll-x 0))

  (for ([dark? '(#t #f)])
    (test-case (format "everything that is laid out can be painted ~a" (if dark? "dark" "light"))
      (call-with-scheme dark?
        (λ ()
          (for ([view (list* changes-in branch-in
                             (λ (type) (footer-view type 400 #:any? #t #:committable? #f #:hovered #f))
                             (page-in (commit "abc" "subject" "origin"))
                             (for/list ([kind '(context added removed hunk remark)])
                               (page-in (diff-line kind 1 1 "中文 text"))))])
            (define pixels (paint view))
            (check-true (> (length (remove-duplicates (for/list ([x 400]) (pixel pixels x 19)))) 1)))))))

  (test-case "a background that the color scheme gives to code is painted"
    (isolate-preferences!)
    (define on-yellow (make-object style-delta%))
    (send on-yellow set-delta-background (make-color 255 250 188))
    (color-prefs:set-in-color-scheme 'framework:syntax-color:scheme:comment on-yellow)
    (define (painted kind)
      (pixel (paint (list (fill 0 0 400 400 0 'danger) (fill 0 0 400 400 0 (backing-of kind)))) 5 5))
    (check-equal? (painted 'code-comment) '(255 250 188))
    (check-equal? (painted 'code-symbol) (pixel (paint (list (fill 0 0 400 400 0 'danger))) 5 5))))
