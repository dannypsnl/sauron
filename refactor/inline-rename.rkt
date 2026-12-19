#lang racket/gui
(provide inline-rename-mixin
         inline-rename<%>)
(require framework
         "occurrences.rkt")

(define inline-rename<%>
  (interface () start-rename renaming?))

(define padding 2)

(struct session (origin occurrences field gap))
(struct gap (position style))

(define (mix from to amount)
  (define (channel get)
    (exact-round (+ (* (- 1 amount) (get from)) (* amount (get to)))))
  (make-color (channel (λ (c) (send c red)))
              (channel (λ (c) (send c green)))
              (channel (λ (c) (send c blue)))))
(define (background-color) (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))
(define field-tint (make-color 70 120 240))

(define field-text%
  (class text%
    (super-new)
    (define/override (default-style-name) (editor:get-default-color-style-name))))

(define field-admin%
  (class editor-admin%
    (init-field outer field-location)
    (super-new)
    (define/override (get-dc [x #f] [y #f])
      (define-values (left top) (field-location))
      (define-values (dc-left dc-top) (send outer editor-location-to-dc-location left top))
      (when x (set-box! x (- dc-left)))
      (when y (set-box! y (- dc-top)))
      (send outer get-dc))
    (define/override (get-view x y w h [full? #f])
      (define-values (width height) (values (box 0) (box 0)))
      (send (send outer get-admin) get-view #f #f width height full?)
      (when x (set-box! x 0))
      (when y (set-box! y 0))
      (when w (set-box! w (unbox width)))
      (when h (set-box! h (unbox height))))
    (define/override (get-max-view x y w h [full? #f]) (get-view x y w h full?))
    (define/override (scroll-to x y w h [refresh? #t] [bias 'none]) #f)
    (define/override (grab-caret [domain 'global]) (void))
    (define/override (resized refresh?) (send outer invalidate-bitmap-cache))
    (define/override (needs-update x y w h) (send outer invalidate-bitmap-cache))
    (define/override (update-cursor) (void))))

(define inline-rename-mixin
  (mixin (racket:text<%>) (inline-rename<%>)
    (inherit position-location position-line position-paragraph paragraph-end-position last-paragraph
             get-snip-location find-snip get-text get-dc get-admin get-style-list
             insert delete change-style begin-edit-sequence end-edit-sequence
             dc-location-to-editor-location scroll-editor-to hide-caret caret-hidden?
             invalidate-bitmap-cache)
    (super-new)

    (define current #f)
    (define dragging? #f)
    (define caret-was-hidden? #f)

    (define/public (renaming?) (and current #t))

    (define/public (start-rename origin occurrences)
      (when current (cancel-rename))
      (define field (new field-text%))
      (send field set-style-list (get-style-list))
      (send field set-keymap (keymap:get-editor))
      (send field set-max-undo-history 'forever)
      (send field insert (get-text (occurrence-start origin) (occurrence-end origin)))
      (send field clear-undos)
      (define gap (gap-below origin))
      (when gap (open-gap! gap))
      (set! current (session origin occurrences field gap))
      (send field set-admin
            (new field-admin% [outer this] [field-location (λ () (field-location))]))
      (send field select-all)
      (send field own-caret #t)
      (set! caret-was-hidden? (caret-hidden?))
      (hide-caret #t)
      (define-values (left top) (field-location))
      (define-values (width height) (field-size))
      (scroll-editor-to left top width height #t 'none)
      (invalidate-bitmap-cache))

    (define/public (cancel-rename)
      (when current (close!)))

    (define/public (commit-rename)
      (define name (send (session-field current) get-text))
      (define origin (session-origin current))
      (define old-name (get-text (occurrence-start origin) (occurrence-end origin)))
      (define occurrences (session-occurrences current))
      (close!)
      (unless (member name (list "" old-name))
        (begin-edit-sequence)
        (for ([o (in-list (reverse occurrences))])
          (delete (occurrence-start o) (occurrence-end o) #f)
          (insert name (occurrence-start o) (occurrence-start o) #f))
        (end-edit-sequence)))

    (define/private (close!)
      (define closing current)
      (set! current #f)
      (set! dragging? #f)
      (when (session-gap closing) (close-gap! (session-gap closing)))
      (hide-caret caret-was-hidden?)
      (invalidate-bitmap-cache))

    (define/private (glyph-size)
      (define style (send (get-style-list) find-named-style (editor:get-default-color-style-name)))
      (define-values (_width height descent _space)
        (send (get-dc) get-text-extent "X" (send style get-font)))
      (values height descent))
    (define/private (occurrence-bounds o)
      (define-values (left top right) (values (box 0) (box 0) (box 0)))
      (position-location (occurrence-start o) left #f #t #f)
      (position-location (occurrence-end o) right #f #t #t)
      (get-snip-location (find-snip (occurrence-start o) 'after) #f top)
      (define-values (height _descent) (glyph-size))
      (values (unbox left) (unbox top) (- (unbox right) (unbox left)) height))
    (define/private (field-location)
      (define-values (left top _width height) (occurrence-bounds (session-origin current)))
      (values left (+ top height padding)))
    (define/private (field-size)
      (define-values (width height) (values (box 0) (box 0)))
      (send (session-field current) get-extent width height)
      (values (unbox width) (unbox height)))

    (define/private (gap-below origin)
      (define below (add1 (position-paragraph (occurrence-start origin))))
      (define position (paragraph-end-position below))
      (and (< below (last-paragraph))
           (= (position-line position #t) (add1 (position-line (occurrence-start origin))))
           (gap position (send (find-snip position 'after) get-style))))
    (define/private (restyle-newline! position style)
      (begin-edit-sequence #f)
      (change-style style position (add1 position) #f)
      (end-edit-sequence))
    (define/private (open-gap! g)
      (define-values (height descent) (glyph-size))
      (define taller (make-object style-delta% 'change-nothing))
      (send taller set-size-mult (+ 1 (/ (+ height (* 2 padding)) (- height descent))))
      (restyle-newline! (gap-position g) taller))
    (define/private (close-gap! g)
      (restyle-newline! (gap-position g) (gap-style g)))

    (define/private (buffer-edited! start inserted deleted)
      (when current
        (define g (session-gap current))
        (define moved
          (cond
            [(not g) #f]
            [(< (gap-position g) start) g]
            [(< (gap-position g) (+ start deleted)) #f]
            [else (struct-copy gap g [position (+ (gap-position g) inserted (- deleted))])]))
        (set! current (struct-copy session current [gap moved]))
        (queue-callback (λ () (cancel-rename)))))
    (define/augment (after-insert start len)
      (inner (void) after-insert start len)
      (buffer-edited! start len 0))
    (define/augment (after-delete start len)
      (inner (void) after-delete start len)
      (buffer-edited! start 0 len))

    (define/override (on-char event)
      (cond
        [current
         (case (send event get-key-code)
           [(escape) (cancel-rename)]
           [(#\return numpad-enter) (commit-rename)]
           [else (send (session-field current) on-char event)])]
        [else (super on-char event)]))

    (define/private (over-field? event)
      (define-values (x y) (dc-location-to-editor-location (send event get-x) (send event get-y)))
      (define-values (left top) (field-location))
      (define-values (width height) (field-size))
      (and (<= left x (+ left width)) (<= top y (+ top height))))
    (define/override (on-event event)
      (cond
        [(not current) (super on-event event)]
        [dragging?
         (when (send event button-up?) (set! dragging? #f))
         (send (session-field current) on-event event)]
        [(not (send event button-down?)) (super on-event event)]
        [(over-field? event)
         (set! dragging? #t)
         (send (session-field current) on-event event)]
        [else
         (cancel-rename)
         (super on-event event)]))

    (define/override (can-do-edit-operation? op [recursive? #t])
      (if current
          (send (session-field current) can-do-edit-operation? op recursive?)
          (super can-do-edit-operation? op recursive?)))
    (define/override (do-edit-operation op [recursive? #t] [time 0])
      (if current
          (send (session-field current) do-edit-operation op recursive? time)
          (super do-edit-operation op recursive? time)))

    (define/override (blink-caret)
      (if current
          (send (session-field current) blink-caret)
          (super blink-caret)))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and current (not before?))
        (paint-rename dc dx dy)))

    (define/private (paint-rename dc dx dy)
      (define-values (pen brush alpha smoothing)
        (values (send dc get-pen) (send dc get-brush) (send dc get-alpha)
                (send dc get-smoothing)))
      (define background (background-color))
      (send dc set-smoothing 'aligned)
      (send dc set-pen background 1 'transparent)

      (send dc set-brush background 'solid)
      (send dc set-alpha 0.6)
      (for ([o (in-list (session-occurrences current))])
        (define-values (x y w h) (occurrence-bounds o))
        (send dc draw-rectangle (+ x dx) (+ y dy) w h))
      (send dc set-alpha alpha)

      (define-values (x y) (field-location))
      (define-values (w h) (field-size))
      (send dc set-brush (mix background field-tint 0.2) 'solid)
      (send dc draw-rounded-rectangle (+ x dx -3) (+ y dy -1) (+ w 6) (+ h 2) 3)

      (send dc set-pen pen)
      (send dc set-brush brush)
      (send dc set-smoothing smoothing)
      (send (session-field current) refresh 0 0 w h 'show-caret #f))))

(module+ test
  (require rackunit)

  (define code "(define a 1)\n(let loop ([x a])\n  (loop x))\n(list 1)\n")
  (define occurrences-of-loop
    (for/list ([range (in-list (regexp-match-positions* #rx"loop" code))])
      (occurrence (car range) (cdr range))))

  (define offscreen-admin%
    (class editor-admin%
      (define dc (new bitmap-dc% [bitmap (make-bitmap 400 300)]))
      (super-new)
      (define/override (get-dc [x #f] [y #f])
        (when x (set-box! x 0))
        (when y (set-box! y 0))
        dc)
      (define/override (get-view x y w h [full? #f])
        (when x (set-box! x 0))
        (when y (set-box! y 0))
        (when w (set-box! w 400))
        (when h (set-box! h 300)))
      (define/override (get-max-view x y w h [full? #f]) (get-view x y w h full?))
      (define/override (scroll-to x y w h [refresh? #t] [bias 'none]) #f)
      (define/override (grab-caret [domain 'global]) (void))
      (define/override (resized refresh?) (void))
      (define/override (needs-update x y w h) (void))
      (define/override (update-cursor) (void))))

  (define (start-renaming-loop)
    (define editor (new (inline-rename-mixin racket:text%)))
    (send editor insert code)
    (send editor set-max-undo-history 'forever)
    (send editor set-admin (new offscreen-admin%))
    (send editor set-modified #f)
    (send editor start-rename (first occurrences-of-loop) occurrences-of-loop)
    editor)
  (define (press! editor key) (send editor on-char (new key-event% [key-code key])))
  (define (type! editor name) (for ([c (in-string name)]) (press! editor c)))
  (define (code-in editor) (send editor get-text))
  (define (height editor)
    (define h (box 0))
    (send editor get-extent #f h)
    (unbox h))
  (define height-without-field
    (let ([editor (start-renaming-loop)])
      (send editor cancel-rename)
      (height editor)))

  (test-case "the code does not change while typing"
    (define editor (start-renaming-loop))
    (type! editor "walk")
    (check-equal? (code-in editor) code)
    (check-false (send editor is-modified?)))

  (test-case "enter renames every occurrence, one undo brings them back"
    (define editor (start-renaming-loop))
    (type! editor "walk")
    (press! editor #\return)
    (check-equal? (code-in editor) "(define a 1)\n(let walk ([x a])\n  (walk x))\n(list 1)\n")
    (send editor undo)
    (check-equal? (code-in editor) code))

  (test-case "escape keeps the code"
    (define editor (start-renaming-loop))
    (type! editor "walk")
    (press! editor 'escape)
    (check-false (send editor renaming?))
    (check-equal? (code-in editor) code))

  (test-case "enter on an empty name keeps the code"
    (define editor (start-renaming-loop))
    (press! editor #\backspace)
    (press! editor #\return)
    (check-false (send editor renaming?))
    (check-equal? (code-in editor) code))

  (test-case "enter on the same name does not mark the file as modified"
    (define editor (start-renaming-loop))
    (press! editor #\return)
    (check-false (send editor is-modified?)))

  (test-case "lines move down to make room for the field, and back afterwards"
    (define (height-after finish)
      (define editor (start-renaming-loop))
      (check-true (> (height editor) height-without-field))
      (finish editor)
      (height editor))
    (check-equal? (height-after (λ (editor) (press! editor 'escape))) height-without-field)
    (check-equal? (height-after (λ (editor) (type! editor "walk") (press! editor #\return)))
                  height-without-field))

  (test-case "changing the code by other means cancels the rename"
    (define editor (start-renaming-loop))
    (send editor insert ";" 0)
    (yield)
    (check-false (send editor renaming?))
    (check-equal? (code-in editor) (string-append ";" code))
    (check-equal? (height editor) height-without-field)))
