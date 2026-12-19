#lang racket/gui
(provide inline-rename-mixin
         inline-rename<%>)
(require framework
         "occurrences.rkt")

(define inline-rename<%>
  (interface () start-rename renaming?))

(define padding 2)

(struct session (origin occurrences field original-styles bottom-padding))
(struct styled (start end style))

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
    (inherit position-location position-paragraph paragraph-start-position paragraph-end-position
             last-paragraph
             get-snip-location find-snip get-text get-dc get-admin get-style-list
             insert delete change-style begin-edit-sequence end-edit-sequence
             dc-location-to-editor-location scroll-editor-to hide-caret caret-hidden?
             get-padding set-padding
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
      (on-event (new mouse-event% [event-type 'leave]))
      (define-values (_left _top _right bottom-padding) (get-padding))
      (define paragraph (position-paragraph (occurrence-start origin)))
      (define original-styles (styles-in paragraph))
      (if (= paragraph (last-paragraph))
          (pad-bottom! (+ bottom-padding (field-room)))
          (make-room-below! paragraph))
      (set! current (session origin occurrences field original-styles bottom-padding))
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
      (restore-styles! (session-original-styles closing))
      (pad-bottom! (session-bottom-padding closing))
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
    (define/public (field-bounds)
      (define-values (left top) (field-location))
      (define-values (width height) (field-size))
      (values left top (+ left width) (+ top height)))
    (define/private (field-size)
      (define-values (width height) (values (box 0) (box 0)))
      (send (session-field current) get-extent width height)
      (values (unbox width) (unbox height)))

    (define/private (field-room)
      (define-values (height _descent) (glyph-size))
      (+ height (* 2 padding)))
    (define/private (pad-bottom! bottom)
      (define-values (left top right _bottom) (get-padding))
      (set-padding left top right bottom))
    (define/private (styles-in paragraph)
      (define end (paragraph-end-position paragraph))
      (let loop ([position (paragraph-start-position paragraph)])
        (define snip-start (box 0))
        (define snip (find-snip position 'after-or-none snip-start))
        (cond
          [(or (not snip) (> position end)) '()]
          [else
           (define next (+ (unbox snip-start) (send snip get-count)))
           (cons (styled position next (send snip get-style)) (loop next))])))
    (define/private (make-room-below! paragraph)
      (define newline (paragraph-end-position paragraph))
      (define-values (height _descent) (glyph-size))
      (define at-top (make-object style-delta% 'change-alignment 'top))
      (define taller (make-object style-delta% 'change-nothing))
      (send taller set-size-mult (/ (+ height (field-room)) height))
      (begin-edit-sequence #f)
      (change-style at-top (paragraph-start-position paragraph) newline #f)
      (change-style taller newline (add1 newline) #f)
      (end-edit-sequence))
    (define/private (restore-styles! styles)
      (begin-edit-sequence #f)
      (for ([s (in-list styles)] #:when (< (styled-start s) (styled-end s)))
        (change-style (styled-style s) (styled-start s) (styled-end s) #f))
      (end-edit-sequence))

    (define/private (buffer-edited! start inserted deleted)
      (define (moved position)
        (max start (+ position inserted (- deleted))))
      (when current
        (define styles
          (for/list ([s (in-list (session-original-styles current))])
            (styled (if (< (styled-start s) start) (styled-start s) (moved (styled-start s)))
                    (if (<= (styled-end s) start) (styled-end s) (moved (styled-end s)))
                    (styled-style s))))
        (set! current (struct-copy session current [original-styles styles]))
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
        [(not (send event button-down?)) (void)]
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

  (define (open-editor code)
    (define editor (new (inline-rename-mixin racket:text%)))
    (send editor insert code)
    (send editor set-max-undo-history 'forever)
    (send editor set-admin (new offscreen-admin%))
    (send editor set-modified #f)
    editor)
  (define (start-renaming-loop)
    (define editor (open-editor code))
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

  (define (lines-hidden-by-field code-with-cursor)
    (define cursor (caar (regexp-match-positions #rx"[|]" code-with-cursor)))
    (define code (string-replace code-with-cursor "|" ""))
    (define editor (open-editor code))
    (define name
      (for/first ([range (in-list (regexp-match-positions* #px"\\w+" code))]
                  #:when (<= (car range) cursor (cdr range)))
        (occurrence (car range) (cdr range))))
    (send editor start-rename name (list name))
    (define-values (_left field-top _right field-bottom) (send editor field-bounds))
    (define name-top (box 0))
    (send editor get-snip-location (send editor find-snip (occurrence-start name) 'after) #f name-top)
    (check-true (< (unbox name-top) field-top) "the field is below the name")
    (check-true (<= 0 field-top field-bottom (height editor))
                "the field is inside the editor")
    (define-values (_width glyph-height _descent _space)
      (send (send editor get-dc) get-text-extent "X"
            (send (send (send editor get-style-list) find-named-style
                        (editor:get-default-color-style-name))
                  get-font)))
    (for/list ([match (in-list (regexp-match-positions* #px"[^\n]+" code))]
               #:when (let ([top (box 0)])
                        (send editor get-snip-location
                              (send editor find-snip (car match) 'after) #f top)
                        (and (< (unbox top) field-bottom)
                             (< field-top (+ (unbox top) glyph-height)))))
      (substring code (car match) (cdr match))))

  (test-case "the field is visible and hides no code, on whichever line the name is"
    (for ([code (in-list '("(list to|tal)\n(list 1)\n"
                           "(list to|tal)\n\n(list 1)\n"
                           "(list to|tal)\n(list 1)"
                           "(define total 1)\n(list to|tal)"
                           "(define total 1)\n(list to|tal)\n"
                           "to|tal"))])
      (with-check-info (['code code])
        (check-equal? (lines-hidden-by-field code) '()))))

  (test-case "changing the code by other means cancels the rename"
    (define editor (start-renaming-loop))
    (send editor insert ";" 0)
    (yield)
    (check-false (send editor renaming?))
    (check-equal? (code-in editor) (string-append ";" code))
    (check-equal? (height editor) height-without-field)))
