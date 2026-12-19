#lang racket/gui
(provide inline-rename-mixin
         inline-rename<%>)
(require framework
         "occurrences.rkt")

(define inline-rename<%>
  (interface () start-rename renaming?))

(define padding 2)
(define frame-width 3)

(struct session (origin occurrences field line-height original-snips right-padding bottom-padding))
(struct original-snip (start end style top))

(define (mix from to amount)
  (define (channel get)
    (exact-round (+ (* (- 1 amount) (get from)) (* amount (get to)))))
  (make-color (channel (λ (c) (send c red)))
              (channel (λ (c) (send c green)))
              (channel (λ (c) (send c blue)))))
(define (background-color) (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))
(define field-tint (make-color 70 120 240))

(define line-breaking-keys-ignored
  (let ([keymap (new keymap%)])
    (send keymap add-function "ignore" void)
    (for ([key '("tab" "s:tab" "c:o")])
      (send keymap map-function key "ignore"))
    keymap))
(define (single-line-keymap)
  (define keymap (new keymap%))
  (for ([chained (list line-breaking-keys-ignored
                       (keymap:get-user) (keymap:get-global) (keymap:get-editor))])
    (send keymap chain-to-keymap chained #f))
  keymap)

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

(define field-text%
  (class text%
    (super-new)
    (inherit insert on-default-char get-end-position position-location)
    (define/override (on-char event)
      (if (plain-character? event)
          (on-default-char event)
          (super on-char event)))
    (define/public (caret-x)
      (define x (box 0))
      (position-location (get-end-position) x #f)
      (unbox x))
    (define/override (do-paste start time)
      (insert (string-normalize-spaces (clipboard-text time)) start))
    (define/public (clipboard-text time)
      (send the-clipboard get-clipboard-string time))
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
             last-paragraph position-line line-location get-extent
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
      (send field set-keymap (single-line-keymap))
      (send field set-max-undo-history 'forever)
      (send field insert (get-text (occurrence-start origin) (occurrence-end origin)))
      (send field clear-undos)
      (on-event (new mouse-event% [event-type 'leave]))
      (define-values (_left _top right-padding bottom-padding) (get-padding))
      (define line (position-line (occurrence-start origin)))
      (set! current
            (session origin occurrences field
                     (- (line-location line #f) (line-location line #t))
                     (snips-in (position-paragraph (occurrence-start origin)))
                     right-padding bottom-padding))
      (send field set-admin
            (new field-admin% [outer this] [field-location (λ () (field-location))]))
      (make-room-for-field!)
      (send field select-all)
      (send field own-caret #t)
      (set! caret-was-hidden? (caret-hidden?))
      (hide-caret #t)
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
      (send (session-field closing) set-admin #f)
      (restore-styles! (session-original-snips closing))
      (pad! (session-right-padding closing) (session-bottom-padding closing))
      (hide-caret caret-was-hidden?)
      (invalidate-bitmap-cache))

    (define/private (occurrence-bounds o)
      (define-values (left top right) (values (box 0) (box 0) (box 0)))
      (position-location (occurrence-start o) left #f #t #f)
      (position-location (occurrence-end o) right #f #t #t)
      (define snip (find-snip (occurrence-start o) 'after))
      (get-snip-location snip #f top)
      (define height (box 0))
      (send snip get-extent (get-dc) (unbox left) (unbox top) #f height)
      (values (unbox left) (+ (unbox top) (displacement (occurrence-start o)))
              (- (unbox right) (unbox left)) (unbox height)))
    (define/private (origin-line-top)
      (line-location (position-line (occurrence-start (session-origin current))) #t))
    (define/private (field-location)
      (define left (box 0))
      (position-location (occurrence-start (session-origin current)) left #f #t #f)
      (values (unbox left) (+ (origin-line-top) (session-line-height current) padding)))
    (define/public (field-bounds)
      (define-values (left top) (field-location))
      (define-values (width height) (field-size))
      (values left top (+ left width) (+ top height)))
    (define/private (field-size)
      (define-values (width height) (values (box 0) (box 0)))
      (send (session-field current) get-extent width height)
      (values (unbox width) (unbox height)))

    (define/private (with-field act)
      (act (session-field current))
      (make-room-for-field!))
    (define/private (make-room-for-field!)
      (define paragraph (position-paragraph (occurrence-start (session-origin current))))
      (define last? (= paragraph (last-paragraph)))
      (define-values (left _top) (field-location))
      (define-values (width height) (field-size))
      (define room (+ height (* 2 padding)))
      (define-values (_left _top-padding right-padding _bottom) (get-padding))
      (define extent (box 0))
      (get-extent extent #f)
      (unless last?
        (heighten-line! paragraph (+ (session-line-height current) room)))
      (pad! (max (session-right-padding current)
                 (- (+ left width frame-width) (- (unbox extent) right-padding)))
            (+ (session-bottom-padding current) (if last? room 0)))
      (define-values (_x top) (field-location))
      (scroll-editor-to (+ left (send (session-field current) caret-x)) top
                        frame-width (+ height padding) #t 'none))
    (define/private (pad! right bottom)
      (define-values (left top _right _bottom) (get-padding))
      (set-padding left top right bottom))
    (define/private (heighten-line! paragraph height)
      (define newline (paragraph-end-position paragraph))
      (define newline-style (original-snip-style (last (session-original-snips current))))
      (define at-top (make-object style-delta% 'change-alignment 'top))
      (define taller (make-object style-delta% 'change-alignment 'top))
      (send taller set-size-mult (/ height (send newline-style get-text-height (get-dc))))
      (begin-edit-sequence #f)
      (change-style at-top (paragraph-start-position paragraph) newline #f)
      (change-style newline-style newline (add1 newline) #f)
      (change-style taller newline (add1 newline) #f)
      (end-edit-sequence))
    (define/private (snips-in paragraph)
      (define end (paragraph-end-position paragraph))
      (define line-top (line-location (position-line (paragraph-start-position paragraph)) #t))
      (let loop ([position (paragraph-start-position paragraph)])
        (define-values (snip-start top) (values (box 0) (box 0)))
        (define snip (find-snip position 'after-or-none snip-start))
        (cond
          [(or (not snip) (> position end)) '()]
          [else
           (get-snip-location snip #f top)
           (define next (+ (unbox snip-start) (send snip get-count)))
           (cons (original-snip position next (send snip get-style) (- (unbox top) line-top))
                 (loop next))])))
    (define/private (restore-styles! snips)
      (begin-edit-sequence #f)
      (for ([s (in-list snips)] #:when (< (original-snip-start s) (original-snip-end s)))
        (change-style (original-snip-style s) (original-snip-start s) (original-snip-end s) #f))
      (end-edit-sequence))
    (define/private (displacement position)
      (define original
        (findf (λ (s) (and (<= (original-snip-start s) position) (< position (original-snip-end s))))
               (session-original-snips current)))
      (cond
        [original
         (define top (box 0))
         (get-snip-location (find-snip position 'after) #f top)
         (- (+ (origin-line-top) (original-snip-top original)) (unbox top))]
        [else 0]))

    (define/private (buffer-edited! start inserted deleted)
      (define (moved position)
        (max start (+ position inserted (- deleted))))
      (when current
        (define snips
          (for/list ([s (in-list (session-original-snips current))])
            (match-define (original-snip from to _style _top) s)
            (struct-copy original-snip s
                         [start (if (< from start) from (moved from))]
                         [end (if (<= to start) to (moved to))])))
        (set! current (struct-copy session current [original-snips snips]))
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
           [else (with-field (λ (field) (send field on-char event)))])]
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
         (with-field (λ (field) (send field on-event event)))]
        [(not (send event button-down?)) (void)]
        [(over-field? event)
         (set! dragging? #t)
         (with-field (λ (field) (send field on-event event)))]
        [else
         (cancel-rename)
         (super on-event event)]))

    (define/override (can-do-edit-operation? op [recursive? #t])
      (if current
          (send (session-field current) can-do-edit-operation? op recursive?)
          (super can-do-edit-operation? op recursive?)))
    (define/override (do-edit-operation op [recursive? #t] [time 0])
      (if current
          (with-field (λ (field) (send field do-edit-operation op recursive? time)))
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
      (redraw-displaced-text dc dx dy background)

      (send dc set-brush background 'solid)
      (send dc set-alpha 0.6)
      (for ([o (in-list (session-occurrences current))])
        (define-values (x y w h) (occurrence-bounds o))
        (send dc draw-rectangle (+ x dx) (+ y dy) w h))
      (send dc set-alpha alpha)

      (define-values (x y) (field-location))
      (define-values (w h) (field-size))
      (send dc set-brush (mix background field-tint 0.2) 'solid)
      (send dc draw-rounded-rectangle (+ x dx (- frame-width)) (+ y dy -1)
            (+ w (* 2 frame-width)) (+ h 2) 3)

      (send dc set-pen pen)
      (send dc set-brush brush)
      (send dc set-smoothing smoothing)
      (send (session-field current) refresh 0 0 w h 'show-caret #f))

    (define/private (redraw-displaced-text dc dx dy background)
      (define displaced
        (for*/list ([s (in-list (session-original-snips current))]
                    [position (in-value (original-snip-start s))]
                    [down (in-value (displacement position))]
                    #:when (and (< position (sub1 (original-snip-end (last (session-original-snips current)))))
                                (> (abs down) 0.01)))
          (define snip (find-snip position 'after))
          (define-values (x y w h) (values (box 0) (box 0) (box 0) (box 0)))
          (get-snip-location snip x y)
          (send snip get-extent dc (unbox x) (unbox y) w h)
          (list snip (+ dx (unbox x)) (+ dy (unbox y)) (unbox w) (unbox h) down)))
      (define-values (font foreground text-background text-mode)
        (values (send dc get-font) (send dc get-text-foreground)
                (send dc get-text-background) (send dc get-text-mode)))
      (send dc set-brush background 'solid)
      (for ([d (in-list displaced)])
        (match-define (list _snip x y w h _down) d)
        (send dc draw-rectangle x y w h))
      (for ([d (in-list displaced)])
        (match-define (list snip x y w h down) d)
        (send (send snip get-style) switch-to dc #f)
        (send dc set-text-mode 'transparent)
        (send snip draw dc x (+ y down) x y (+ x w) (+ y down h) dx dy 'no-caret))
      (send dc set-font font)
      (send dc set-text-foreground foreground)
      (send dc set-text-background text-background)
      (send dc set-text-mode text-mode)
      (send dc set-pen background 1 'transparent))))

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
      (field [scrolled-to-x #f])
      (define/override (scroll-to x y w h [refresh? #t] [bias 'none])
        (set! scrolled-to-x x)
        #f)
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
    (let wait-for-coloring ()
      (unless (send editor is-lexer-valid?)
        (sleep/yield 0.01)
        (wait-for-coloring)))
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

  (test-case "tab and ctrl-o do not end up in the name"
    (define editor (start-renaming-loop))
    (type! editor "walk")
    (press! editor #\tab)
    (send editor on-char (new key-event% [key-code #\o] [control-down #t]))
    (press! editor #\return)
    (check-equal? (code-in editor) "(define a 1)\n(let walk ([x a])\n  (walk x))\n(list 1)\n"))

  (test-case "a shortcut on a character does not swallow it, a shortcut with cmd/ctrl types nothing"
    (define (shortcut! key)
      (send (keymap:get-user) add-function "shortcut" void)
      (send (keymap:get-user) map-function key "shortcut"))
    (define mac? (eq? (system-type 'os) 'macosx))
    (shortcut! "(")
    (shortcut! (if mac? "d:r" "c:r"))
    (define editor (start-renaming-loop))
    (type! editor "a(b")
    (send editor on-char (new key-event% [key-code #\r] [meta-down mac?] [control-down (not mac?)]))
    (press! editor #\return)
    (check-equal? (code-in editor) "(define a 1)\n(let a(b ([x a])\n  (a(b x))\n(list 1)\n"))

  (test-case "pasting lines into the field keeps the name on one line"
    (define field
      (new (class field-text%
             (super-new)
             (define/override (clipboard-text time) "  walk\n  far\n"))))
    (send field insert "x-")
    (send field paste)
    (check-equal? (send field get-text) "x-walk far")
    (check-equal? (send field get-start-position) (string-length "x-walk far")))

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

  (define (start-renaming-at-cursor code-with-cursor)
    (define cursor (caar (regexp-match-positions #rx"[|]" code-with-cursor)))
    (define code (string-replace code-with-cursor "|" ""))
    (define editor (open-editor code))
    (define name
      (for/first ([range (in-list (regexp-match-positions* #px"[^\\s()]+" code))]
                  #:when (<= (car range) cursor (cdr range)))
        (occurrence (car range) (cdr range))))
    (send editor start-rename name (list name))
    (values editor name))
  (define (snip-box editor position)
    (define snip (send editor find-snip position 'after))
    (define-values (x y h d) (values (box 0) (box 0) (box 0) (box 0)))
    (send editor get-snip-location snip x y)
    (send snip get-extent (send editor get-dc) (unbox x) (unbox y) #f h d)
    (values (unbox x) (unbox y) (- (+ (unbox y) (unbox h)) (unbox d))))
  (define (width editor)
    (define w (box 0))
    (send editor get-extent w #f)
    (unbox w))
  (define (field-visible? editor)
    (define-values (left top right bottom) (send editor field-bounds))
    (and (<= 0 left right (width editor)) (<= 0 top bottom (height editor))))
  (define (lines-hidden-by-field editor name)
    (define-values (_left field-top _right field-bottom) (send editor field-bounds))
    (for/list ([line (in-list (regexp-match-positions* #px"[^\n]+" (code-in editor)))]
               #:when (let-values ([(_x top baseline) (snip-box editor (car line))])
                        (and (< top field-bottom) (< field-top baseline))))
      (substring (code-in editor) (car line) (cdr line))))

  (define places
    '("(list to|tal)\n(list 1)\n"
      "(list to|tal)\n\n(list 1)\n"
      "(list to|tal)\n(list 1)"
      "(define total 1)\n(list to|tal)"
      "(define total 1)\n(list to|tal)\n"
      "to|tal"
      "(define 測|試 1)\n(+ 測試 測試 )"))

  (test-case "the field is visible below the name and hides no code, wherever the name is"
    (for ([code (in-list places)])
      (with-check-info (['code code])
        (define-values (editor name) (start-renaming-at-cursor code))
        (define-values (_x _top name-baseline) (snip-box editor (occurrence-start name)))
        (define-values (_left field-top _right _bottom) (send editor field-bounds))
        (check-true (< name-baseline field-top))
        (check-true (field-visible? editor))
        (check-equal? (lines-hidden-by-field editor name) '()))))

  (test-case "the field stays visible when the new name is longer than the line"
    (for ([code (in-list places)])
      (with-check-info (['code code])
        (define-values (editor _name) (start-renaming-at-cursor code))
        (type! editor "a-much-longer-name-than-the-whole-line-of-code")
        (check-true (field-visible? editor)))))

  (define (pixels-before-name editor name)
    (define-values (x _top baseline) (snip-box editor (occurrence-start name)))
    (define-values (w h) (values (exact-floor x) (exact-floor baseline)))
    (define bitmap (make-bitmap 400 300))
    (define dc (new bitmap-dc% [bitmap bitmap]))
    (send editor refresh 0 0 400 300 'no-caret (background-color))
    (send dc draw-bitmap (send (send editor get-dc) get-bitmap) 0 0)
    (define pixels (make-bytes (* 4 w h)))
    (send dc get-argb-pixels 0 0 w h pixels)
    pixels)
  (test-case "the code in front of the name is painted where it was"
    (for ([code (in-list places)] #:unless (string-prefix? code "to|tal"))
      (with-check-info (['code code])
        (define-values (editor name) (start-renaming-at-cursor code))
        (define renaming (pixels-before-name editor name))
        (send editor cancel-rename)
        (check-true (equal? renaming (pixels-before-name editor name))))))

  (test-case "undo while renaming takes back typing in the field only"
    (define editor (start-renaming-loop))
    (type! editor "測試")
    (send editor do-edit-operation 'undo)
    (check-true (send editor renaming?))
    (check-true (field-visible? editor))
    (press! editor #\return)
    (check-equal? (code-in editor) code))

  (test-case "a bracket typed with AltGr or option, as on a German keyboard, is not swallowed"
    (send (keymap:get-user) add-function "shortcut" void)
    (send (keymap:get-user) map-function "[" "shortcut")
    (define altgr-bracket
      (new key-event% [key-code #\[] [control-down #t] [meta-down #t] [control+meta-is-altgr #t]))
    (define option-bracket (new key-event% [key-code #\[] [alt-down #t]))
    (for ([bracket (if (eq? (system-type 'os) 'macosx)
                       (list altgr-bracket option-bracket)
                       (list altgr-bracket))])
      (define editor (start-renaming-loop))
      (type! editor "a")
      (send editor on-char bracket)
      (type! editor "b")
      (press! editor #\return)
      (check-equal? (code-in editor)
                    "(define a 1)\n(let a[b ([x a])\n  (a[b x))\n(list 1)\n")))

  (test-case "changing the font size after a rename is over"
    (define editor (start-renaming-loop))
    (type! editor "walk")
    (send editor do-edit-operation 'undo)
    (press! editor 'escape)
    (define standard (send (send editor get-style-list) find-named-style "Standard"))
    (define (resize! change)
      (define delta (new style-delta%))
      (send standard get-delta delta)
      (send delta set-size-add (+ change (send delta get-size-add)))
      (send standard set-delta delta))
    (check-not-exn (λ () (resize! 1)))
    (resize! -1)
    (check-equal? (code-in editor) code))

  (test-case "the view follows the caret in a name wider than the window"
    (define editor (start-renaming-loop))
    (define (scrolled-to-x) (get-field scrolled-to-x (send editor get-admin)))
    (type! editor (make-string 200 #\w))
    (define-values (left _top right _bottom) (send editor field-bounds))
    (check-true (> right 400))
    (check-= (scrolled-to-x) right 5)
    (press! editor 'home)
    (check-= (scrolled-to-x) left 5))

  (test-case "changing the code by other means cancels the rename"
    (define editor (start-renaming-loop))
    (send editor insert ";" 0)
    (yield)
    (check-false (send editor renaming?))
    (check-equal? (code-in editor) (string-append ";" code))
    (check-equal? (height editor) height-without-field)))
