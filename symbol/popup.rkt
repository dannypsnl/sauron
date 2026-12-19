#lang racket/gui
(provide symbol-popup-mixin
         symbol-popup<%>)
(require framework
         "match.rkt"
         "../overlay.rkt")

(define symbol-popup<%>
  (interface () popup-symbols popup-bounds))

(define most-rows 8)
(define margin 4)

(struct popup (start typed matches sizes selected right-padding bottom-padding))
(struct sizes (symbol-width name-width row-height))
(struct box-layout (left top width row-height symbol-width first-row rows))

(define (unmodified? event)
  (not (or (send event get-meta-down) (send event get-control-down)
           (send event get-alt-down) (send event get-shift-down))))

(define symbol-popup-mixin
  (mixin (racket:text<%> text:autocomplete<%>) (symbol-popup<%>)
    (inherit get-text get-start-position get-end-position set-position insert
             position-paragraph paragraph-start-position position-location
             classify-position get-token-range is-stopped?
             get-padding set-padding get-admin get-dc get-style-list
             begin-edit-sequence end-edit-sequence
             dc-location-to-editor-location invalidate-bitmap-cache)
    (super-new)

    (define current #f)
    (define typing? #f)
    (define dismissed-at #f)
    (define focused? #t)

    (define/public (popup-symbols)
      (if (and current focused?) (popup-matches current) '()))

    (define/override (get-word-at position)
      (if current "" (super get-word-at position)))

    (define/override (on-char event)
      (define key (send event get-key-code))
      (cond
        [(and current (unmodified? event) (memv key '(up down)))
         (select! (+ (popup-selected current) (if (eq? key 'up) -1 1)))]
        [(and current (unmodified? event) (memv key '(#\return numpad-enter #\tab)))
         (accept!)]
        [(and current (eq? key 'escape))
         (set! dismissed-at (popup-start current))
         (close!)]
        [(or (plain-character? event) (eqv? key #\backspace))
         (when (and current (eqv? key #\space) (typed-exactly?))
           (accept!))
         (set! typing? #t)
         (super on-char event)
         (set! typing? #f)
         (update!)]
        [else (super on-char event)]))

    (define/private (typed-exactly?)
      (string=? (popup-typed current) (symbol-name (first (popup-matches current)))))

    (define/private (update!)
      (define caret (get-start-position))
      (define line-start (paragraph-start-position (position-paragraph caret)))
      (define typed (and (= caret (get-end-position))
                         (typed-symbol-name (get-text line-start caret))))
      (define start (and typed (- caret (string-length typed) 1)))
      (unless (eqv? start dismissed-at) (set! dismissed-at #f))
      (define symbols
        (if (and typed (not dismissed-at) (not (in-string? start)))
            (symbols-for typed)
            '()))
      (if (empty? symbols)
          (close!)
          (open! start typed symbols)))

    (define/private (in-string? position)
      (and (not (is-stopped?))
           (memq (classify-position position) '(string error))
           (let-values ([(start _end) (get-token-range position)])
             (and start (string-contains? (get-text start position) "\"")))))

    (define/private (open! start typed symbols)
      (define-values (_left _top right bottom) (get-padding))
      (set! current
            (if current
                (struct-copy popup current
                             [start start] [typed typed] [selected 0]
                             [matches symbols] [sizes (sizes-of symbols)])
                (popup start typed symbols (sizes-of symbols) 0 right bottom)))
      (redraw!))
    (define/private (close!)
      (when current
        (define closing current)
        (set! current #f)
        (define-values (left top _right _bottom) (get-padding))
        (set-padding left top (popup-right-padding closing) (popup-bottom-padding closing))
        (invalidate-bitmap-cache)))
    (define/private (select! index)
      (set! current
            (struct-copy popup current [selected (modulo index (length (popup-matches current)))]))
      (redraw!))
    (define/private (accept!)
      (define accepted (list-ref (popup-matches current) (popup-selected current)))
      (define start (popup-start current))
      (define end (get-start-position))
      (close!)
      (begin-edit-sequence)
      (insert (symbol-text accepted) start end)
      (set-position (+ start (string-length (symbol-text accepted))))
      (end-edit-sequence))

    (define/private (redraw!)
      (when (get-admin)
        (define-values (_left _top right bottom) (popup-bounds))
        (pad-to-show! this right bottom
                      (popup-right-padding current) (popup-bottom-padding current)))
      (invalidate-bitmap-cache))

    (define/private (close-unless-typing!)
      (unless typing? (close!)))
    (define/augment (after-set-position)
      (close-unless-typing!)
      (inner (void) after-set-position))
    (define/augment (after-insert start len)
      (inner (void) after-insert start len)
      (close-unless-typing!))
    (define/augment (after-delete start len)
      (inner (void) after-delete start len)
      (close-unless-typing!))
    (define/override (on-focus on?)
      (set! focused? on?)
      (when current (invalidate-bitmap-cache))
      (super on-focus on?))

    (define/override (on-event event)
      (define pointed (and current (row-at event)))
      (cond
        [(and pointed (send event button-down? 'left))
         (select! pointed)
         (accept!)]
        [pointed
         (unless (= pointed (popup-selected current)) (select! pointed))]
        [else
         (when (and current (send event button-down?)) (close!))
         (super on-event event)]))
    (define/private (row-at event)
      (define-values (x y)
        (dc-location-to-editor-location (send event get-x) (send event get-y)))
      (match-define (box-layout left top width row-height _symbol-width first-row rows) (layout))
      (define row (exact-floor (/ (- y top margin) row-height)))
      (and (<= left x (+ left width)) (<= 0 row) (< row rows)
           (+ first-row row)))

    (define/public (popup-bounds)
      (match-define (box-layout left top width row-height _symbol-width _first-row rows) (layout))
      (values left top (+ left width) (+ top (* rows row-height) (* 2 margin))))

    (define/private (editor-font)
      (send (send (get-style-list) find-named-style (editor:get-default-color-style-name)) get-font))
    (define/private (sizes-of symbols)
      (define (text-size text)
        (define-values (width height _descent _space)
          (send (get-dc) get-text-extent text (editor-font) #t))
        (values width height))
      (for/fold ([symbol-width 0] [name-width 0] [row-height 0]
                 #:result (sizes symbol-width name-width row-height))
                ([s (in-list symbols)])
        (define-values (sw sh) (text-size (symbol-text s)))
        (define-values (nw nh) (text-size (symbol-name s)))
        (values (max symbol-width sw) (max name-width nw) (max row-height sh nh))))
    (define/private (layout)
      (match-define (sizes symbol-width name-width row-height) (popup-sizes current))
      (define rows (min most-rows (length (popup-matches current))))
      (define first-row (max 0 (- (add1 (popup-selected current)) rows)))
      (define width (+ symbol-width name-width (* 4 margin)))
      (define height (+ (* rows row-height) (* 2 margin)))

      (define-values (x line-top line-bottom) (values (box 0) (box 0) (box 0)))
      (position-location (popup-start current) x line-top #t)
      (position-location (popup-start current) #f line-bottom #f)
      (define-values (view-x view-y view-width view-height)
        (values (box 0) (box 0) (box 0) (box 0)))
      (send (get-admin) get-view view-x view-y view-width view-height)
      (define view-right (+ (unbox view-x) (unbox view-width)))
      (define view-bottom (+ (unbox view-y) (unbox view-height)))
      (define above (- (unbox line-top) height))
      (box-layout (max (unbox view-x) (min (unbox x) (- view-right width)))
                  (if (and (> (+ (unbox line-bottom) height) view-bottom) (>= above (unbox view-y)))
                      above
                      (unbox line-bottom))
                  width row-height symbol-width first-row rows))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and current focused? (not before?))
        (paint-popup dc dx dy)))
    (define/private (paint-popup dc dx dy)
      (define-values (pen brush font foreground text-mode smoothing)
        (values (send dc get-pen) (send dc get-brush) (send dc get-font)
                (send dc get-text-foreground) (send dc get-text-mode) (send dc get-smoothing)))
      (match-define (box-layout left top width row-height symbol-width first-row rows) (layout))
      (define-values (x y) (values (+ left dx) (+ top dy)))
      (define background (background-color))
      (send dc set-smoothing 'aligned)
      (send dc set-font (editor-font))
      (send dc set-text-mode 'transparent)
      (send dc set-pen (mix background (text-color) 0.25) 1 'solid)
      (send dc set-brush (mix background (text-color) 0.04) 'solid)
      (send dc draw-rounded-rectangle x y width (+ (* rows row-height) (* 2 margin)) 3)
      (send dc set-pen background 1 'transparent)
      (send dc set-brush (mix background highlight-tint 0.25) 'solid)
      (for ([s (in-list (take (drop (popup-matches current) first-row) rows))]
            [index (in-naturals first-row)])
        (define row-y (+ y margin (* (- index first-row) row-height)))
        (when (= index (popup-selected current))
          (send dc draw-rounded-rectangle (+ x 2) row-y (- width 4) row-height 3))
        (send dc set-text-foreground (text-color))
        (send dc draw-text (symbol-text s) (+ x margin) row-y #t)
        (send dc set-text-foreground (mix background (text-color) 0.6))
        (send dc draw-text (symbol-name s) (+ x (* 3 margin) symbol-width) row-y #t))
      (send dc set-pen pen)
      (send dc set-brush brush)
      (send dc set-font font)
      (send dc set-text-foreground foreground)
      (send dc set-text-mode text-mode)
      (send dc set-smoothing smoothing))))

(module+ test
  (require rackunit
           "../test-screen.rkt")

  (define (open-editor [code ""])
    (define editor (new (symbol-popup-mixin racket:text%)))
    (send editor insert code)
    (send editor set-max-undo-history 'forever)
    (send editor set-admin (new test-screen%))
    editor)
  (define (press! editor . keys)
    (for ([key (in-list keys)])
      (send editor on-char (new key-event% [key-code key]))))
  (define (type! editor text) (apply press! editor (string->list text)))
  (define (after-typing text [code ""])
    (define editor (open-editor code))
    (type! editor text)
    editor)
  (define (code-in editor) (send editor get-text))
  (define (shown editor)
    (for/list ([s (in-list (send editor popup-symbols))])
      (string-append (symbol-text s) " " (symbol-name s))))
  (define (size editor)
    (define-values (w h) (values (box 0) (box 0)))
    (send editor get-extent w h)
    (list (unbox w) (unbox h)))

  (test-case "typing after a backslash narrows the list"
    (define editor (after-typing "(f \\gam"))
    (check-equal? (shown editor) '("γ gamma" "Γ Gamma"))
    (press! editor #\backspace #\backspace)
    (check-not-false (subset? '("γ gg" "γ gamma" "Γ Gamma") (shown editor)))
    (type! editor "am")
    (check-equal? (shown editor) '("γ gamma" "Γ Gamma"))
    (type! editor "zzz")
    (check-equal? (shown editor) '())
    (check-equal? (code-in editor) "(f \\gamzzz"))

  (test-case "a backslash alone lists every symbol"
    (check-true (> (length (shown (after-typing "\\"))) 400)))

  (test-case "enter and tab insert the selected symbol, one undo brings the name back"
    (for ([key '(#\return #\tab)])
      (define editor (after-typing "(f \\gam"))
      (press! editor 'down key)
      (check-equal? (code-in editor) "(f Γ")
      (check-equal? (send editor get-start-position) (string-length "(f Γ"))
      (check-equal? (shown editor) '())
      (send editor undo)
      (check-equal? (code-in editor) "(f \\gam")))

  (test-case "up from the first symbol goes to the last"
    (define editor (after-typing "\\gam"))
    (press! editor 'up #\return)
    (check-equal? (code-in editor) "Γ"))

  (test-case "space inserts a fully typed name, and leaves an unfinished one"
    (check-equal? (code-in (after-typing "\\in ")) "∈ ")
    (check-equal? (code-in (after-typing "x\\in y")) "x∈ y")
    (check-equal? (code-in (after-typing "\\alph x")) "\\alph x"))

  (test-case "escape closes the list until the next backslash"
    (define editor (after-typing "\\al"))
    (press! editor 'escape)
    (type! editor "p")
    (check-equal? (shown editor) '())
    (check-equal? (code-in editor) "\\alp")
    (type! editor " \\gam")
    (check-equal? (shown editor) '("γ gamma" "Γ Gamma")))

  (test-case "enter is a normal enter when no list is open"
    (define editor (after-typing "\\nothing"))
    (press! editor #\return)
    (check-equal? (code-in editor) "\\nothing\n"))

  (test-case "no list in strings and characters, but in comments"
    (check-equal? (shown (after-typing "\"a\\n")) '())
    (check-equal? (shown (after-typing "#rx\"\\a")) '())
    (check-equal? (shown (after-typing "#\\a")) '())
    (check-equal? (shown (after-typing "; \\gam")) '("γ gamma" "Γ Gamma")))

  (test-case "moving the cursor or editing elsewhere closes the list"
    (for ([act (list (λ (editor) (press! editor 'left))
                     (λ (editor) (send editor set-position 0))
                     (λ (editor) (send editor insert "x" 0))
                     (λ (editor) (send editor undo)))])
      (define editor (after-typing "(f \\al"))
      (act editor)
      (check-equal? (shown editor) '())))

  (test-case "the list hides while another window is used, and comes back with the same selection"
    (define editor (after-typing "\\gam"))
    (press! editor 'down)
    (send editor on-focus #f)
    (check-equal? (shown editor) '())
    (send editor on-focus #t)
    (check-equal? (shown editor) '("γ gamma" "Γ Gamma"))
    (press! editor #\return)
    (check-equal? (code-in editor) "Γ"))

  (test-case "moving the cursor behind a name does not open the list"
    (define editor (open-editor "(f \\al)"))
    (send editor set-position (string-length "(f \\a"))
    (press! editor 'right)
    (check-equal? (shown editor) '()))

  (define (in-view? editor)
    (define-values (left top right bottom) (send editor popup-bounds))
    (match-define (list width height) (size editor))
    (and (<= 0 left right (min 400 width)) (<= 0 top bottom (min 300 height))))

  (test-case "the whole list is visible, wherever the name is"
    (for ([code (in-list (list ""
                               "(f)\n"
                               (make-string 45 #\x)
                               (string-append* (make-list 12 "(f)\n"))))])
      (with-check-info (['code code])
        (define editor (after-typing "\\" code))
        (check-true (in-view? editor))
        (for ([_ 20])
          (press! editor 'down)
          (check-true (in-view? editor))))))

  (test-case "closing the list gives back the space it took"
    (for ([close (list '(escape) '(left) '(#\backspace #\backspace #\backspace))])
      (define editor (open-editor "(f)\n"))
      (define before (size editor))
      (type! editor "\\al")
      (check-not-equal? (size editor) before)
      (apply press! editor close)
      (when (equal? (code-in editor) "(f)\n")
        (check-equal? (size editor) before))
      (define-values (_left _top right bottom) (send editor get-padding))
      (check-equal? (list right bottom) '(0.0 0.0))))

  (test-case "clicking a symbol inserts it"
    (define editor (after-typing "(f \\gam"))
    (define-values (left top _right bottom) (send editor popup-bounds))
    (define x (exact-round (+ left 10)))
    (define last-row-y (exact-round (- bottom 10)))
    (send editor on-event
          (new mouse-event% [event-type 'left-down] [left-down #t] [x x] [y last-row-y]))
    (check-equal? (code-in editor) "(f Γ")))
