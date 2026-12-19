#lang racket/gui
(provide symbol-popup-mixin
         symbol-popup<%>)
(require framework
         "match.rkt"
         "../overlay.rkt")

(define symbol-popup<%>
  (interface () popup-symbols))

(struct popup (start typed matches selected right-padding bottom-padding))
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

    (define/public (popup-symbols)
      (if current (popup-matches current) '()))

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
                             [matches symbols])
                (popup start typed symbols 0 right bottom)))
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
      (close-unless-typing!))))
