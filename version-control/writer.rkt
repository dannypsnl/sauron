#lang racket/base

(provide writer%
         (struct-out font-choice))

(require racket/class
         racket/math
         racket/string
         skia)

(struct font-choice (family size weight) #:transparent)
(struct face (font emoji? [shaper #:mutable]))
(struct piece (left face text blob))
(struct shaped (pieces width))

(define most-cached 4096)
(define simple-text #px"^[ -~]*$")
(define needs-shaping #px"\\p{M}|[\u200C\u200D\u0590-\u08FF\u1780-\u18AF]")
(define invisible-in-emoji #px"[\uFE0F\u200D]")

(define writer%
  (class object%
    (init-field choices)
    (super-new)

    (define manager (make-font-manager))
    (define faces (make-hash))
    (define faces-of-characters (make-hash))
    (define cache (make-hash))

    (define/private (open-face! key typeface size)
      (hash-ref! faces key
                 (λ ()
                   (face (make-font typeface #:size size #:subpixel? #t #:hinting 'none)
                         (string-contains? (typeface-family-name typeface) "Emoji")
                         #f))))

    (define primary-faces
      (for/hasheq ([(role choice) (in-hash choices)])
        (define typeface
          (typeface-from-family (font-choice-family choice) #:weight (font-choice-weight choice)))
        (begin0
          (values role (open-face! (cons role 'primary) typeface (font-choice-size choice)))
          (skia-close! typeface))))
    (define metrics
      (for/hasheq ([(role primary) (in-hash primary-faces)])
        (values role (font-get-metrics (face-font primary)))))

    (define/public (line-height role)
      (exact-ceiling (* 1.2 (font-metrics-spacing (hash-ref metrics role)))))

    (define/public (measure role text)
      (if (regexp-match? simple-text text)
          (measure-simple-text (face-font (hash-ref primary-faces role)) text)
          (shaped-width (shape role text))))

    (define/public (write! canvas role text left middle paint)
      (define baseline (+ middle (/ (font-metrics-cap-height (hash-ref metrics role)) 2)))
      (if (regexp-match? simple-text text)
          (draw-simple-text! canvas text left baseline (face-font (hash-ref primary-faces role)) paint)
          (for ([drawn (in-list (shaped-pieces (shape role text)))])
            (define x (+ left (piece-left drawn)))
            (if (piece-blob drawn)
                (draw-text-blob! canvas (piece-blob drawn) x baseline paint)
                (draw-simple-text! canvas (piece-text drawn) x baseline (face-font (piece-face drawn)) paint)))))

    (define/public (cached-count) (hash-count cache))

    (define/public (close!)
      (forget-shaped!)
      (for ([opened (in-hash-values faces)])
        (when (face-shaper opened) (skia-close! (face-shaper opened)))
        (skia-close! (face-font opened)))
      (hash-clear! faces)
      (skia-close! manager))

    (define/private (forget-shaped!)
      (for* ([line (in-hash-values cache)] [drawn (in-list (shaped-pieces line))])
        (when (piece-blob drawn) (skia-close! (piece-blob drawn))))
      (hash-clear! cache))

    (define/private (shape role text)
      (define key (cons role text))
      (or (hash-ref cache key #f)
          (let ([line (shape-line role text)])
            (when (>= (hash-count cache) most-cached)
              (forget-shaped!))
            (hash-set! cache key line)
            line)))

    (define/private (shape-line role text)
      (define-values (pieces width)
        (for/fold ([pieces '()] [left 0])
                  ([group (in-list (group-by-face role text))])
          (define-values (made advance) (make-piece (car group) (string-append* (reverse (cdr group))) left))
          (values (cons made pieces) (+ left advance))))
      (shaped (reverse pieces) width))

    (define/private (group-by-face role text)
      (for/fold ([groups '()] [start 0] #:result (reverse groups))
                ([_ (in-naturals)] #:break (= start (string-length text)))
        (define end (+ start (string-grapheme-span text start)))
        (define grapheme (substring text start end))
        (define chosen (face-of role grapheme))
        (values (if (and (pair? groups) (eq? (caar groups) chosen))
                    (cons (list* chosen grapheme (cdar groups)) (cdr groups))
                    (cons (list chosen grapheme) groups))
                end)))

    (define/private (make-piece chosen text left)
      (define shown (if (face-emoji? chosen) (regexp-replace* invisible-in-emoji text "") text))
      (cond
        [(and (not (face-emoji? chosen)) (regexp-match? needs-shaping shown))
         (unless (face-shaper chosen)
           (set-face-shaper! chosen (make-shaper (face-font chosen))))
         (define run (shape-text (face-shaper chosen) shown))
         (values (piece left chosen shown (shaped-run->text-blob run)) (abs (shaped-run-advance-x run)))]
        [else (values (piece left chosen shown #f) (measure-simple-text (face-font chosen) shown))]))

    (define/private (face-of role grapheme)
      (define primary (hash-ref primary-faces role))
      (define (missing? char) (zero? (font-char->glyph (face-font primary) char)))
      (define missing
        (if (string-contains? grapheme "\uFE0F") #\🙂 (for/first ([char (in-string grapheme)] #:when (missing? char)) char)))
      (if missing (fallback-face role missing) primary))

    (define/private (fallback-face role char)
      (hash-ref! faces-of-characters (cons role char)
                 (λ ()
                   (define choice (hash-ref choices role))
                   (define typeface (font-manager-match-character manager char #:weight (font-choice-weight choice)))
                   (cond
                     [typeface
                      (begin0
                        (open-face! (cons role (typeface-family-name typeface)) typeface (font-choice-size choice))
                        (skia-close! typeface))]
                     [else (hash-ref primary-faces role)]))))))


(module+ test
  (require rackunit
           racket/list)

  (define (open-writer)
    (new writer% [choices (hasheq 'code (font-choice "Menlo" 12 'normal) 'ui (font-choice "Helvetica" 13 'normal))]))

  (define (inked-columns writer role text)
    (with-skia ([surface (make-surface 400 40 #:background 'white)]
                [ink (make-paint #:color 'black)])
      (send writer write! (surface-canvas surface) role text 20 20 ink)
      (define pixels (surface->rgba-bytes surface))
      (for*/list ([x 400] #:when (for/or ([y 40]) (< (bytes-ref pixels (* 4 (+ x (* y 400)))) 200))) x)))

  (for* ([role '(code ui)]
         [text '("(define x 1)" "中文檔名 it's new 🎉" "cafe\u0301" "שלום مرحبا" "❤️ 👨‍👩‍👧")])
    (test-case (format "~s is drawn as wide as it is measured: ~a" text role)
      (define writer (open-writer))
      (define columns (inked-columns writer role text))
      (define width (send writer measure role text))
      (check-true (> (length columns) (/ width 5)))
      (check-true (<= 18 (car columns)))
      (check-true (<= (last columns) (+ 22 width)))
      (send writer close!)))

  (test-case "a letter and its accent are drawn as one"
    (define writer (open-writer))
    (check-= (send writer measure 'code "cafe\u0301") (send writer measure 'code "cafe") 0.5)
    (send writer close!))

  (test-case "the cache of shaped text is bounded, plain text is not cached"
    (define writer (open-writer))
    (for ([i 6000])
      (send writer measure 'code (format "é ~a" i))
      (send writer measure 'code (format "e ~a" i))
      (check-true (<= (send writer cached-count) most-cached)))
    (check-true (> (send writer cached-count) 0))
    (send writer close!))

  (test-case "closing releases the fonts"
    (define writer (open-writer))
    (send writer measure 'code "é cafe\u0301")
    (send writer close!)
    (check-exn exn:fail? (λ () (send writer measure 'code "x")))))
