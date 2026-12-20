#lang racket/gui

(provide make-painter
         make-pane-canvas)

(require (only-in skia canvas-save! canvas-scale! canvas-restore! skia-check!)
         skia/gpu
         skia/gpu-gui
         "painter.rkt")

(define wheel-step 12)
(define double-click-time (send (new keymap%) get-double-click-interval))

(define (make-painter)
  (skia-check!)
  (new painter%))

(define (make-pane-canvas parent pane get-painter tips #:on-error on-error #:takes-focus? [takes-focus? #t]
                          #:on-double-click [double-click void] #:on-right-click [right-click void])
  (new pane-canvas% [parent parent] [pane pane] [get-painter get-painter] [tips tips] [on-error on-error]
       [style (if takes-focus? '() '(no-focus))]
       [double-click double-click] [right-click right-click]))

(define (present frame pane painter)
  (define canvas (gpu-frame-canvas frame))
  (canvas-save! canvas)
  (canvas-scale! canvas (gpu-frame-scale-x frame) (gpu-frame-scale-y frame))
  (send painter paint! canvas
        (send pane items (send painter get-type)
              (gpu-frame-logical-width frame) (gpu-frame-logical-height frame)
              (current-inexact-milliseconds)))
  (canvas-restore! canvas))

(define pane-canvas%
  (class gpu-canvas%
    (init-field pane get-painter tips double-click right-click)
    (inherit request-gpu-render focus set-cursor wheel-event-mode)
    (super-new [render (λ (frame)
                         (present frame pane (get-painter))
                         (when (send pane settling?)
                           (request-gpu-render)))])
    (wheel-event-mode 'fraction)

    (define last-press #f)
    (define (double? event)
      (define press (list (send event get-time-stamp) (send event get-x) (send event get-y)))
      (define near?
        (and last-press
             (for/and ([before last-press] [now press] [limit (list double-click-time 4 4)])
               (< (abs (- now before)) limit))))
      (set! last-press (if near? #f press))
      near?)

    (define/override (on-event event)
      (define-values (x y) (values (send event get-x) (send event get-y)))
      (case (send event get-event-type)
        [(motion enter)
         (send pane point! x y)
         (send tips point-at! this (send pane tip-under x y))]
        [(leave)
         (send pane leave!)
         (send tips point-at! this #f)]
        [(left-down)
         (send tips dismiss!)
         (focus)
         (send pane press! x y)
         (when (double? event) (double-click x y))]
        [(left-up) (send pane release! x y)]
        [(right-down) (right-click x y)])
      (set-cursor (and (eq? (get-field hovered pane) 'divider) divider-cursor)))

    (define/override (on-char event)
      (send tips dismiss!)
      (define distance (* wheel-step (send event get-wheel-steps)))
      (case (send event get-key-code)
        [(wheel-up) (send pane scroll-by! 0 (- distance))]
        [(wheel-down) (send pane scroll-by! 0 distance)]
        [(wheel-left) (send pane scroll-by! (- distance) 0)]
        [(wheel-right) (send pane scroll-by! distance 0)]
        [else (super on-char event)]))))

(define divider-cursor (make-object cursor% 'size-e/w))

(module+ test
  (require rackunit)

  (define received '())
  (define (note! . message) (set! received (cons message received)))
  (define recording-pane
    (new (class object%
           (super-new)
           (field [hovered #f])
           (define/public (point! x y) (note! 'point x y))
           (define/public (leave!) (note! 'leave))
           (define/public (tip-under x y) (and (= x 1) 'tip))
           (define/public (press! x y) (note! 'press x y))
           (define/public (release! x y) (note! 'release x y))
           (define/public (scroll-by! x y) (note! 'scroll x y)))))
  (define tips
    (new (class object%
           (super-new)
           (define/public (point-at! _canvas tip) (note! 'tip tip))
           (define/public (dismiss!) (note! 'no-tip)))))
  (define canvas
    (make-pane-canvas (new frame% [label ""]) recording-pane void tips #:on-error raise
                      #:on-double-click (λ (x y) (note! 'double x y))
                      #:on-right-click (λ (x y) (note! 'right x y))))
  (define (received-after act!)
    (set! received '())
    (act!)
    (reverse received))
  (define (mouse! kind x y time)
    (send canvas on-event (new mouse-event% [event-type kind] [x x] [y y] [time-stamp time])))

  (test-case "the mouse reaches the pane"
    (check-equal? (received-after
                   (λ ()
                     (mouse! 'motion 1 2 0)
                     (mouse! 'left-down 1 2 1000)
                     (mouse! 'left-up 1 2 1010)
                     (mouse! 'right-down 3 4 1020)
                     (mouse! 'leave 0 0 1030)))
                  '((point 1 2) (tip tip) (no-tip) (press 1 2) (release 1 2) (right 3 4) (leave) (tip #f))))

  (test-case "two presses are a double click when they are near in time and place"
    (define (doubles . presses)
      (count (λ (message) (eq? (car message) 'double))
             (received-after (λ () (for ([press presses]) (apply mouse! 'left-down press))))))
    (check-equal? (doubles '(50 50 10000) '(51 50 10100)) 1)
    (check-equal? (doubles '(50 50 20000) '(50 50 29000)) 0)
    (check-equal? (doubles '(50 50 40000) '(50 80 40100)) 0)
    (check-equal? (doubles '(50 50 50000) '(50 50 50100) '(50 50 50200)) 1))

  (send canvas close))
