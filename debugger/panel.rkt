#lang racket/gui

(provide debugger-panel%)

(require "model.rkt"
         "panes.rkt"
         "../drawing/layout.rkt"
         "../drawing/mixin.rkt"
         "../drawing/split.rkt")

(define-values (refresh-interval interval-while-starting) (values 150 15))

(define least-height 110)

(define columns%
  (class split-panel%
    (super-new [left-width 280] [narrowest-left 160] [narrowest-right 330])
    (define/override (container-size children)
      (define-values (width _height) (super container-size children))
      (values width least-height))))

(define debugger-panel%
  (class (drawing-mixin vertical-panel%)
    (init-field session)
    (super-new)
    (inherit open-drawing! add-canvas! redraw-all! close-canvases!)

    (define open? #f)
    (define canvases #f)
    (define content (new columns% [parent this]))
    (define left (new vertical-panel% [parent content]))
    (define right (new vertical-panel% [parent content]))
    (define below (new horizontal-panel% [parent right]))

    (define model
      (new model% [session session] [post (λ (act) (queue-callback act))]
           [on-change (λ () (when open? (show-model!)))]))
    (define/public (get-model) model)

    (define (make-pane pane%) (new pane% [model model] [redraw (λ () (redraw-all!))]))
    (define breakpoints
      (new breakpoints-pane% [model model] [redraw (λ () (redraw-all!))]
           [resize (λ (width) (send content resize! width))]))
    (define controls (make-pane controls-pane%))
    (define notice (make-pane notice-pane%))
    (define calls (make-pane calls-pane%))
    (define variables (make-pane variables-pane%))
    (define/public (get-panes) (list breakpoints controls notice calls variables))

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (define (add! parent pane) (add-canvas! parent pane #:takes-focus? #f))
      (add! left breakpoints)
      (define controls-canvas (add! right controls))
      (send controls-canvas min-height header-height)
      (send controls-canvas stretchable-height #f)
      (send right change-children (λ (_) (list controls-canvas below)))
      (set! canvases (map (λ (pane) (add! below pane)) (list notice calls variables)))
      (place-canvases!))

    (define (place-canvases!)
      (define shown (if (paused? (get-field phase model)) (rest canvases) (list (first canvases))))
      (unless (equal? shown (send below get-children))
        (send below change-children (λ (_) shown))))
    (define (show-model!)
      (when canvases
        (place-canvases!)
        (redraw-all!)))

    (define timer
      (new timer% [notify-callback
                   (λ ()
                     (send model refresh!)
                     (when open? (refresh-later!)))]))
    (define (refresh-later!)
      (send timer start (if (send model going-to-first-expression?) interval-while-starting refresh-interval) #t))
    (define/public (open!)
      (set! open? #t)
      (send model refresh!)
      (open-drawing!)
      (show-model!)
      (refresh-later!))
    (define/public (rest!)
      (set! open? #f)
      (send timer stop))
    (define/public (close!)
      (rest!)
      (send model close!)
      (when canvases
        (send below change-children (λ (_) canvases))
        (set! canvases #f))
      (close-canvases!))
))

(module+ test
  (require rackunit
           "test-session.rkt")

  (define (wait-until ready?)
    (define deadline (+ (current-inexact-milliseconds) 10000))
    (let loop ()
      (cond
        [(ready?) #t]
        [(> (current-inexact-milliseconds) deadline) #f]
        [else (sleep/yield 0.02) (loop)])))
  (define (call-with-panel use)
    (define session (new test-session%))
    (define frame (new frame% [label ""] [width 900] [height 260]))
    (define panel (new debugger-panel% [parent frame] [session session]))
    (send frame show #t)
    (send panel open!)
    (dynamic-wind void
                  (λ () (use session panel))
                  (λ ()
                    (send panel close!)
                    (send frame show #f))))

  (test-case "an open panel notices a pause by itself, and the end of the program"
    (call-with-panel
     (λ (session panel)
       (define model (send panel get-model))
       (check-equal? (get-field phase model) 'idle)
       (send session pause-in! '(("(f 1)" (a 1))))
       (check-true (wait-until (λ () (eq? (get-field phase model) 'before))))
       (send session finish!)
       (check-true (wait-until (λ () (eq? (get-field phase model) 'idle)))))))

  (test-case "the buttons of the panel reach the debugger"
    (call-with-panel
     (λ (session panel)
       (match-define (list _ controls notice _ _) (send panel get-panes))
       (send notice activate! 'start)
       (send controls activate! 'stop)
       (check-equal? (send session get-acted) '(start stop)))))

  (test-case "a resting panel asks the debugger nothing, and wakes up with what happened since"
    (call-with-panel
     (λ (session panel)
       (send panel rest!)
       (send session pause-in! '(("(f 1)" (a 1))))
       (sleep/yield 0.5)
       (check-equal? (get-field phase (send panel get-model)) 'idle)
       (send panel open!)
       (check-equal? (get-field phase (send panel get-model)) 'before))))

  (test-case "a closed panel can be opened again"
    (call-with-panel
     (λ (_session panel)
       (send panel close!)
       (send panel open!)
       (check-equal? (get-field phase (send panel get-model)) 'idle)))))
