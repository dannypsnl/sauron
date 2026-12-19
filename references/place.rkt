#lang racket/gui
(provide placed-frame%)
(require framework
         "../drawing/frame.rkt"
         "../drawing/screens.rkt")

(define place-key 'sauron:references-window)
(define default-place '(#f #f 1000 600 380))
(preferences:set-default
 place-key
 default-place
 (match-lambda
   [(list x y (? exact-positive-integer?) (? exact-positive-integer?) (? exact-positive-integer?))
    (or (and (not x) (not y)) (and (exact-integer? x) (exact-integer? y)))]
   [_ #f]))

(define least-reachable-width 100)
(define least-reachable-height 30)

(define (reachable? x y width screens)
  (for/or ([s (in-list screens)])
    (define left (max x (screen-left s)))
    (define right (min (+ x width) (+ (screen-left s) (screen-width s))))
    (and (>= (- right left) least-reachable-width)
         (<= (screen-top s) y (- (+ (screen-top s) (screen-height s)) least-reachable-height)))))

(define placed-frame%
  (class drawn-frame%
    (define remembering? #f)
    (define queued? #f)
    (match-define (list x y width height left-width) (preferences:get place-key))
    (define on-screen? (and x (reachable? x y width (current-screens))))
    (super-new [x (and on-screen? x)] [y (and on-screen? y)] [width width] [height height]
               [style '(fullscreen-aux)])
    (inherit is-shown? is-fullscreened? get-x get-y get-width get-height center)
    (unless on-screen? (center))
    (set! remembering? #t)

    (define/public (get-left-width) left-width)
    (define/public (set-left-width! width)
      (set! left-width width)
      (remember-soon!))

    (define/override (on-size width height)
      (super on-size width height)
      (remember-soon!))
    (define/override (on-move x y)
      (super on-move x y)
      (remember-soon!))
    (define/private (remember-soon!)
      (unless (or queued? (not remembering?))
        (set! queued? #t)
        (queue-callback (λ () (set! queued? #f) (remember!)) #f)))
    (define/private (remember!)
      (when (and (is-shown?) (not (is-fullscreened?)))
        (preferences:set place-key (list (get-x) (get-y) (get-width) (get-height) left-width))))))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define hidden-frame%
    (class placed-frame%
      (super-new [label "test"])
      (inherit get-left-width get-x get-y get-width get-height)
      (define/override (get-content) #f)
      (define/override (add-canvases!) (void))
      (define/override (is-shown?) #t)
      (define/public (place)
        (list (get-x) (get-y) (get-width) (get-height) (get-left-width)))))
  (define (handle-events) (for ([_ 5]) (sleep/yield 0.01)))

  (test-case "the first window is in the middle of the screen"
    (match-define (list x y _ _ _) (send (new hidden-frame%) place))
    (handle-events)
    (check-true (and (> x 0) (> y 0))))

  (test-case "a new window takes the place and the divider of the last one"
    (define frame (new hidden-frame%))
    (send frame move 60 70)
    (send frame resize 640 400)
    (send frame set-left-width! 300)
    (handle-events)
    (check-equal? (send (new hidden-frame%) place) '(60 70 640 400 300)))

  (test-case "a window remembered on a screen that is gone keeps its size, but is visible"
    (preferences:set place-key '(90000 -5000 640 400 300))
    (match-define (list x y width height left-width) (send (new hidden-frame%) place))
    (check-true (reachable? x y width (current-screens)))
    (check-equal? (list width height left-width) '(640 400 300)))

  (test-case "a title bar that can be dragged is on a screen"
    (define screens (list (screen 0 -30 1000 800) (screen 1000 -200 500 500)))
    (for ([place '((0 0) (-500 0) (950 0) (1300 -100) (950 -100))])
      (check-true (reachable? (first place) (second place) 640 screens)))
    (for ([place '((-600 0) (0 760) (0 -100) (1450 0) (1300 400))])
      (check-false (reachable? (first place) (second place) 640 screens)))))
