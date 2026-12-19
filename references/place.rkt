#lang racket/gui
(provide placed-frame%)
(require framework)

(define (exact-share? v) (and (rational? v) (exact? v) (<= 0 v 1)))
(define place-key 'sauron:references-window)
(define default-place '(#f #f 900 480 2/5))
(preferences:set-default
 place-key
 default-place
 (match-lambda
   [(list x y (? exact-positive-integer?) (? exact-positive-integer?) (? exact-share?))
    (or (and (not x) (not y)) (and (exact-integer? x) (exact-integer? y)))]
   [_ #f]))

(define least-reachable-width 100)
(define least-reachable-height 30)

(struct screen (left top width height))
(define (current-screens)
  (for*/list ([monitor (in-range (get-display-count))])
    (define-values (left top) (get-display-left-top-inset #:monitor monitor))
    (define-values (width height) (get-display-size #:monitor monitor))
    (screen (- left) (- top) width height)))

(define (reachable? x y width screens)
  (for/or ([s (in-list screens)])
    (define left (max x (screen-left s)))
    (define right (min (+ x width) (+ (screen-left s) (screen-width s))))
    (and (>= (- right left) least-reachable-width)
         (<= (screen-top s) y (- (+ (screen-top s) (screen-height s)) least-reachable-height)))))

(define divided-panel%
  (class panel:horizontal-dragable%
    (init-field on-divide)
    (super-new)
    (define/augment (after-percentage-change)
      (inner (void) after-percentage-change)
      (on-divide))))

(define placed-frame%
  (class frame%
    (define remembering? #f)
    (define queued? #f)
    (match-define (list x y width height divider) (preferences:get place-key))
    (define on-screen? (and x (reachable? x y width (current-screens))))
    (super-new [x (and on-screen? x)] [y (and on-screen? y)] [width width] [height height]
               [style '(fullscreen-aux)])
    (inherit is-shown? is-fullscreened? get-x get-y get-width get-height center)
    (unless on-screen? (center))

    (define panel (new divided-panel% [parent this] [on-divide (λ () (remember-soon!))]))
    (define/public (get-divided-panel) panel)
    (define/public (restore-divider!)
      (send panel set-percentages (list divider (- 1 divider)))
      (set! remembering? #t))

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
        (preferences:set place-key
                         (list (get-x) (get-y) (get-width) (get-height)
                               (/ (round (* 1000 (first (send panel get-percentages)))) 1000)))))))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define hidden-frame%
    (class placed-frame%
      (super-new [label "test"])
      (inherit get-divided-panel restore-divider! get-x get-y get-width get-height)
      (for ([_ 2]) (new canvas% [parent (get-divided-panel)]))
      (restore-divider!)
      (define/override (is-shown?) #t)
      (define/public (place)
        (list (get-x) (get-y) (get-width) (get-height)
              (first (send (get-divided-panel) get-percentages))))))
  (define (handle-events) (for ([_ 5]) (sleep/yield 0.01)))

  (test-case "the first window is in the middle of the screen"
    (match-define (list x y _ _ _) (send (new hidden-frame%) place))
    (check-true (and (> x 0) (> y 0))))

  (test-case "a new window takes the place and the divider of the last one"
    (define frame (new hidden-frame%))
    (send frame move 60 70)
    (send frame resize 640 400)
    (send (send frame get-divided-panel) set-percentages '(1/4 3/4))
    (handle-events)
    (check-equal? (send (new hidden-frame%) place) '(60 70 640 400 1/4)))

  (test-case "a window remembered on a screen that is gone keeps its size, but is visible"
    (preferences:set place-key '(90000 -5000 640 400 1/4))
    (match-define (list x y width height divider) (send (new hidden-frame%) place))
    (check-true (reachable? x y width (current-screens)))
    (check-equal? (list width height divider) '(640 400 1/4)))

  (test-case "a title bar that can be dragged is on a screen"
    (define screens (list (screen 0 -30 1000 800) (screen 1000 -200 500 500)))
    (for ([place '((0 0) (-500 0) (950 0) (1300 -100) (950 -100))])
      (check-true (reachable? (first place) (second place) 640 screens)))
    (for ([place '((-600 0) (0 760) (0 -100) (1450 0) (1300 400))])
      (check-false (reachable? (first place) (second place) 640 screens)))))
