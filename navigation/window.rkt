#lang racket/gui

(provide show-navigation-window)

(require framework
         "finder.rkt"
         "history.rkt"
         "view.rkt"
         "../drawing/field.rkt"
         "../drawing/frame.rkt"
         "../drawing/layout.rkt"
         "../drawing/pane.rkt"
         "../drawing/shortcut.rkt"
         "../references/jump.rkt")

(define search-height 44)
(define toggle-window-key (shortcut #\b #:command? #t))
(define go-key (shortcut #\return))

(define places-pane%
  (class pane%
    (init-field model go-to!)
    (inherit-field type width height hovered scroll shown-scroll)
    (inherit scroll-to!)
    (super-new)

    (define/override (viewport+content)
      (places-extent type (length (get-field found model)) height))
    (define/override (view)
      (define-values (found typed unfinished)
        (values (get-field found model) (get-field typed model) (get-field unfinished model)))
      (places-view type width height
                   #:found found #:selected (send model selected-index)
                   #:message (cond
                               [(pair? found) #f]
                               [(string=? typed "") "Type the name of a definition or a file"]
                               [else (format "Nothing matches “~a”" typed)])
                   #:status (if (zero? unfinished)
                                (format "~a found" (length found))
                                (format "~a file~a still being analyzed, their definitions may be missing"
                                        unfinished (if (= unfinished 1) " is" "s are")))
                   #:hovered hovered #:scroll (round shown-scroll)))
    (define/public (show-selected!)
      (define index (send model selected-index))
      (when type
        (define-values (viewport _content) (viewport+content))
        (scroll-to! (if index (offset-to-show type index viewport scroll) 0))))
    (define/override (activate! value)
      (when (place? value) (go-to! value)))))

(define navigation-window%
  (class drawn-frame%
    (init-field [go-to-place (λ (p) (jump-to-span (place-path p) (place-text p) (place-span p)))])
    (super-new [label "Go to Definition or File"] [width 640] [height 440] [style '(fullscreen-aux)])
    (inherit open-drawing! add-canvas! redraw! dismiss! center show)

    (define canvas #f)
    (define content (new vertical-panel% [parent this]))
    (define model
      (new finder% [post (λ (act) (queue-callback act #f))]
           [on-change (λ ()
                        (send pane show-selected!)
                        (redraw! canvas))]))
    (define search
      (new field-editor% [placeholder "Go to a definition or a file"]
           [on-edit (λ () (send model filter! (send search get-line)))]))
    (define search-canvas
      (new field-canvas% [parent content] [editor search] [field-height search-height]
           [min-height search-height] [stretchable-height #f]))
    (define pane
      (new places-pane% [model model] [go-to! (λ (p) (go-to! p))] [redraw (λ () (redraw! canvas))]))
    (define/public (get-model) model)
    (define/public (get-search) search)
    (define/public (get-pane) pane)

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas (add-canvas! content pane #:takes-focus? #f)))

    (define/public (open! project file)
      (open-drawing!)
      (send search fill! "")
      (send model start! project file)
      (show #t)
      (send search-canvas focus))
    (define/augment (on-close)
      (inner (void) on-close)
      (send model stop!))

    (define (go-to! p)
      (dismiss!)
      (go-to-place p))

    (define/override (press-key! _receiver event)
      (define (press action) (action) #t)
      (define selected (get-field selected model))
      (cond
        [(pressed? toggle-window-key event) (press (λ () (dismiss!)))]
        [(pressed? go-key event) (press (λ () (when selected (go-to! selected))))]
        [(eq? (send event get-key-code) 'up) (press (λ () (send model move! -1)))]
        [(eq? (send event get-key-code) 'down) (press (λ () (send model move! 1)))]
        [else #f]))
    (center)))

(define window #f)
(define (show-navigation-window)
  (unless window
    (set! window (new navigation-window%)))
  (define project (preferences:get 'current-project))
  (send window open!
        (and project (normalize-path (simple-form-path project)))
        (current-file)))

(module+ test
  (require rackunit
           "../collect/api.rkt"
           "../test-preferences.rkt"
           "../project/test-support.rkt")

  (isolate-preferences!)

  (define hidden-window%
    (class navigation-window%
      (super-new)
      (define shown? #f)
      (define/override (show on?) (set! shown? on?))
      (define/override (is-shown?) shown?)))

  (test-case "typing and enter go to a file and close the window"
    (call-with-folder
     (λ (folder)
       (define project (normalize-path folder))
       (for ([name '("one.txt" "two.txt" "twice.txt")])
         (display-to-file "" (build-path project name)))
       (define visited '())
       (define window (new hidden-window% [go-to-place (λ (p) (set! visited (cons (place-name p) visited)))]))
       (define (press! key)
         (define event (new key-event% [key-code key]))
         (unless (send window on-subwindow-char (send (send window get-search) get-canvas) event)
           (send (send window get-search) on-char event)))
       (send window open! project #f)
       (press! #\return)
       (check-equal? visited '())
       (for-each press! '(#\t #\w))
       (check-true (eventually? (λ () (= 2 (length (get-field found (send window get-model)))))))
       (press! 'down)
       (press! #\return)
       (check-equal? visited '("twice.txt"))
       (check-false (send window is-shown?))
       (send window close-canvases!))))

  (test-case "escape and cmd+b close the window, opening it again clears the search"
    (call-with-folder
     (λ (folder)
       (define project (normalize-path folder))
       (define window (new hidden-window%))
       (define mac? (eq? (system-type 'os) 'macosx))
       (for ([closing (list (new key-event% [key-code 'escape])
                            (new key-event% [key-code #\b] [meta-down mac?] [control-down (not mac?)]))])
         (send window open! project #f)
         (check-true (send window is-shown?))
         (check-equal? (send (send window get-search) get-text) "")
         (send (send window get-search) fill! "area")
         (send window on-subwindow-char window closing)
         (check-false (send window is-shown?)))
       (send window close-canvases!))))

  (define fixed (type (λ (_font text) (* 7 (string-length text))) (λ (_font) 17)))
  (define (texts items)
    (append-map (λ (item)
                  (cond [(clip? item) (texts (clip-items item))]
                        [(words? item) (list (words-text item))]
                        [else '()]))
                items))
  (define watched-window%
    (class hidden-window%
      (super-new)
      (inherit get-pane)
      (field [drawn '()])
      (define/override (redraw! canvas)
        (super redraw! canvas)
        (set! drawn (texts (send (get-pane) items fixed 640 396 0))))))

  (test-case "every change of the typed text draws the places that match it"
    (call-with-folder
     (λ (folder)
       (define project (normalize-path folder))
       (define (put name . lines)
         (define path (build-path project name))
         (display-lines-to-file lines path)
         path)
       (define shapes (put "shapes.rkt" "#lang racket/base" "(define area 1)" "(define scale 2)"))
       (define garden (put "garden.rkt" "#lang racket/base" "(define pond 3)"))
       (for-each await-record (list shapes garden))
       (define window (new watched-window%))
       (define (draws? . expected)
         (eventually? (λ () (equal? (get-field drawn window) expected))))
       (define (type! text) (send (send window get-search) fill! text))
       (send window open! project shapes)
       (check-true (draws? "λ" "area" "shapes.rkt" "λ" "scale" "shapes.rkt" "2 found"))
       (type! "pond")
       (check-true (draws? "λ" "pond" "garden.rkt" "1 found"))
       (type! "shapes.")
       (check-true (draws? "shapes.rkt" "shapes.rkt" "λ" "area" "shapes.rkt" "λ" "scale" "shapes.rkt" "3 found"))
       (type! "lawn")
       (check-true (draws? "Nothing matches “lawn”" "0 found"))
       (type! "")
       (check-true (draws? "λ" "area" "shapes.rkt" "λ" "scale" "shapes.rkt" "2 found"))
       (send window close-canvases!)))))
