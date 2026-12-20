#lang racket/gui

(provide code-canvas%)

(require racket/lazy-require
         (only-in mred/private/wx/common/queue middle-queue-key)
         skia/gpu-gui
         "keys.rkt"
         "../drawing/pane-canvas.rkt")
(lazy-require ["input-method.rkt" (attach-input-method! detach-input-method! take-unfinished!)])

(define composes-in-place? (eq? (system-type 'os) 'macosx))
(define wheel-step 12)
(define over-text (make-object cursor% 'ibeam))

(define code-canvas%
  (class gpu-canvas%
    (init-field pane get-painter)
    (init [on-error raise])
    (inherit request-gpu-render focus set-cursor wheel-event-mode get-client-handle)
    (super-new [on-error on-error]
               [render (λ (frame)
                         (present frame pane (get-painter))
                         (set! caret-rectangle (send pane caret-rectangle))
                         (when (send pane settling?)
                           (request-gpu-render)))])
    (wheel-event-mode 'fraction)

    (define caret-rectangle '(0 0 1 1))
    (define count-presses (presses-counter))
    (define space (current-eventspace))
    (define (later! act)
      (parameterize ([current-eventspace space])
        (queue-callback act middle-queue-key)))

    (when composes-in-place?
      (attach-input-method! (get-client-handle)
                            #:show! (λ (string from length)
                                      (later! (λ () (send pane show-unfinished! string from length))))
                            #:commit! (λ (string) (later! (λ () (type! string))))
                            #:caret-rectangle (λ () caret-rectangle)))

    (define/private (type! string)
      (send pane do! (λ (document) (send document type! string))))
    (define/private (finish-composing!)
      (define text (and composes-in-place? (take-unfinished! (get-client-handle))))
      (when text
        (send pane show-unfinished! "" 0 0)
        (type! text)))

    (define/override (close)
      (when composes-in-place?
        (detach-input-method! (get-client-handle)))
      (super close))

    (define/override (on-event event)
      (define-values (x y) (values (send event get-x) (send event get-y)))
      (case (send event get-event-type)
        [(motion enter) (send pane point! x y)]
        [(leave) (send pane leave!)]
        [(left-down)
         (finish-composing!)
         (focus)
         (send pane press! x y
               #:times (count-presses event 3)
               #:extend? (send event get-shift-down)
               #:add? (send event get-alt-down))]
        [(left-up) (send pane release! x y)])
      (set-cursor (if (eq? (get-field hovered pane) 'thumb) #f over-text)))

    (define/override (on-char event)
      (define distance (* wheel-step (send event get-wheel-steps)))
      (case (send event get-key-code)
        [(wheel-up) (send pane scroll-by! 0 (- distance))]
        [(wheel-down) (send pane scroll-by! 0 distance)]
        [(wheel-left) (send pane scroll-by! (- distance) 0)]
        [(wheel-right) (send pane scroll-by! distance 0)]
        [else
         (unless (send pane composing?)
           (define action (action-for event (send pane lines-in-page)))
           (if action (send pane do! action) (super on-char event)))]))))

(module+ test
  (require ffi/unsafe
           ffi/unsafe/objc
           rackunit
           "document.rkt"
           "pane.rkt"
           "text.rkt"
           "../drawing/layout.rkt")

  (define frame (new frame% [label ""] [width 400] [height 300]))
  (define fixed (type (λ (font text) (* 10 (string-length text))) (λ (font) 20)))
  (define (open content)
    (define document (new document% [content content]))
    (define pane (new code-pane% [document document] [post void] [redraw void]))
    (define canvas (new code-canvas% [parent frame] [pane pane] [get-painter void] [automatic? #f]))
    (send pane items fixed 400 300 0)
    (values document canvas))
  (define left 54)
  (define (mouse! canvas kind x y time #:option? [option? #f])
    (send canvas on-event
          (new mouse-event% [event-type kind] [x x] [y y] [time-stamp time] [alt-down option?]
               [left-down (eq? kind 'left-down)])))
  (define (selected document) (selected-strings (send document get-text)))
  (define (carets document) (length (text-selections (send document get-text))))

  (test-case "the mouse places carets and takes words and lines"
    (define-values (document canvas) (open "one two\nthree"))
    (mouse! canvas 'left-down (+ left 45) 5 1000)
    (mouse! canvas 'left-up (+ left 45) 5 1010)
    (check-equal? (selected document) '(""))
    (mouse! canvas 'left-down (+ left 45) 5 1100)
    (check-equal? (selected document) '("two"))
    (mouse! canvas 'left-up (+ left 45) 5 1110)
    (mouse! canvas 'left-down (+ left 45) 5 1200)
    (check-equal? (selected document) '("one two\n"))
    (mouse! canvas 'left-up (+ left 45) 5 1210)
    (mouse! canvas 'left-down left 5 9000)
    (mouse! canvas 'left-up left 5 9010)
    (mouse! canvas 'left-down left 25 19000 #:option? #t)
    (check-equal? (carets document) 2))

  (when (eq? (system-type 'os) 'macosx)
    (import-class NSString)
    (define-cstruct _range ([location _ulong] [length _ulong]))
    (define-cstruct _point ([x _double] [y _double]))
    (define (system-string string) (tell NSString stringWithUTF8String: #:type _string/utf-8 string))
    (define (handle-waiting-events!)
      (when (yield) (handle-waiting-events!)))
    (define (view-of canvas) (send canvas get-client-handle))
    (define (compose! canvas string)
      (tellv (view-of canvas) setMarkedText: #:type _id (system-string string)
             selectedRange: #:type _range (make-range (string-length string) 0))
      (handle-waiting-events!))
    (define (commit! canvas string)
      (tellv (view-of canvas) insertText: #:type _id (system-string string))
      (handle-waiting-events!))
    (define (content document) (send document get-string))
    (import-class NSEvent)
    (define (press-key! canvas code characters)
      (define string (system-string characters))
      (tellv (view-of canvas) keyDown:
             (tell NSEvent keyEventWithType: #:type _ulong 10
                   location: #:type _point (make-point 0.0 0.0)
                   modifierFlags: #:type _ulong 0
                   timestamp: #:type _double 0.0
                   windowNumber: #:type _long 0
                   context: #f
                   characters: string
                   charactersIgnoringModifiers: string
                   isARepeat: #:type _BOOL #f
                   keyCode: #:type _ushort code))
      (handle-waiting-events!))
    (define (press-backspace! canvas) (press-key! canvas 51 "\u7F"))

    (test-case "backspace deletes before the caret, also after composed text was cancelled or left"
      (define-values (document canvas) (open "abcdef"))
      (send document select! move 'line-end)
      (press-backspace! canvas)
      (check-equal? (content document) "abcde")
      (send document select! move 'left)
      (compose! canvas "ㄓ")
      (compose! canvas "")
      (press-backspace! canvas)
      (check-equal? (content document) "abce")
      (compose! canvas "ㄓ")
      (mouse! canvas 'left-down (+ left 10) 5 1000)
      (check-equal? (content document) "abcㄓe")
      (press-backspace! canvas)
      (check-equal? (content document) "bcㄓe"))

    (test-case "composed text reaches the document when it is finished"
      (define-values (document canvas) (open "ab"))
      (compose! canvas "ㄓㄨㄥ")
      (check-true (tell #:type _bool (view-of canvas) hasMarkedText))
      (check-equal? (range-length (tell #:type _range (view-of canvas) markedRange)) 3)
      (check-equal? (content document) "ab")
      (commit! canvas "中文")
      (check-false (tell #:type _bool (view-of canvas) hasMarkedText))
      (check-equal? (content document) "中文ab")
      (send document undo!)
      (check-equal? (content document) "ab"))

    (test-case "composed text is written at every caret"
      (define-values (document canvas) (open "a\nb"))
      (send document select! add-caret 1)
      (compose! canvas "ㄓ")
      (commit! canvas "中")
      (check-equal? (content document) "中a\n中b"))

    (test-case "cancelled text leaves nothing behind"
      (define-values (document canvas) (open "ab"))
      (compose! canvas "ㄓ")
      (compose! canvas "")
      (check-false (tell #:type _bool (view-of canvas) hasMarkedText))
      (check-equal? (content document) "ab"))

    (test-case "pressing the mouse finishes the text where it was composed"
      (define-values (document canvas) (open "ab"))
      (compose! canvas "ㄓ")
      (mouse! canvas 'left-down (+ left 100) 5 1000)
      (check-equal? (content document) "ㄓab")
      (check-equal? (spot-column (selection-caret (main-selection (send document get-text)))) 3))

    (test-case "text that was not composed arrives as keys"
      (define-values (document canvas) (open "ab"))
      (commit! canvas "😀")
      (check-equal? (content document) "😀ab")))
)
