#lang racket/gui

(provide editor-frame%)

(require "canvas.rkt"
         "document.rkt"
         "pane.rkt"
         "searched.rkt"
         "text.rkt"
         "../overlay.rkt"
         "../search/bar.rkt"
         "../search/keys.rkt"
         "../search/search.rkt"
         "../drawing/mixin.rkt"
         "../drawing/shortcut.rkt")

(define save-key (shortcut #\s #:command? #t))
(define close-key (shortcut #\w #:command? #t))

(define editor-frame%
  (class (drawing-mixin frame%)
    (init-field file)
    (super-new [label ""])
    (inherit set-label modified keep-canvas! redraw! get-painter show-unavailable! close-canvases! show)

    (define document
      (new document% [content (if (file-exists? file) (file->string file) "")] [on-change (λ () (document-changed!))]))
    (define canvas #f)
    (define content (new vertical-panel% [parent this]))
    (define above-code (new vertical-panel% [parent content] [stretchable-height #f]))
    (define pane
      (new code-pane% [document document] [redraw (λ () (when canvas (redraw! canvas)))]
           [post (λ (event) (queue-callback event #f))]
           [marks-between (λ (first-line end-line) (send searched marks-between first-line end-line))]))
    (define searched
      (new searched-document% [document document] [reveal! (λ () (send pane changed!))]
           [redraw! (λ () (when canvas (redraw! canvas)))]))
    (define finder (new search% [on-change (λ () (send bar search-changed!))]))
    (define bar
      (new search-bar% [parent above-code] [style '(deleted)] [search finder] [leave! (λ () (hide-search!))]))
    (define/public (get-search-bar) bar)
    (define (document-changed!)
      (show-name!)
      (send searched document-changed!))

    (define/private (open-search!)
      (define words (selected-strings (send document get-text)))
      (send bar show! #t)
      (send finder search-in! searched)
      (when (and (null? (cdr words)) (non-empty-string? (car words)) (not (string-contains? (car words) "\n")))
        (send bar look-for! (car words))))
    (define/private (find!)
      (open-search!)
      (send bar focus-field!))
    (define/private (step! direction)
      (unless (send bar shown?) (open-search!))
      (send finder step! direction))
    (define/private (hide-search!)
      (send bar show! #f)
      (send finder search-in! #f)
      (send canvas focus))
    (define/private (show-replace!)
      (define on? (not (and (send bar shown?) (send bar replace-shown?))))
      (unless (send bar shown?) (find!))
      (send bar show-replace! on?))
    (define/public (get-document) document)
    (define/public (get-pane) pane)
    (define/public (get-canvas) canvas)

    (define/override (get-content) content)
    (define/override (add-canvases!)
      (set! canvas
            (new code-canvas% [parent content] [pane pane] [get-painter (λ () (get-painter))]
                 [on-error (λ (e) (queue-callback (λ () (show-unavailable! (exn-message e)))))]))
      (keep-canvas! canvas pane)
      (send canvas focus)
      (send pane color!))

    (define shown-name #f)
    (define (show-name!)
      (define changed? (send document modified?))
      (define name (path->string (file-name-from-path file)))
      (define shown (if changed? (string-append name " •") name))
      (unless (equal? shown shown-name)
        (set! shown-name shown)
        (set-label shown)
        (modified changed?)))
    (show-name!)

    (define/public (save!)
      (with-handlers ([exn:fail:filesystem?
                       (λ (e) (message-box "Save" (exn-message e) this '(ok stop)) #f)])
        (call-with-atomic-output-file file
          (λ (port _path) (write-string (send document get-string) port)))
        (send document mark-saved!)
        #t))

    (define/public (ask-to-save)
      (message-box/custom "Unsaved Changes"
                          (format "Save the changes to ~a?" (file-name-from-path file))
                          "Save" "Cancel" "Don't Save" this '(default=1 caution) 2))
    (define/augment (can-close?)
      (or (not (send document modified?))
          (case (ask-to-save)
            [(1) (save!)]
            [(3) #t]
            [else #f])))
    (define/augment (on-close)
      (send finder search-in! #f)
      (send bar close-canvases!)
      (close-canvases!))

    (define/override (on-subwindow-char receiver event)
      (cond
        [(pressed? save-key event) (save!) #t]
        [(pressed? close-key event)
         (when (send this can-close?)
           (send this on-close)
           (show #f))
         #t]
        [(pressed? find-key event) (find!) #t]
        [(pressed? next-key event) (step! 'forward) #t]
        [(pressed? previous-key event) (step! 'backward) #t]
        [(pressed? replace-key event) (show-replace!) #t]
        [(not (send bar owns? receiver)) (super on-subwindow-char receiver event)]
        [(send bar press-key! receiver event) #t]
        [(plain-character? event) #f]
        [else (super on-subwindow-char receiver event)]))))

(module+ test
  (require rackunit
           "text.rkt")

  (define file (make-temporary-file "editor-~a.rkt"))
  (define answer #f)
  (define asked 0)
  (define asking-frame%
    (class editor-frame%
      (super-new)
      (define/override (ask-to-save)
        (set! asked (add1 asked))
        answer)))
  (define (open content)
    (display-to-file content file #:exists 'truncate)
    (define frame (new asking-frame% [file file] [width 400] [height 300]))
    (send frame open-drawing!)
    frame)
  (define (press! frame key #:command? [command? #f])
    (define canvas (send frame get-canvas))
    (define event
      (new key-event% [key-code key]
           [meta-down (and command? (eq? (system-type 'os) 'macosx))]
           [control-down (and command? (not (eq? (system-type 'os) 'macosx)))]))
    (or (send frame on-subwindow-char canvas event)
        (send canvas on-char event)))
  (define (open? frame) (not (send (send frame get-canvas) closed?)))

  (test-case "unsaved changes are marked until they are saved"
    (define frame (open "a\r\nb"))
    (check-equal? (send frame get-label) (path->string (file-name-from-path file)))
    (press! frame #\x)
    (check-regexp-match #rx"•$" (send frame get-label))
    (press! frame #\s #:command? #t)
    (check-equal? (file->string file) "xa\r\nb")
    (check-false (regexp-match? #rx"•$" (send frame get-label)))
    (press! frame #\w #:command? #t)
    (check-equal? asked 0))

  (test-case "closing asks about unsaved changes"
    (define frame (open "a"))
    (press! frame #\x)
    (set! answer 2)
    (press! frame #\w #:command? #t)
    (check-equal? asked 1)
    (check-true (open? frame))
    (set! answer 1)
    (press! frame #\w #:command? #t)
    (check-false (open? frame))
    (check-equal? (file->string file) "xa")
    (define other (open "a"))
    (press! other #\x)
    (set! answer 3)
    (press! other #\w #:command? #t)
    (check-false (open? other))
    (check-equal? (file->string file) "a"))

  (test-case "find goes through the matches, replaces them as one step, and escape goes back to the code"
    (define frame (open "(area 1)\n(area 2)\n"))
    (define bar (send frame get-search-bar))
    (define document (send frame get-document))
    (define finder (get-field search bar))
    (define (settle!)
      (for ([_ 500] #:when (send finder looking?))
        (sleep 0.01)
        (let handle-events () (when (yield) (handle-events)))))
    (define (caret) (selection-start (main-selection (send document get-text))))
    (press! frame #\f #:command? #t)
    (send (send bar get-field-editor) fill! "area")
    (settle!)
    (check-equal? (selected-strings (send document get-text)) '("area"))
    (press! frame #\g #:command? #t)
    (check-equal? (caret) (spot 1 1))
    (send bar show-replace! #t)
    (send (send bar get-replacement-editor) fill! "size")
    (send bar act! 'replace-all)
    (settle!)
    (check-equal? (send document get-string) "(size 1)\n(size 2)\n")
    (send document undo!)
    (check-equal? (send document get-string) "(area 1)\n(area 2)\n")
    (settle!)
    (check-equal? (vector-length (send finder get-matches)) 2)
    (send bar act! 'close)
    (check-false (send bar shown?))
    (press! frame #\w #:command? #t)
    (check-false (open? frame)))

  (delete-file file))
