#lang racket/gui

(provide editor-frame%)

(require "canvas.rkt"
         "document.rkt"
         "pane.rkt"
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
      (new document% [content (if (file-exists? file) (file->string file) "")] [on-change (λ () (show-name!))]))
    (define canvas #f)
    (define content (new vertical-panel% [parent this]))
    (define pane
      (new code-pane% [document document] [redraw (λ () (when canvas (redraw! canvas)))]
           [post (λ (event) (queue-callback event #f))]))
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
      (close-canvases!))

    (define/override (on-subwindow-char receiver event)
      (cond
        [(pressed? save-key event) (save!) #t]
        [(pressed? close-key event)
         (when (send this can-close?)
           (send this on-close)
           (show #f))
         #t]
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

  (delete-file file))
