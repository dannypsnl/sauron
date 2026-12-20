#lang racket/gui

(provide current-file
         remembering-place
         go-back!
         go-forward!)

(require framework)

(struct place (target position) #:transparent)

(define behind '())
(define ahead '())

(define (remembering-place act)
  (define from (current-place))
  (act)
  (unless (or (not from) (equal? from (current-place)))
    (set! behind (cons from behind))
    (set! ahead '())))

(define (go-back!)
  (set!-values (behind ahead) (travel behind ahead)))
(define (go-forward!)
  (set!-values (ahead behind) (travel ahead behind)))

(define (travel places others)
  (define here (current-place))
  (let visit-next ([places places])
    (match places
      ['() (values '() others)]
      [(cons next further)
       (cond
         [(equal? next here) (visit-next further)]
         [(visit! next) (values further (if here (cons here others) others))]
         [else (visit-next further)])])))

(define (drracket-frame? frame)
  (object-method-arity-includes? frame 'get-current-tab 0))

(define (current-place)
  (define frame (send (group:get-the-frame-group) get-active-frame))
  (and frame
       (drracket-frame? frame)
       (let ([definitions (send (send frame get-current-tab) get-defs)])
         (place (or (send definitions get-filename) definitions)
                (send definitions get-start-position)))))

(define (current-file)
  (define here (current-place))
  (and here (path? (place-target here)) (place-target here)))

(define (visit! to)
  (match-define (place target position) to)
  (define definitions (if (path? target) (open-file target) (show-untitled target)))
  (when definitions
    (send definitions set-position (min position (send definitions last-position)))
    (define canvas (send definitions get-canvas))
    (when canvas (send canvas focus)))
  (and definitions #t))

(define (open-file path)
  (define frame (and (file-exists? path) (handler:edit-file path)))
  (and frame
       (drracket-frame? frame)
       (send (send frame get-current-tab) get-defs)))

(define (show-untitled definitions)
  (for*/first ([frame (in-list (send (group:get-the-frame-group) get-frames))]
               #:when (drracket-frame? frame)
               [tab (in-list (send frame get-tabs))]
               #:when (eq? definitions (send tab get-defs)))
    (send frame change-to-tab tab)
    (send frame show #t)
    definitions))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define directory (normalize-path (make-temporary-directory)))
  (define (file name)
    (define path (build-path directory name))
    (display-to-file "0123456789" path)
    path)

  (define fake-tab%
    (class object%
      (init path)
      (define definitions (new text%))
      (if path
          (send definitions load-file path)
          (send definitions insert "untitled"))
      (super-new)
      (define/public (get-defs) definitions)))
  (define fake-frame%
    (class frame:text%
      (super-new)
      (define tabs '())
      (define current #f)
      (define/override (show on?) (void))
      (define/public (get-tabs) tabs)
      (define/public (get-current-tab) current)
      (define/public (change-to-tab tab) (set! current tab))
      (define/public (open path)
        (define tab
          (or (findf (λ (tab) (and path (equal? path (send (send tab get-defs) get-filename)))) tabs)
              (new fake-tab% [path path])))
        (set! tabs (cons tab (remq tab tabs)))
        (set! current tab))
      (define/public (close-tab path)
        (set! tabs (filter (λ (tab) (not (equal? path (send (send tab get-defs) get-filename)))) tabs)))))
  (define frame (new fake-frame%))
  (send (group:get-the-frame-group) set-active-frame frame)
  (handler:insert-format-handler "test" (λ (_) #t) (λ (path) (send frame open path) frame))

  (define (definitions) (send (send frame get-current-tab) get-defs))
  (define (here) (list (send (definitions) get-filename) (send (definitions) get-start-position)))
  (define (jump! path position)
    (remembering-place
     (λ ()
       (send frame open path)
       (send (definitions) set-position position))))

  (define-values (a b c) (values (file "a.rkt") (file "b.rkt") (file "c.rkt")))
  (send frame open #f)
  (send (definitions) set-position 3)
  (jump! a 1)
  (jump! a 5)
  (jump! b 2)

  (test-case "going back and forward visits the same places, also after a tab was closed"
    (go-back!)
    (check-equal? (here) (list a 5))
    (send frame close-tab b)
    (go-back!)
    (check-equal? (here) (list a 1))
    (go-back!)
    (check-equal? (here) (list #f 3))
    (go-back!)
    (check-equal? (here) (list #f 3))
    (go-forward!)
    (go-forward!)
    (go-forward!)
    (check-equal? (here) (list b 2))
    (go-forward!)
    (check-equal? (here) (list b 2)))

  (test-case "a jump that goes nowhere is not remembered"
    (remembering-place void)
    (go-back!)
    (check-equal? (here) (list a 5))
    (go-forward!))

  (test-case "a deleted file is skipped, a new jump forgets what was ahead"
    (jump! c 0)
    (jump! a 7)
    (delete-file c)
    (go-back!)
    (check-equal? (here) (list b 2))
    (jump! b 9)
    (go-forward!)
    (check-equal? (here) (list b 9)))

  (send (group:get-the-frame-group) remove-frame frame)
  (delete-directory/files directory))
