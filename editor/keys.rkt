#lang racket/gui

(provide action-for)

(require framework/preferences
         syntax-color/racket-indentation
         "indentation.rkt"
         "text.rkt"
         "../drawing/shortcut.rkt"
         (only-in "../overlay.rkt" plain-character?))

(define (command key) (shortcut key #:command? #t))
(define mac? (eq? (system-type 'os) 'macosx))

(define shortcuts
  (list (cons (command #\z) (λ (document) (send document undo!)))
        (cons (shortcut #\z #:command? #t #:shift? #t) (λ (document) (send document redo!)))
        (cons (command #\a) (λ (document) (send document select! select-all)))
        (cons (command #\d) (λ (document) (send document select! select-next-occurrence)))
        (cons (command #\c) (λ (document) (copy! document)))
        (cons (command #\x) (λ (document) (when (copy! document) (send document edit! 'cutting insert ""))))
        (cons (command #\v) (λ (document) (paste! document)))
        (cons (shortcut 'up #:command? #t #:option? #t) (λ (document) (send document select! add-caret -1)))
        (cons (shortcut 'down #:command? #t #:option? #t) (λ (document) (send document select! add-caret 1)))
        (cons (shortcut 'escape) (λ (document) (send document select! keep-main)))))

(define (copy! document)
  (define copied (send document copy))
  (when copied
    (send the-clipboard set-clipboard-string copied (current-milliseconds)))
  copied)
(define (paste! document)
  (define string (send the-clipboard get-clipboard-string (current-milliseconds)))
  (unless (string=? string "")
    (send document paste! string)))

(define (motion-for key command? option?)
  (case key
    [(left) (cond [command? 'line-start] [option? 'word-left] [else 'left])]
    [(right) (cond [command? 'line-end] [option? 'word-right] [else 'right])]
    [(up) (and command? 'document-start)]
    [(down) (and command? 'document-end)]
    [(home) (if command? 'document-start 'line-start)]
    [(end) (if command? 'document-end 'line-end)]
    [else #f]))
(define (lines-for key page)
  (case key
    [(up) -1]
    [(down) 1]
    [(prior) (- page)]
    [(next) page]
    [else #f]))

(define (usual-key event)
  (define key (send event get-key-code))
  (if (and mac? (send event get-control-down) (not (send event get-meta-down)) (not (send event get-alt-down)))
      (case key
        [(#\a) (values 'home #f)]
        [(#\e) (values 'end #f)]
        [(#\b) (values 'left #f)]
        [(#\f) (values 'right #f)]
        [(#\p) (values 'up #f)]
        [(#\n) (values 'down #f)]
        [(#\h) (values #\backspace #f)]
        [(#\d) (values #\rubout #f)]
        [(#\k) (values #\rubout #t)]
        [else (values key #f)])
      (values key (if mac? (send event get-meta-down) (send event get-control-down)))))

(define (action-for event page)
  (define-values (key command?) (usual-key event))
  (define option? (send event get-alt-down))
  (define select? (send event get-shift-down))
  (define (found) (assf (λ (shown) (pressed? shown event)) shortcuts))
  (define (deletion motion motion-of-word motion-to-edge)
    (define chosen (cond [command? motion-to-edge] [option? motion-of-word] [else motion]))
    (λ (document) (send document edit! 'deleting delete chosen)))
  (cond
    [(found) => cdr]
    [(motion-for key command? option?)
     => (λ (motion) (λ (document) (send document select! move motion select?)))]
    [(lines-for key page)
     => (λ (count) (λ (document) (send document select! move-lines count select?)))]
    [else
     (case key
       [(#\backspace) (deletion 'left 'word-left 'back-to-line-start)]
       [(#\rubout) (deletion 'right 'word-right 'on-to-line-end)]
       [(#\return numpad-enter) (λ (document) (send document edit-code! 'newline newline-and-indent (head-type)))]
       [(#\tab) (λ (document) (send document edit-code! 'indenting indent-lines (head-type)))]
       [else (and (plain-character? event) (λ (document) (type! document key)))])]))

(define (head-type)
  (racket-tabify-table->head-sexp-type (preferences:get 'framework:tabify)))
(define (type! document key)
  (if (and (memv key '(#\) #\] #\})) (preferences:get 'framework:fixup-parens))
      (send document close! (string key))
      (send document type! (string key))))

(module+ test
  (require rackunit
           "document.rkt")

  (define (press document key #:command? [command? #f] #:option? [option? #f] #:shift? [shift? #f])
    (define event
      (new key-event% [key-code key] [alt-down option?] [shift-down shift?]
           [meta-down (and mac? command?)] [control-down (and (not mac?) command?)]))
    (define action (action-for event 10))
    (and action (begin (action document) #t)))
  (define (content document) (send document get-string))

  (test-case "keys write, delete and move as everywhere on the system"
    (define document (new document% [content "one two"]))
    (press document 'end)
    (press document #\space)
    (press document #\中)
    (check-equal? (content document) "one two 中")
    (press document #\backspace)
    (press document #\backspace #:option? #t)
    (check-equal? (content document) "one ")
    (press document 'left #:command? #t)
    (press document 'right #:option? #t #:shift? #t)
    (press document #\x)
    (check-equal? (content document) "x ")
    (press document #\z #:command? #t)
    (press document #\z #:command? #t)
    (check-equal? (content document) "one two 中")
    (press document #\z #:command? #t #:shift? #t)
    (check-equal? (content document) "one "))

  (when mac?
    (test-case "the control keys of the Mac move and delete"
      (define document (new document% [content "one two\nthree"]))
      (define (press-control key)
        ((action-for (new key-event% [key-code key] [control-down #t]) 10) document))
      (for-each press-control '(#\e #\h #\b #\d #\n #\a #\f #\k))
      (check-equal? (content document) "one t\nt")))

  (test-case "enter and tab indent the code, a closing parenthesis fits the one it closes"
    (define document (new document% [content "#lang racket\n"]))
    (send document color-for! 1000 0)
    (press document 'down #:command? #t)
    (for ([key "(define (f x)\r[g x)\r)"])
      (press document key)
      (send document color-for! 1000 0))
    (check-equal? (content document) "#lang racket\n(define (f x)\n  [g x]\n  )")
    (press document #\tab)
    (check-equal? (content document) "#lang racket\n(define (f x)\n  [g x]\n  )"))

  (test-case "keys add carets and leave them"
    (define document (new document% [content "a a\na"]))
    (press document #\d #:command? #t)
    (press document #\d #:command? #t)
    (press document #\b)
    (check-equal? (content document) "b b\na")
    (press document 'escape)
    (press document #\c)
    (check-equal? (content document) "b bc\na")
    (press document 'up #:command? #t)
    (press document 'down #:command? #t #:option? #t)
    (press document #\x)
    (check-equal? (content document) "xb bc\nxa"))

  (test-case "keys that mean nothing here are left to others"
    (define document (new document%))
    (check-false (press document #\s #:command? #t))
    (check-false (press document 'f5))
    (check-false (press document #\nul))))
