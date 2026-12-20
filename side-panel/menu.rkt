#lang racket/gui

(provide add-version-control-items!
         unbind-cmd+k!)

(require "../drawing/shortcut.rkt")

(define (add-version-control-items! menu show-changes!)
  (for ([label '("Version Control" "Commits to Push" "Commits to Pull")]
        [direction '(#f outgoing incoming)])
    (new menu-item% [parent menu] [label label]
         [callback (λ (_item _event) (show-changes! direction))])))

(define (unbind-cmd+k! menu-bar)
  (define-values (key prefix) (menu-shortcut (shortcut #\k #:command? #t)))
  (for* ([menu (in-list (send menu-bar get-items))]
         [item (in-list (send menu get-items))]
         #:when (and (is-a? item selectable-menu-item<%>)
                     (eqv? (send item get-shortcut) key)
                     (equal? (send item get-shortcut-prefix) prefix)))
    (send item set-shortcut #f)))

(module+ test
  (require rackunit)

  (define command (get-default-shortcut-prefix))
  (define frame (new frame% [label ""]))
  (define menu-bar (new menu-bar% [parent frame]))
  (define chosen '())
  (define (choose! name) (set! chosen (append chosen (list name))))
  (define (put! menu label key prefix)
    (new menu-item% [parent menu] [label label] [shortcut key] [shortcut-prefix prefix]
         [callback (λ (_item _event) (choose! label))]))

  (define edit (new menu% [parent menu-bar] [label "Edit"]))
  (put! edit "Spelling" #\k (cons 'shift command))
  (define view (new menu% [parent menu-bar] [label "View"]))
  (add-version-control-items! view choose!)
  (define racket-menu (new menu% [parent menu-bar] [label "Racket"]))
  (define quit (put! racket-menu "Force Quit" #\k command))
  (put! racket-menu "Run" #\r command)
  (unbind-cmd+k! menu-bar)

  (define (chosen-by act!)
    (set! chosen '())
    (act!)
    chosen)
  (define (press! key #:shift? [shift? #f])
    (define mac? (eq? (system-type 'os) 'macosx))
    (chosen-by
     (λ ()
       (send frame on-menu-char
             (new key-event% [key-code key] [shift-down shift?] [meta-down mac?] [control-down (not mac?)])))))
  (define (pick! item)
    (chosen-by (λ () (send item command (new control-event% [event-type 'menu])))))

  (test-case "the menu shows the changes, the commits to push and the commits to pull"
    (check-equal? (map (λ (item) (cons (send item get-label) (pick! item))) (send view get-items))
                  '(("Version Control" #f) ("Commits to Push" outgoing) ("Commits to Pull" incoming))))

  (test-case "no key pushes or pulls by accident"
    (check-equal? (filter-map (λ (item) (send item get-shortcut)) (send view get-items)) '()))

  (test-case "cmd+k by accident does not quit the program, the menu still does"
    (check-equal? (press! #\k) '())
    (check-equal? (pick! quit) '("Force Quit")))

  (test-case "the other keys of DrRacket still work"
    (check-equal? (press! #\r) '("Run"))
    (check-equal? (press! #\k #:shift? #t) '("Spelling"))))
