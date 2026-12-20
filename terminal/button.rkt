#lang racket/gui

(provide terminal-button%
         add-terminal-items!)

(require framework/preferences
         "open.rkt"
         "../drawing/small-button.rkt"
         "../version-control/dialog.rkt")

(define (ask-command parent command-now)
  (get-text-from-user "Other Terminal" "Command, started in the folder of the project:" parent command-now
                      #:validate non-empty-string?))

(define (open-chosen! parent)
  (define project (preferences:get 'current-project))
  (open-terminal! (preferences:get terminal-key) (or project (find-system-path 'home-dir))
                  (λ (trouble)
                    ((current-message-box) "Terminal" (format "The terminal could not be opened.\n\n~a" trouble)
                                           "OK" #f #f parent '(default=1 caution)))))

(define (add-choices! menu parent #:then [then void] #:ask [ask ask-command] #:installed [installed (installed-terminals)])
  (define chosen (preferences:get terminal-key))
  (define (choose! terminal)
    (preferences:set terminal-key terminal)
    (then))
  (for ([terminal (in-list (if (or (not chosen) (member chosen installed)) installed (append installed (list chosen))))])
    (define item
      (new checkable-menu-item% [parent menu] [label (name-of terminal)] [callback (λ _ (choose! terminal))]))
    (send item check (equal? terminal chosen)))
  (new separator-menu-item% [parent menu])
  (new menu-item% [parent menu] [label "Other…"]
       [callback (λ _
                   (define line (ask parent (match chosen [(command line) line] [_ ""])))
                   (when line (choose! (command line))))]))

(define (name-of terminal)
  (string-replace (match terminal [(app name) name] [(command line) line]) "&" "&&"))

(define (add-terminal-items! menu parent)
  (new menu-item% [parent menu] [label "Open Terminal"]
       [demand-callback (λ (item) (send item enable (and (preferences:get terminal-key) #t)))]
       [callback (λ _ (open-chosen! parent))])
  (new menu% [parent menu] [label "Choose Terminal"]
       [demand-callback
        (λ (choices)
          (for ([item (in-list (send choices get-items))]) (send item delete))
          (add-choices! choices parent))]))

(define terminal-button%
  (class small-button%
    (init-field [open! (λ () (open-chosen! (send this get-top-level-window)))]
                [pop-up! (λ (menu) (send this popup-menu menu 0 small-button-size))]
                [ask ask-command] [installed installed-terminals])
    (super-new [label "Open terminal, right click to choose another"] [key #f]
               [lines '(((6 . 7) (11 . 12) (6 . 17)) ((12 . 17) (18 . 17)))]
               [act! (λ () (if (preferences:get terminal-key) (open!) (pop-up! (choices))))])
    (define/private (choices)
      (define menu (new popup-menu%))
      (add-choices! menu (send this get-top-level-window) #:then open! #:ask ask #:installed (installed))
      menu)
    (define/override (on-event event)
      (super on-event event)
      (when (eq? (send event get-event-type) 'right-down)
        (pop-up! (choices))))))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)
  (set-terminal-default!)

  (define opened 0)
  (define menu #f)
  (define button
    (new terminal-button% [parent (new frame% [label ""])]
         [open! (λ () (set! opened (add1 opened)))] [pop-up! (λ (shown) (set! menu shown))]
         [ask (λ (_parent _before) "kitty --single-instance")]
         [installed (λ () (list (app "Rex") (app "Terminal")))]))
  (define (press! . kinds)
    (set!-values (opened menu) (values 0 #f))
    (for ([kind (in-list kinds)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12]))))
  (define (offered)
    (for/list ([item (send menu get-items)] #:when (is-a? item checkable-menu-item%))
      (cons (send item get-label) (send item is-checked?))))
  (define (choose! label)
    (define item
      (findf (λ (item) (and (is-a? item labelled-menu-item<%>) (equal? (send item get-label) label))) (send menu get-items)))
    (send item command (new control-event% [event-type 'menu])))

  (test-case "the first click asks which terminal to use, the next ones open it"
    (press! 'left-down 'left-up)
    (check-equal? (list opened (offered)) '(0 (("Rex" . #f) ("Terminal" . #f))))
    (choose! "Rex")
    (check-equal? (list opened (preferences:get terminal-key)) (list 1 (app "Rex")))
    (press! 'left-down 'left-up)
    (check-equal? (list opened menu) '(1 #f)))

  (test-case "a right click chooses another one, a typed command stays in the list"
    (press! 'right-down)
    (check-equal? (offered) '(("Rex" . #t) ("Terminal" . #f)))
    (choose! "Other…")
    (check-equal? (preferences:get terminal-key) (command "kitty --single-instance"))
    (press! 'right-down)
    (check-equal? (offered) '(("Rex" . #f) ("Terminal" . #f) ("kitty --single-instance" . #t)))))
