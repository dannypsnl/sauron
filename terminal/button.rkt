#lang racket/gui

(provide terminal-button%
         add-terminal-items!)

(require framework/preferences
         "open.rkt"
         "pty.rkt"
         "../drawing/small-button.rkt"
         "../version-control/dialog.rkt")

(define (ask-command parent command-now)
  (get-text-from-user "Other Terminal" "Command, started in the folder of the project:" parent command-now
                      #:validate non-empty-string?))

(define ((open-outside! parent) terminal)
  (define project (preferences:get 'current-project))
  (open-terminal! terminal (or project (find-system-path 'home-dir))
                  (λ (trouble)
                    ((current-message-box) "Terminal" (format "The terminal could not be opened.\n\n~a" trouble)
                                           "OK" #f #f parent '(default=1 caution)))))

(define (add-outside-items! menu parent #:open! [open! (open-outside! parent)] #:ask [ask ask-command]
                            #:installed [installed (installed-terminals)])
  (define typed (preferences:get terminal-key))
  (for ([terminal (in-list (if (command? typed) (remove-duplicates (append installed (list typed))) installed))])
    (new menu-item% [parent menu] [label (format "Open in ~a" (name-of terminal))]
         [callback (λ _ (open! terminal))]))
  (new separator-menu-item% [parent menu])
  (new menu-item% [parent menu] [label "Other…"]
       [callback (λ _
                   (define line (ask parent (match typed [(command line) line] [_ ""])))
                   (when line
                     (preferences:set terminal-key (command line))
                     (open! (command line))))]))

(define (name-of terminal)
  (string-replace (match terminal [(app name) name] [(command line) line]) "&" "&&"))

(define (add-terminal-items! menu parent #:toggle! toggle! #:shown? shown?)
  (when terminal-supported?
    (new checkable-menu-item% [parent menu] [label "Terminal"]
         [demand-callback (λ (item) (send item check (shown?)))]
         [callback (λ _ (toggle!))]))
  (new menu% [parent menu] [label "Terminal Outside DrRacket"]
       [demand-callback
        (λ (choices)
          (for ([item (in-list (send choices get-items))]) (send item delete))
          (add-outside-items! choices parent))]))

(define terminal-button%
  (class small-button%
    (init-field toggle!
                [open! (λ (terminal) ((open-outside! (send this get-top-level-window)) terminal))]
                [pop-up! (λ (menu) (send this popup-menu menu 0 small-button-size))]
                [ask ask-command] [installed installed-terminals] [supported? terminal-supported?])
    (super-new [label "Show/hide terminal, right click to open one outside DrRacket"] [key #f]
               [lines '(((6 . 7) (11 . 12) (6 . 17)) ((12 . 17) (18 . 17)))]
               [act! (λ () (if supported? (toggle!) (offer-outside!)))])
    (define/private (offer-outside!)
      (define menu (new popup-menu%))
      (add-outside-items! menu (send this get-top-level-window) #:open! open! #:ask ask #:installed (installed))
      (pop-up! menu))
    (define/override (on-event event)
      (super on-event event)
      (when (eq? (send event get-event-type) 'right-down)
        (offer-outside!)))))

(module+ test
  (require rackunit
           "../test-preferences.rkt")

  (isolate-preferences!)
  (set-terminal-default!)

  (define toggled 0)
  (define opened #f)
  (define menu #f)
  (define (make-button #:supported? supported?)
    (new terminal-button% [parent (new frame% [label ""])] [supported? supported?]
         [toggle! (λ () (set! toggled (add1 toggled)))] [open! (λ (terminal) (set! opened terminal))]
         [pop-up! (λ (shown) (set! menu shown))]
         [ask (λ (_parent _before) "kitty --single-instance")]
         [installed (λ () (list (app "Rex") (app "Terminal")))]))
  (define button (make-button #:supported? #t))
  (define (press! button . kinds)
    (set!-values (toggled opened menu) (values 0 #f #f))
    (for ([kind (in-list kinds)])
      (send button on-event (new mouse-event% [event-type kind] [x 12] [y 12]))))
  (define (items) (filter (λ (item) (is-a? item labelled-menu-item<%>)) (send menu get-items)))
  (define (offered) (map (λ (item) (send item get-label)) (items)))
  (define (choose! label)
    (send (findf (λ (item) (equal? (send item get-label) label)) (items))
          command (new control-event% [event-type 'menu])))

  (test-case "a click shows or hides the terminal in DrRacket and opens no other program"
    (press! button 'left-down 'left-up)
    (check-equal? (list toggled opened menu) '(1 #f #f)))

  (test-case "a right click offers the terminals outside DrRacket, a typed command stays in the list"
    (press! button 'right-down)
    (check-equal? (list toggled opened (offered)) '(0 #f ("Open in Rex" "Open in Terminal" "Other…")))
    (choose! "Open in Rex")
    (check-equal? opened (app "Rex"))
    (choose! "Other…")
    (check-equal? opened (command "kitty --single-instance"))
    (press! button 'right-down)
    (check-equal? (offered) '("Open in Rex" "Open in Terminal" "Open in kitty --single-instance" "Other…")))

  (test-case "a click offers the terminals outside where DrRacket cannot show one"
    (press! (make-button #:supported? #f) 'left-down 'left-up)
    (check-equal? toggled 0)
    (check-equal? (length (offered)) 4)))
