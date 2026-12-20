#lang racket/base

(provide breakpoints-pane%
         controls-pane%
         notice-pane%
         calls-pane%
         variables-pane%)

(require racket/class
         "model.rkt"
         "state.rkt"
         "views.rkt"
         "../drawing/pane.rkt")

(define breakpoints-pane%
  (class pane%
    (init-field model resize)
    (inherit-field type width height hovered shown-scroll)
    (super-new)
    (define/override (viewport+content)
      (breakpoints-extent type (get-field breakpoints model) height))
    (define/override (view)
      (breakpoints-view type width height #:breakpoints (get-field breakpoints model)
                        #:add? (send model can? 'add) #:hovered hovered #:scroll (round shown-scroll)))
    (define/override (drag! value x)
      (when (eq? value 'divider) (resize x)))
    (define/override (activate! value)
      (cond
        [(eq? value 'add) (send model add-breakpoint!)]
        [(breakpoint? value) (send model show-breakpoint! value)]
        [(removal? value) (send model remove-breakpoint! (removal-breakpoint value))]))))

(define controls-pane%
  (class pane%
    (init-field model)
    (inherit-field type width hovered)
    (super-new)
    (define/override (viewport+content) (values 0 0))
    (define/override (view)
      (controls-view type width #:phase (get-field phase model) #:name (get-field name model)
                     #:calls (get-field calls model) #:can? (λ (action) (send model can? action)) #:hovered hovered))
    (define/override (activate! action) (send model act! action))))

(define notice-pane%
  (class pane%
    (init-field model)
    (inherit-field type width height hovered)
    (super-new)
    (define/override (viewport+content) (values 0 0))
    (define/override (view)
      (notice-view type width height #:phase (get-field phase model) #:name (get-field name model)
                   #:can-start? (send model can? 'start) #:hovered hovered))
    (define/override (activate! action) (send model act! action))))

(define calls-pane%
  (class pane%
    (init-field model)
    (inherit-field type width height hovered shown-scroll)
    (super-new)
    (define/override (viewport+content) (calls-extent type (get-field calls model) height))
    (define/override (view)
      (calls-view type width height #:calls (get-field calls model)
                  #:file (get-field name model) #:selected (get-field selected model)
                  #:hovered hovered #:scroll (round shown-scroll)))
    (define/override (activate! value)
      (when (number? value)
        (send model select! value)))))

(define variables-pane%
  (class pane%
    (init-field model)
    (inherit-field type width height hovered shown-scroll)
    (super-new)
    (define/override (viewport+content) (variables-extent type (get-field variables model) height))
    (define/override (view)
      (variables-view type width height #:variables (get-field variables model)
                      #:describe (λ (shown) (send model description-of shown))
                      #:hovered hovered #:scroll (round shown-scroll)))))

(module+ test
  (require racket/list
           racket/match
           rackunit
           "test-session.rkt"
           "../drawing/layout.rkt")

  (define fixed (type (λ (_font text) (* 7 (string-length text))) (λ (_font) 14)))
  (define-values (pane-width pane-height) (values 640 160))

  (define (flatten-items items)
    (append-map (λ (item) (match item [(clip _ _ _ _ inner) (flatten-items inner)] [_ (list item)])) items))
  (define (draw pane) (flatten-items (send pane items fixed pane-width pane-height 0)))
  (define (texts pane) (filter-map (λ (item) (and (words? item) (words-text item))) (draw pane)))
  (define (click! pane value)
    (match-define (target left top width height _)
      (or (findf (λ (item) (and (target? item) (equal? (target-value item) value))) (draw pane))
          (error 'click! "not shown: ~a" value)))
    (define-values (x y) (values (+ left (/ width 2)) (+ top (/ height 2))))
    (send pane press! x y)
    (send pane release! x y))
  (define (offered pane) (filter-map (λ (item) (and (target? item) (target-value item))) (draw pane)))

  (define (call-with-panes use)
    (define session (new test-session%))
    (define model (new model% [session session] [post (λ (act) (act))] [on-change void]))
    (send model refresh!)
    (use session model
         (λ (pane%)
           (if (eq? pane% breakpoints-pane%)
               (new pane% [model model] [redraw void] [resize void])
               (new pane% [model model] [redraw void])))))

  (define loop-breakpoint (breakpoint 'tab 20 "a.rkt" 3 "(loop (add1 n))" 6))

  (test-case "without breakpoints the list says so"
    (call-with-panes
     (λ (_session _model make)
       (check-not-false (member "No breakpoints" (texts (make breakpoints-pane%)))))))

  (test-case "a breakpoint shows its file, line and code, and a click goes there"
    (call-with-panes
     (λ (session model make)
       (send session set-breakpoints! (list loop-breakpoint))
       (send model refresh!)
       (define pane (make breakpoints-pane%))
       (check-not-false (member "a.rkt:3" (texts pane)))
       (check-not-false (member "(loop (add1 n))" (texts pane)))
       (click! pane loop-breakpoint)
       (check-equal? (send session get-shown) loop-breakpoint)
       (check-equal? (get-field breakpoints model) (list loop-breakpoint)))))

  (test-case "the × removes the breakpoint without going there"
    (call-with-panes
     (λ (session model make)
       (send session set-breakpoints! (list loop-breakpoint))
       (send model refresh!)
       (click! (make breakpoints-pane%) (removal loop-breakpoint))
       (check-false (send session get-shown))
       (check-equal? (get-field breakpoints model) '()))))

  (test-case "Add sets a breakpoint by the cursor"
    (call-with-panes
     (λ (_session model make)
       (click! (make breakpoints-pane%) 'add)
       (check-equal? (map breakpoint-code (get-field breakpoints model)) '("(added)")))))

  (test-case "not debugging, the only action is to debug the current file"
    (call-with-panes
     (λ (session _model make)
       (check-equal? (offered (make controls-pane%)) '())
       (define notice (make notice-pane%))
       (check-not-false (member "Debug a.rkt" (texts notice)))
       (click! notice 'start)
       (check-equal? (send session get-acted) '(start))
       (check-equal? (offered notice) '()))))

  (test-case "the buttons follow the program: pause it while it runs, steer it while it is paused"
    (call-with-panes
     (λ (session model make)
       (define pane (make controls-pane%))
       (send model act! 'start)
       (check-equal? (sort (offered pane) symbol<?) '(pause stop))
       (send session pause-in! '(("(f 1)")))
       (send model refresh!)
       (check-equal? (sort (offered pane) symbol<?) '(go out over step stop))
       (check-not-false (member "Paused before a.rkt:1" (texts pane)))
       (click! pane 'over)
       (check-equal? (send session get-acted) '(start over)))))

  (test-case "a click on a call shows its variables"
    (call-with-panes
     (λ (session model make)
       (send session pause-in! '(("(f 1)" (a 1)) ("(g 2)" (b 2))))
       (send model refresh!)
       (define variables (make variables-pane%))
       (check-not-false (member "a" (texts variables)))
       (click! (make calls-pane%) 1)
       (check-not-false (member "b" (texts variables)))
       (check-false (member "a" (texts variables))))))

  (test-case "the call in the shown file has only its line, one in another file also has its name"
    (call-with-panes
     (λ (session model make)
       (send session pause-in! '(("(f 1)")))
       (send model refresh!)
       (check-not-false (member "1" (texts (make calls-pane%))))
       (send session rename! "b.rkt")
       (send model refresh!)
       (check-not-false (member "a.rkt:1" (texts (make calls-pane%)))))))

  (test-case "the button stays below the words above it, however narrow the panel"
    (call-with-panes
     (λ (_session _model make)
       (define notice (make notice-pane%))
       (for ([room '(120 200 400)])
         (define shown (send notice items fixed room pane-height 0))
         (define button-top (for/first ([item (in-list shown)] #:when (target? item)) (target-y item)))
         (define explanation (filter (λ (item) (and (words? item) (eq? (words-color item) 'dim))) shown))
         (for ([line (in-list explanation)])
           (check-true (< (+ 7 (words-middle line)) button-top)))))))

  (test-case "names and values stay inside their column"
    (call-with-panes
     (λ (session model make)
       (send session pause-in! (list (list (make-string 300 #\f) (list (string->symbol (make-string 300 #\n)) (make-string 300 #\v)))))
       (send model refresh!)
       (for ([pane (list (make calls-pane%) (make variables-pane%))])
         (for ([item (in-list (draw pane))] #:when (words? item))
           (check-true (<= (+ (words-x item) (* 7 (string-length (words-text item)))) pane-width))))))))
