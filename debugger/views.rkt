#lang racket/base

(provide (struct-out removal)
         breakpoints-view
         breakpoints-extent
         calls-view
         calls-extent
         variables-view
         variables-extent
         controls-view
         notice-view
         controls)

(require racket/list
         racket/math
         "state.rkt"
         "../drawing/layout.rkt")

(struct removal (breakpoint) #:transparent)
(struct control (action label tip) #:transparent)

(define-values (title-height gap remove-width longest-tip) (values 26 10 28 120))
(define-values (edge divider-width) (values 1 6))

(define controls
  (list (control 'pause "Pause" "Pause the program where it is")
        (control 'go "Go" "Run until the next breakpoint")
        (control 'step "Step" "Go to the next expression")
        (control 'over "Over" "Run to the end of this expression")
        (control 'out "Out" "Run to the end of the expression around this one")
        (control 'stop "Stop" "End the program")))

(define (extent type rows top height)
  (values (max 0 (- height top)) (+ (* (length rows) (row-height type)) 4)))

(define (rows-view type width height top rows row-items hovered scroll)
  (define-values (viewport content) (extent type rows top height))
  (define each (row-height type))
  (define above (min (length rows) (max 0 (exact-floor (/ scroll each)))))
  (define below (drop rows above))
  (define visible (take below (min (length below) (+ 2 (exact-ceiling (/ viewport each))))))
  (append
   (list
    (clip 0 top width viewport
          (append*
           (for/list ([row (in-list visible)] [index (in-naturals above)])
             (define row-top (+ top (- scroll) (* index each)))
             (row-items row index row-top (+ row-top (/ each 2)) each)))))
   (scrollbar width top viewport content scroll 'thumb hovered)))

(define (background top width each color)
  (if color (list (fill 4 top (- width 8) each 4 color)) '()))

(define (place-name file line) (if line (format "~a:~a" file line) file))

(define (breakpoints-extent type breakpoints height)
  (extent type breakpoints header-height height))

(define (breakpoints-view type width height #:breakpoints breakpoints #:add? add? #:hovered hovered #:scroll scroll)
  (define middle (/ header-height 2))
  (append
   (list (fill 0 0 width header-height 0 'header)
         (words margin middle "Breakpoints" 'bold 'text)
         (separator (sub1 header-height) width))
   (if add?
       (button type "Add" (- width 8) middle 'add #:look 'outlined #:hovered hovered
               #:tip (tip "Pause at the expression by the cursor" #f))
       '())
   (if (null? breakpoints)
       (wrapped-words type "No breakpoints" margin (+ header-height 14) (max 1 (- width (* 2 margin))) 'ui 'faint)
       (rows-view type width height header-height breakpoints
                  (λ (shown _index top middle each)
                    (breakpoint-items type shown top middle each width hovered))
                  hovered scroll))
   (list (fill (- width edge) 0 edge height 0 'border)
         (target (- width divider-width) 0 divider-width height 'divider))))

(define (breakpoint-items type shown top middle each width hovered)
  (define measure (type-measure type))
  (define remove-left (- width remove-width 8))
  (define place (shorten type 'ui (place-name (breakpoint-file shown) (breakpoint-line shown))
                         (max 1 (* 1/2 (- remove-left margin))) 'start))
  (define code-left (+ margin (measure 'ui place) gap))
  (define code (shorten type 'code (breakpoint-code shown) (max 1 (- remove-left code-left)) 'end))
  (define column (breakpoint-column shown))
  (define removing (removal shown))
  (append
   (background top width each (and (or (equal? hovered shown) (equal? hovered removing)) 'hovered))
   (if (< column (string-length code))
       (list (fill (+ code-left (measure 'code (substring code 0 column)) -1) (+ top 3)
                   (+ 2 (measure 'code (substring code column (add1 column)))) (- each 6) 3 'other-match))
       '())
   (list (words margin middle place 'ui 'text)
         (words code-left middle code 'code 'dim)
         (words (+ remove-left (/ (- remove-width (measure 'ui "×")) 2)) middle "×" 'ui
                (if (equal? hovered removing) 'danger 'faint))
         (tipped remove-left top remove-width each (tip "Remove this breakpoint" #f))
         (target 0 top width each shown)
         (target remove-left top remove-width each removing))))

(define (title type text)
  (list (words margin (/ title-height 2) text 'small 'faint)))

(define (calls-extent type calls height) (extent type calls title-height height))

(define (calls-view type width height #:calls calls #:file file #:selected selected
                    #:hovered hovered #:scroll scroll)
  (append
   (title type "Stack")
   (rows-view type width height title-height calls
              (λ (shown index top middle each)
                (define place
                  (shorten type 'small
                           (if (equal? (call-file shown) file)
                               (number->string (call-line shown))
                               (place-name (call-file shown) (call-line shown)))
                           (max 1 (* 1/2 width)) 'start))
                (define place-left (- width margin ((type-measure type) 'small place)))
                (append
                 (background top width each
                             (cond [(= index selected) 'selected] [(equal? hovered index) 'hovered] [else #f]))
                 (list (words margin middle
                              (shorten type 'code (call-code shown) (max 1 (- place-left margin gap)) 'end) 'code 'text)
                       (words place-left middle place 'small 'faint)
                       (target 0 top width each index))))
              hovered scroll)
   (list (fill (- width edge) 0 edge height 0 'border))))

(define (variables-extent type variables height) (extent type variables title-height height))

(define (variables-view type width height #:variables variables #:describe describe #:hovered hovered #:scroll scroll)
  (define measure (type-measure type))
  (define name-room (* 2/5 width))
  (define names (for/list ([shown (in-list variables)]) (shorten type 'code (variable-name shown) name-room 'end)))
  (define value-left (+ margin gap (for/fold ([widest 0]) ([name (in-list names)]) (max widest (measure 'code name)))))
  (append
   (title type "Variables")
   (if (null? variables)
       (list (words margin (+ title-height (/ (row-height type) 2)) "None here" 'ui 'faint))
       '())
   (rows-view type width height title-height variables
              (λ (shown index top middle each)
                (define text (describe shown))
                (list (words margin middle (list-ref names index) 'code
                             (if (eq? (variable-kind shown) 'module) 'dim 'accent-text))
                      (words value-left middle
                             (shorten type 'code text (max 1 (- width value-left margin)) 'end) 'code 'text)
                      (tipped 0 top width each (tip (variable-tip shown text) #f))))
              hovered scroll)))

(define (variable-tip shown text)
  (define line
    (format "~a = ~a" (variable-name shown) text))
  (if (> (string-length line) longest-tip)
      (string-append (substring line 0 longest-tip) "…")
      line))

(define (controls-view type width #:phase phase #:name name #:calls calls #:can? can? #:hovered hovered)
  (define middle (/ header-height 2))
  (define shown-controls
    (case phase
      [(idle) '()]
      [(running) (filter (λ (shown) (memq (control-action shown) '(pause stop))) controls)]
      [else (filter (λ (shown) (not (eq? (control-action shown) 'pause))) controls)]))
  (define-values (buttons left)
    (for/fold ([items '()] [right (- width 8)]) ([shown (in-list (reverse shown-controls))])
      (define action (control-action shown))
      (values (append items
                      (button type (control-label shown) right middle action #:hovered hovered
                              #:tip (tip (control-tip shown) #f) #:look (if (can? action) 'outlined 'disabled)))
              (- right (* 2 margin) ((type-measure type) 'ui (control-label shown)) 6))))
  (append
   (list (fill 0 0 width header-height 0 'header)
         (words margin middle
                (shorten type 'bold (phase-words phase name calls) (max 1 (- left margin gap)) 'end)
                'bold (if (eq? phase 'error) 'danger 'text))
         (separator (sub1 header-height) width))
   buttons))

(define (phase-words phase name calls)
  (define place
    (if (null? calls) name (place-name (call-file (first calls)) (call-line (first calls)))))
  (case phase
    [(idle) "Debugger"]
    [(running) (string-append "Running " name)]
    [(before) (string-append "Paused before " place)]
    [(after) (string-append "Paused after " place)]
    [(error) (string-append "Stopped by an error at " place)]
    [else (string-append "Paused at " place)]))

(define (notice-view type width height #:phase phase #:name name #:can-start? can-start? #:hovered hovered)
  (define room (max 1 (- width (* 2 margin))))
  (define top (max 10 (- (/ height 2) 34)))
  (define (explain text) (wrapped-words type text margin top room 'ui 'dim))
  (cond
    [(eq? phase 'idle)
     (define label (shorten type 'ui (string-append "Debug " name) (max 1 (- room (* 2 margin))) 'end))
     (define button-width (+ ((type-measure type) 'ui label) (* 2 margin)))
     (define explanation (explain "Run a file step by step and look at its variables."))
     (append
      explanation
      (button type label (/ (+ width button-width) 2) (+ (words-middle (last explanation)) 32) 'start #:hovered hovered
              #:tip (tip "Run this file in the debugger, paused at its first expression" #f)
              #:look (if can-start? 'primary 'disabled)))]
    [else (explain "The program is running. It pauses at the next breakpoint.")]))
