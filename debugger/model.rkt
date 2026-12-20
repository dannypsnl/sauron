#lang racket/base

(provide model%
         paused?)

(require racket/class
         racket/list
         "describe.rkt"
         "state.rkt")

(define actions '(start pause go step over out stop))
(define refreshes-before-running 3)

(define (paused? phase) (and (memq phase '(before after error break)) #t))

(define model%
  (class object%
    (init-field session post on-change)
    (super-new)

    (field [phase 'idle] [name ""] [breakpoints '()] [possible '()] [calls '()] [selected 0]
           [variables '()] [descriptions #hasheq()])
    (define pause #f)
    (define refreshes-of-running 0)
    (define starting? #f)
    (define describing #f)

    (define/public (going-to-first-expression?) (and starting? (eq? phase 'running)))
    (define/public (can? action) (and (memq action possible) #t))

    (define/public (refresh!)
      (define now (phase-in-open-files))
      (set! refreshes-of-running (if (eq? now 'running) (add1 refreshes-of-running) 0))
      (define between-steps?
        (and (eq? now 'running) (paused? phase) (< refreshes-of-running refreshes-before-running)))
      (define surroundings-changed? (refresh-surroundings!))
      (define phase-changed? (and (not between-steps?) (refresh-phase! now)))
      (when (or surroundings-changed? phase-changed?)
        (on-change)))

    (define/private (phase-in-open-files)
      (define now (send session get-phase))
      (cond
        [(and starting? (memq now '(before after)) (send session outside-open-files?))
         (send session act! 'step)
         'running]
        [else
         (when (paused? now)
           (set! starting? #f))
         now]))

    (define/private (refresh-surroundings!)
      (define file-name (send session get-name))
      (define-values (found addable?) (send session get-breakpoints))
      (define usable
        (append (if addable? '(add) '()) (filter (λ (action) (send session can? action)) actions)))
      (begin0
        (not (and (equal? file-name name) (equal? found breakpoints) (equal? usable possible)))
        (set! name file-name)
        (set! breakpoints found)
        (set! possible usable)))

    (define/private (refresh-phase! now)
      (define now-pause (and (paused? now) (send session get-pause)))
      (define now-selected (if now-pause (send session get-selected) 0))
      (cond
        [(and (eq? now phase) (eq? now-pause pause) (= now-selected selected)) #f]
        [else
         (unless (eq? now-pause pause)
           (set! calls (if now-pause (send session get-calls) '())))
         (set!-values (phase pause selected) (values now now-pause now-selected))
         (set! variables (if now-pause (send session get-variables) '()))
         (describe-variables!)
         #t]))

    (define/private (describe-variables!)
      (define now (gensym))
      (set!-values (describing descriptions) (values now #hasheq()))
      (define described variables)
      (thread
       (λ ()
         (for ([shown (in-list described)])
           #:break (not (eq? now describing))
           (define text (describe (variable-value shown)))
           (post (λ ()
                   (when (eq? now describing)
                     (set! descriptions (hash-set descriptions shown text))
                     (on-change))))))))

    (define/public (description-of shown) (hash-ref descriptions shown "…"))

    (define/public (go-to-first-expression!) (set! starting? #t))
    (define/public (act! action)
      (when (send session can? action)
        (send session act! action)
        (when (eq? action 'start)
          (go-to-first-expression!))
        (refresh!)))
    (define/public (add-breakpoint!)
      (send session add-breakpoint!)
      (refresh!))
    (define/public (remove-breakpoint! shown)
      (send session remove-breakpoint! shown)
      (refresh!))
    (define/public (show-breakpoint! shown)
      (send session show-breakpoint! shown))
    (define/public (select! number)
      (when (and pause (< number (length calls)))
        (send session select! number)
        (refresh!)))

    (define/public (close!)
      (set! describing #f))))

(module+ test
  (require racket/async-channel
           rackunit
           "test-session.rkt")

  (define posted (make-async-channel))
  (define (open-model session)
    (define changes 0)
    (define model
      (new (class model%
             (super-new [session session] [post (λ (act) (async-channel-put posted act))]
                        [on-change (λ () (set! changes (add1 changes)))])
             (define/public (changes-after act!)
               (define before changes)
               (act!)
               (- changes before)))))
    (send model refresh!)
    model)
  (define (settle! model)
    (unless (= (hash-count (get-field descriptions model)) (length (get-field variables model)))
      ((or (sync/timeout 10 posted) (error 'settle! "values were not described")))
      (settle! model)))
  (define (shown-variables model)
    (settle! model)
    (for/list ([shown (get-field variables model)])
      (list (variable-name shown) (send model description-of shown))))

  (test-case "a pause shows the calls, and the variables of the selected one"
    (define session (new test-session%))
    (define model (open-model session))
    (check-equal? (get-field calls model) '())
    (send session pause-in! (list (cons "(* n 1)" '((n 1))) (cons "(factorial 2)" '((n 2) (name "two")))))
    (send model refresh!)
    (check-equal? (get-field phase model) 'before)
    (check-equal? (map call-code (get-field calls model)) '("(* n 1)" "(factorial 2)"))
    (check-equal? (shown-variables model) '(("n" "1")))
    (send model select! 1)
    (check-equal? (shown-variables model) '(("n" "2") ("name" "\"two\""))))

  (test-case "every action goes to the debugger, only when it is possible"
    (define session (new test-session%))
    (define model (open-model session))
    (check-true (send model can? 'start))
    (check-false (send model can? 'step))
    (send model act! 'step)
    (check-equal? (send session get-acted) '())
    (send session pause-in! (list (cons "(f)" '())))
    (for ([action '(step over out stop go)])
      (send session pause-in! (list (cons "(f)" '())))
      (send model refresh!)
      (send model act! action))
    (check-equal? (send session get-acted) '(step over out stop go))
    (check-true (send model can? 'pause)))

  (test-case "a start goes on to the first expression of an open file, later pauses in a library stay"
    (define session (new test-session%))
    (define model (open-model session))
    (send model act! 'start)
    (send session pause-in! (list (cons "library" '())))
    (send model refresh!)
    (check-equal? (get-field phase model) 'running)
    (check-true (send model going-to-first-expression?))
    (check-equal? (send session get-acted) '(start step))
    (send session pause-in! (list (cons "(f)" '())))
    (send model refresh!)
    (check-equal? (get-field phase model) 'before)
    (check-false (send model going-to-first-expression?))
    (send session pause-in! (list (cons "library" '())))
    (send model refresh!)
    (check-equal? (map call-code (get-field calls model)) '("library")))

  (test-case "between two steps the last pause stays, a longer run clears it"
    (define session (new test-session%))
    (define model (open-model session))
    (send session pause-in! (list (cons "(f)" '((x 1)))))
    (send model refresh!)
    (send model act! 'step)
    (check-equal? (get-field phase model) 'before)
    (check-equal? (length (get-field calls model)) 1)
    (for ([_ refreshes-before-running]) (send model refresh!))
    (check-equal? (get-field phase model) 'running)
    (check-equal? (get-field calls model) '())
    (check-equal? (get-field variables model) '()))

  (test-case "breakpoints set or removed elsewhere appear and disappear"
    (define session (new test-session%))
    (define model (open-model session))
    (define a (breakpoint 'tab 5 "a.rkt" 1 "(f 1)" 0))
    (define b (breakpoint 'tab 9 "a.rkt" 2 "(g 2)" 0))
    (send session set-breakpoints! (list a b))
    (check-equal? (send model changes-after (λ () (send model refresh!))) 1)
    (check-equal? (get-field breakpoints model) (list a b))
    (send model remove-breakpoint! a)
    (check-equal? (get-field breakpoints model) (list b)))

  (test-case "nothing is drawn again while nothing changes"
    (define session (new test-session%))
    (define model (open-model session))
    (send session pause-in! (list (cons "(f)" '((x 1)))))
    (send model refresh!)
    (settle! model)
    (check-equal? (send model changes-after (λ () (for ([_ 10]) (send model refresh!)))) 0))

  (test-case "the next pause does not show values of the one before"
    (define session (new test-session%))
    (define model (open-model session))
    (send session pause-in! (list (cons "(f)" '((x 1) (y 2)))))
    (send model refresh!)
    (send session pause-in! (list (cons "(g)" '((x 3)))))
    (send model refresh!)
    (check-equal? (shown-variables model) '(("x" "3")))))
