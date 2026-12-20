#lang racket/base

(provide test-session%)

(require racket/class
         "state.rkt")

(define test-session%
  (class object%
    (super-new)
    (define phase 'idle)
    (define frames #f)
    (define selected 0)
    (define acted '())
    (define breakpoints '())
    (define shown #f)

    (define/public (pause-in! new-frames [new-phase 'before])
      (set!-values (phase frames selected) (values new-phase new-frames 0)))
    (define/public (finish!) (set!-values (phase frames) (values 'idle #f)))
    (define/public (set-breakpoints! new) (set! breakpoints new))
    (define/public (get-acted) (reverse acted))
    (define/public (get-shown) shown)

    (define name "a.rkt")
    (define/public (get-name) name)
    (define/public (rename! new) (set! name new))
    (define/public (get-phase) phase)
    (define/public (get-breakpoints) (values breakpoints #t))
    (define/public (get-pause) frames)
    (define/public (outside-open-files?) (equal? (car (car frames)) "library"))
    (define/public (get-selected) selected)
    (define/public (get-calls)
      (for/list ([frame (in-list frames)] [line (in-naturals 1)]) (call (car frame) "a.rkt" line)))
    (define/public (get-variables)
      (for/list ([entry (in-list (cdr (list-ref frames selected)))])
        (variable (symbol->string (car entry)) (cadr entry) 'local)))
    (define/public (can? action)
      (and (memq action
                 (case phase
                   [(idle) '(start)]
                   [(running) '(pause stop)]
                   [else '(go step over out stop)]))
           #t))
    (define/public (act! action)
      (set! acted (cons action acted))
      (set!-values (phase frames selected) (values (if (eq? action 'stop) 'idle 'running) #f 0)))
    (define/public (select! number) (set! selected number))
    (define/public (add-breakpoint!)
      (set! breakpoints (append breakpoints (list (breakpoint 'tab 1 "a.rkt" 1 "(added)" 0)))))
    (define/public (remove-breakpoint! removed) (set! breakpoints (remove removed breakpoints)))
    (define/public (show-breakpoint! breakpoint) (set! shown breakpoint))))
