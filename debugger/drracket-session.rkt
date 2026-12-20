#lang racket/gui

(provide drracket-session%
         has-debugger?)

(require gui-debugger/marks
         "places.rkt"
         "state.rkt"
         "../navigation/history.rkt")

(define (has-debugger? frame%)
  (for/and ([name (in-list '(get-debug-button get-step-button show-debug hide-debug register-vars))])
    (method-in-interface? name (class->interface frame%))))

(define drracket-session%
  (class object%
    (init-field frame in-module-language?)
    (super-new)

    (define (tab) (send frame get-current-tab))
    (define (button-of action)
      (case action
        [(start) (send frame get-debug-button)]
        [(pause) (send frame get-pause-button)]
        [(go) (send frame get-resume-button)]
        [(step) (send frame get-step-button)]
        [(over) (send frame get-step-over-button)]
        [(out) (send frame get-step-out-button)]))

    (define/public (get-name) (name-of (send (tab) get-defs)))

    (define/public (get-phase)
      (define status (send (tab) get-break-status))
      (cond
        [(not (and (send (tab) debug?) (send (tab) is-running?))) 'idle]
        [(send (send (tab) get-ints) evaluation-thread-dead?) 'idle]
        [(not (send (tab) get-stack-frames)) 'running]
        [(pair? status) 'after]
        [else
         (case status
           [(entry-break) 'before]
           [(error break) status]
           [else 'running])]))

    (define/public (get-pause) (send (tab) get-stack-frames))
    (define/public (outside-open-files?)
      (define frames (get-pause))
      (and (pair? frames) (not (definitions-of (syntax-source (mark-source (first frames)))))))
    (define/public (get-selected) (send (tab) get-frame-num))

    (define (definitions-of source)
      (if source
          (for/first ([tab (in-list (send frame get-tabs))]
                      #:when (send (send tab get-defs) port-name-matches? source))
            (send tab get-defs))
          (send (tab) get-defs)))

    (define/public (get-calls)
      (for/list ([mark (in-list (get-pause))])
        (define source (mark-source mark))
        (define definitions (definitions-of (syntax-source source)))
        (define-values (position span) (values (syntax-position source) (syntax-span source)))
        (if (and definitions position span)
            (call (code-at definitions (sub1 position) (+ (sub1 position) span))
                  (name-of definitions)
                  (add1 (send definitions position-paragraph (sub1 position))))
            (call "not in an open file" (source-name (syntax-source source)) (syntax-line source)))))

    (define (source-name source)
      (if (path? source)
          (path->string (file-name-from-path source))
          "?"))

    (define/public (get-variables)
      (define frames (get-pause))
      (define selected (get-selected))
      (define status (send (tab) get-break-status))
      (append
       (if (and (pair? status) (zero? selected))
           (for/list ([value (in-list (cdr status))]) (variable "returns" value 'result))
           '())
       (if (pair? frames) (local-variables (list-ref frames selected)) '())
       (module-variables)))

    (define (local-variables mark)
      (for/list ([binding (in-list (third (expose-mark mark)))])
        (variable (symbol->string (syntax-e (first binding))) (second binding) 'local)))

    (define (module-variables)
      (for*/fold ([found '()])
                 ([defined (in-list (get-field top-level-bindings (tab)))]
                  [name (in-value (symbol->string (syntax-e (car defined))))]
                  #:when (equal? (syntax-span (car defined)) (string-length name))
                  [value (in-value ((cdr defined)))]
                  #:unless (procedure? value))
        (cons (variable name value 'module) found)))

    (define/public (get-breakpoints)
      (define definitions (send (tab) get-defs))
      (values (append-map breakpoints-in (send frame get-tabs))
              (and (breakable-near definitions (send (tab) get-breakpoints)) #t)))

    (define (breakpoints-in tab)
      (define definitions (send tab get-defs))
      (for/list ([position (in-list (sort (for/list ([(position state) (in-hash (send tab get-breakpoints))]
                                                     #:when (and (eq? state #t) (positive? position)))
                                            position)
                                          <))])
        (define line (send definitions position-paragraph (sub1 position)))
        (define start (send definitions paragraph-start-position line))
        (define code (send definitions get-text start (send definitions paragraph-end-position line)))
        (define indent (string-length (car (regexp-match #px"^\\s*" code))))
        (breakpoint tab position (name-of definitions) (add1 line)
                    (substring code indent)
                    (max 0 (- position 1 start indent)))))

    (define (name-of definitions)
      (define path (send definitions get-filename))
      (if path (path->string (file-name-from-path path)) "Untitled"))

    (define/public (can? action)
      (case action
        [(start) (and (eq? (get-phase) 'idle) (debuggable-language?)
                      (send (button-of 'start) is-enabled?))]
        [(stop) (not (eq? (get-phase) 'idle))]
        [(pause) (eq? (get-phase) 'running)]
        [else (and (memq (get-phase) '(before after error break)) (send (button-of action) is-enabled?))]))

    (define (debuggable-language?)
      (define button (button-of 'start))
      (or (in-module-language? (send (tab) get-defs))
          (and (memq button (send (send button get-parent) get-children)) #t)))

    (define/public (act! action)
      (if (eq? action 'stop)
          (send (tab) break-callback)
          (send (button-of action) command)))

    (define/public (select! number) (send (tab) move-to-frame number))

    (define (mark! tab position state)
      (hash-set! (send tab get-breakpoints) position state)
      (send (send tab get-defs) invalidate-bitmap-cache))
    (define/public (add-breakpoint!)
      (define position (breakable-near (send (tab) get-defs) (send (tab) get-breakpoints)))
      (when position (mark! (tab) position #t)))
    (define/public (remove-breakpoint! shown)
      (define owner (breakpoint-owner shown))
      (when (hash-has-key? (send owner get-breakpoints) (breakpoint-position shown))
        (mark! owner (breakpoint-position shown) #f)))
    (define/public (show-breakpoint! shown)
      (define owner (breakpoint-owner shown))
      (remembering-place
       (λ ()
         (unless (eq? owner (tab))
           (send frame change-to-tab owner))
         (send (send owner get-defs) set-position (sub1 (breakpoint-position shown)))))
      (send (send frame get-definitions-canvas) focus))))
