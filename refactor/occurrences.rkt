#lang racket/base
(provide (struct-out occurrence)
         (struct-out binding-arrow)
         occurrences-at)
(require racket/list
         racket/set)

(struct occurrence (start end) #:transparent)
(struct binding-arrow (binder reference import?))

(define (ends arrow)
  (list (binding-arrow-binder arrow) (binding-arrow-reference arrow)))

(define (occurrence-touching all position)
  (define (find covers?)
    (for/first ([o (in-list all)] #:when (covers? o)) o))
  (or (find (λ (o) (and (<= (occurrence-start o) position) (< position (occurrence-end o)))))
      (find (λ (o) (= position (occurrence-end o))))))

(define (occurrences-at arrows position)
  (define neighbors
    (for*/fold ([acc (hash)])
               ([arrow (in-list arrows)]
                #:unless (binding-arrow-import? arrow)
                [from (in-list (ends arrow))]
                [to (in-list (ends arrow))])
      (hash-update acc from (λ (s) (set-add s to)) (set))))
  (define origin (occurrence-touching (hash-keys neighbors) position))
  (define connected
    (let loop ([frontier (if origin (list origin) '())] [seen (set)])
      (cond
        [(empty? frontier) seen]
        [(set-member? seen (first frontier)) (loop (rest frontier) seen)]
        [else (loop (append (set->list (hash-ref neighbors (first frontier))) (rest frontier))
                    (set-add seen (first frontier)))])))
  (values origin (sort (set->list connected) < #:key occurrence-start)))

(module+ test
  (require racket/class
           racket/string
           rackunit
           drracket/check-syntax)

  (define header "#lang racket/base\n")

  (define (check-syntax-arrows program)
    (define arrows '())
    (define collector
      (new (class (annotations-mixin object%)
             (super-new)
             (define/override (syncheck:find-source-object stx)
               (and (equal? (syntax-source stx) 'program) 'program))
             (define/override (syncheck:add-arrow/name-dup _from from-start from-end
                                                           _to to-start to-end
                                                           _actual? _level import? _name-taken?)
               (set! arrows (cons (binding-arrow (occurrence from-start from-end)
                                                 (occurrence to-start to-end)
                                                 (and import? #t))
                                  arrows)))
             (define/override (syncheck:unused-binder _source start end)
               (define binder (occurrence start end))
               (set! arrows (cons (binding-arrow binder binder #f) arrows))))))
    (define-values (analyze done) (make-traversal (make-base-namespace) #f))
    (parameterize ([current-namespace (make-base-namespace)]
                   [current-annotations collector]
                   [read-accept-reader #t])
      (define in (open-input-string program))
      (port-count-lines! in)
      (analyze (expand (read-syntax 'program in)))
      (done))
    arrows)

  (define (mark program occurrences)
    (define marked
      (for/fold ([text program]) ([o (in-list (reverse occurrences))])
        (string-append (substring text 0 (occurrence-start o))
                       "«" (substring text (occurrence-start o) (occurrence-end o)) "»"
                       (substring text (occurrence-end o)))))
    (substring marked (string-length header)))

  (define (renamed-together code-with-cursor)
    (define before-cursor (string-append header (first (string-split code-with-cursor "|" #:trim? #f))))
    (define program (string-append header (string-replace code-with-cursor "|" "")))
    (define-values (_origin occurrences)
      (occurrences-at (check-syntax-arrows program) (string-length before-cursor)))
    (mark program occurrences))

  (test-case "a definition and its uses are renamed together, from either end"
    (check-equal? (renamed-together "(define to|tal 1) (+ total total)")
                  "(define «total» 1) (+ «total» «total»)")
    (check-equal? (renamed-together "(define total 1) (+ total to|tal)")
                  "(define «total» 1) (+ «total» «total»)"))

  (test-case "another binding with the same name is left alone"
    (check-equal? (renamed-together "(let lo|op ([x 1]) (loop x)) (let loop ([y 2]) (loop y))")
                  "(let «loop» ([x 1]) («loop» x)) (let loop ([y 2]) (loop y))"))

  (test-case "an unused definition is renamed alone"
    (check-equal? (renamed-together "(define un|used 1)")
                  "(define «unused» 1)"))

  (test-case "a cursor right after the name counts as on it"
    (check-equal? (renamed-together "(define total| 1) total")
                  "(define «total» 1) «total»"))

  (test-case "nothing is renamed on an imported name or on a literal"
    (check-equal? (renamed-together "(li|st 1)") "(list 1)")
    (check-equal? (renamed-together "(list 1|00)") "(list 100)"))

  (test-case "when a macro gives one use two binders, both are renamed"
    (define macro
      "(define-syntax-rule (both a b e) (list (let ([a 1]) e) (let ([b 2]) e)))\n")
    (check-equal? (renamed-together (string-append macro "(both n| n (add1 n))"))
                  (string-append macro "(both «n» «n» (add1 «n»))"))))
