#lang racket/base
(provide tool@)
(require racket/class
         racket/list
         racket/unit
         drracket/check-syntax
         drracket/tool
         framework
         "../refactor/inline-rename.rkt"
         "../refactor/occurrences.rkt")

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define (phase1)
    (drracket:get/extend:extend-definitions-text rename-at-cursor-mixin))
  (define (phase2) (void))

  (define rename-at-cursor-mixin
    (compose1
      (mixin (inline-rename<%> syncheck-annotations<%> racket:text<%>) ()
        (inherit start-rename get-text get-start-position last-position)
        (super-new)

        (define arrows (make-hash))

        (define/private (remember! binder reference import?)
          (hash-set! arrows (cons binder reference) (binding-arrow binder reference import?)))

        (define/override (syncheck:add-arrow/name-dup/pxpy
                           start-text start-left start-right start-px start-py
                           end-text end-left end-right end-px end-py
                           actual? level require-arrow? name-dup?)
          (super syncheck:add-arrow/name-dup/pxpy
                 start-text start-left start-right start-px start-py
                 end-text end-left end-right end-px end-py
                 actual? level require-arrow? name-dup?)
          (when (and (eq? start-text this) (eq? end-text this))
            (remember! (occurrence start-left start-right) (occurrence end-left end-right)
                       (and require-arrow? #t))))
        (define/override (syncheck:unused-binder source left right)
          (super syncheck:unused-binder source left right)
          (when (eq? source this)
            (define binder (occurrence left right))
            (remember! binder binder #f)))

        (define/augment (after-insert start len)
          (inner (void) after-insert start len)
          (hash-clear! arrows))
        (define/augment (after-delete start len)
          (inner (void) after-delete start len)
          (hash-clear! arrows))

        (define/private (same-name? occurrences)
          (and (andmap (λ (o) (<= (occurrence-end o) (last-position))) occurrences)
               (= 1 (length (remove-duplicates
                              (for/list ([o (in-list occurrences)])
                                (get-text (occurrence-start o) (occurrence-end o))))))))

        (define/public (rename-at-cursor)
          (define-values (origin occurrences)
            (occurrences-at (hash-values arrows) (get-start-position)))
          (define renamable? (and origin (same-name? occurrences)))
          (when renamable? (start-rename origin occurrences))
          renamable?))
      inline-rename-mixin)))
