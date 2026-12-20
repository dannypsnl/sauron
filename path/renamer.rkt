#lang racket/gui

(provide rename-updating-requires!
         relocated)

(require compiler/module-suffix
         "ignore.rkt"
         "../collect/api.rkt"
         "../collect/record.rkt"
         "../collect/source.rkt"
         "../references/relocate.rkt")

(define (rename-updating-requires! old-path new-path
                                   #:project project #:get-editors get-editors #:post post
                                   #:done done #:failed failed)
  (thread
   (λ ()
     (when (or (directory-exists? old-path) (module-file? old-path))
       (for-each await-record (module-files project)))
     (post
      (λ ()
        (define requiring (requires-to (λ (required) (relocated required old-path new-path))))
        (match (with-handlers ([exn:fail:filesystem? exn-message])
                 (rename-file-or-directory old-path new-path))
          [(? string? reason) (failed reason)]
          [_
           (retarget-editors! (get-editors) old-path new-path)
           (done
            (for/list ([file (in-list requiring)]
                       #:unless (relocated (file-requires-path file) old-path new-path)
                       #:unless (update-requires! file old-path new-path (get-editors)))
              (file-requires-path file)))]))))))

(define (retarget-editors! editors old-path new-path)
  (for* ([editor (in-list editors)]
         [filename (in-value (send editor get-filename))]
         [moved (in-value (and filename (relocated filename old-path new-path)))]
         #:when moved)
    (send editor set-filename moved)))

(define (relocated path old-path new-path)
  (define parts (explode-path path))
  (define old-parts (explode-path old-path))
  (and (list-prefix? old-parts parts)
       (apply build-path new-path (drop parts (length old-parts)))))

(define (module-file? path)
  (regexp-match? (get-module-suffix-regexp) path))

(define (module-files project)
  (fold-files (λ (path kind found)
                (cond
                  [(and (not (equal? path project)) (ignore? path)) (values found #f)]
                  [(and (eq? kind 'file) (module-file? path)) (cons path found)]
                  [else found]))
              '() project))

(define (update-requires! file old-path new-path editors)
  (match-define (file-requires path analyzed spans) file)
  (define open-editor (findf (λ (editor) (equal? (send editor get-filename) path)) editors))
  (define editor (or open-editor (new text%)))
  (cond
    [(not (or open-editor (file-exists? path))) #f]
    [else
     (unless open-editor
       (send editor load-file path 'guess #f))
     (define relocate (relocator analyzed (send editor get-text)))
     (define save? (or (not open-editor) (not (send editor is-modified?))))
     (define updates
       (for/list ([span (in-list (reverse spans))])
         (match-define (list start end required) span)
         (define-values (now-start now-end found?) (relocate start end))
         (and found?
              (not (string-prefix? (substring analyzed start end) "("))
              (list now-start now-end (relative-module-path path (relocated required old-path new-path))))))
     (define possible (filter values updates))
     (unless (null? possible)
       (send editor begin-edit-sequence)
       (for ([update (in-list possible)])
         (match-define (list start end replacement) update)
         (send editor insert replacement start end))
       (send editor end-edit-sequence)
       (when save?
         (send editor save-file)))
     (= (length possible) (length updates))]))

(define (relative-module-path from to)
  (define-values (folder _name _folder?) (split-path from))
  (define steps
    (for/list ([step (in-list (explode-path (find-relative-path folder to)))])
      (if (eq? step 'up) ".." (path->string step))))
  (format "~s" (string-join steps "/")))

(module+ test
  (require rackunit
           framework
           "../test-preferences.rkt")

  (isolate-preferences!)
  (preferences:set-default 'current-project #f (λ (_) #t))

  (define (call-with-project use . files)
    (define project (normalize-path (make-temporary-directory "sauron~a")))
    (preferences:set 'current-project (path->string project))
    (for ([file (in-list files)])
      (define path (build-path project (first file)))
      (make-directory* (path-only path))
      (display-lines-to-file (cons "#lang racket/base" (rest file)) path))
    (use project)
    (delete-directory/files project))
  (define (rename! project old new . editors)
    (define finished (make-semaphore 0))
    (define missed #f)
    (rename-updating-requires! (build-path project old) (build-path project new)
                               #:project project
                               #:get-editors (λ () editors)
                               #:post queue-callback
                               #:done (λ (paths) (set! missed paths) (semaphore-post finished))
                               #:failed (λ (reason) (set! missed reason) (semaphore-post finished)))
    (yield finished)
    (if (string? missed)
        missed
        (for/list ([path missed]) (path->string (file-name-from-path path)))))
  (define (code project name) (rest (file->lines (build-path project name))))
  (define (open project name)
    (define editor (new text%))
    (send editor load-file (build-path project name))
    editor)

  (test-case "requires of a renamed file are updated, also in files that were not analyzed before"
    (call-with-project
     (λ (project)
       (check-equal? (rename! project "a.rkt" "z.rkt") '())
       (check-equal? (code project "b.rkt") '("(require \"z.rkt\" (only-in \"z.rkt\" x))"))
       (check-equal? (code project "lib/c.rkt") '("(require \"../z.rkt\")")))
     '("a.rkt" "(provide x)" "(define x 1)")
     '("b.rkt" "(require \"a.rkt\" (only-in \"a.rkt\" x))")
     '("lib/c.rkt" "(require \"../a.rkt\")")))

  (test-case "requires of files in a renamed folder are updated, requires inside it are kept"
    (call-with-project
     (λ (project)
       (check-equal? (rename! project "lib" "src") '())
       (check-equal? (code project "main.rkt") '("(require \"src/one.rkt\" \"other.rkt\" \"src/deep/two.rkt\")"))
       (check-equal? (code project "src/one.rkt") '("(require \"deep/two.rkt\" \"../other.rkt\")")))
     '("main.rkt" "(require \"lib/one.rkt\" \"other.rkt\" \"lib/deep/two.rkt\")")
     '("other.rkt")
     '("lib/one.rkt" "(require \"deep/two.rkt\" \"../other.rkt\")")
     '("lib/deep/two.rkt")))

  (test-case "open files keep their unsaved changes and follow the renamed file"
    (call-with-project
     (λ (project)
       (define-values (a saved unsaved)
         (values (open project "a.rkt") (open project "saved.rkt") (open project "unsaved.rkt")))
       (send unsaved insert "; draft\n" 18)
       (check-equal? (rename! project "a.rkt" "z.rkt" a saved unsaved) '())
       (check-equal? (send a get-filename) (build-path project "z.rkt"))
       (check-equal? (code project "saved.rkt") '("(require \"z.rkt\")"))
       (check-false (send saved is-modified?))
       (check-equal? (send unsaved get-text) "#lang racket/base\n; draft\n(require \"z.rkt\")\n")
       (check-true (send unsaved is-modified?))
       (check-equal? (code project "unsaved.rkt") '("(require \"a.rkt\")")))
     '("a.rkt")
     '("saved.rkt" "(require \"a.rkt\")")
     '("unsaved.rkt" "(require \"a.rkt\")")))

  (test-case "a require that cannot be updated is told"
    (call-with-project
     (λ (project)
       (check-equal? (rename! project "a.rkt" "z.rkt") '("b.rkt"))
       (check-equal? (code project "b.rkt") '("(require (submod \"a.rkt\" inner))")))
     '("a.rkt" "(module inner racket/base)")
     '("b.rkt" "(require (submod \"a.rkt\" inner))")))

  (test-case "nothing is updated when the file cannot be renamed"
    (call-with-project
     (λ (project)
       (define a (open project "a.rkt"))
       (check-regexp-match #rx"exists" (rename! project "a.rkt" "b.rkt" a))
       (check-equal? (send a get-filename) (build-path project "a.rkt"))
       (check-equal? (code project "b.rkt") '("(require \"a.rkt\")")))
     '("a.rkt")
     '("b.rkt" "(require \"a.rkt\")"))))
