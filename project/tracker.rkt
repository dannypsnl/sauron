#lang racket/base
;;; Keep the record maintainers (collect) in sync with the files of `'current-project`.
(provide start-project-tracker!)
(require racket/match
         racket/path
         compiler/module-suffix
         framework/preferences
         "../path/ignore.rkt"
         "../collect/api.rkt"
         "../file-watchers/main.rkt")

(define (module-file? path)
  (and (not (ignore? path))
       (for/or ([ext (get-module-suffixes)]) (path-has-extension? path ext))))

(define started? #f)

(define (start-project-tracker!)
  (unless started?
    (set! started? #t)
    (define cache-project-dir #f)
    (define cache-project-watcher #f)
    (define (follow! proj)
      (when (path-string? proj)
        ; the preference can hold a string, e.g. set by the project window
        (define new-proj-dir (simplify-path (path->complete-path proj)))
        (unless (equal? new-proj-dir cache-project-dir)
          (set! cache-project-dir new-proj-dir)
          ; stop project watcher if existed
          (when cache-project-watcher
            (kill-thread cache-project-watcher))
          ; reset the project watcher
          (set! cache-project-watcher (robust-watch new-proj-dir))
          ; start creating
          (start-tracking new-proj-dir ignore?))))
    (preferences:add-callback 'current-project (λ (_ proj) (follow! proj)))
    (thread (λ () (follow! (preferences:get 'current-project))))
    ;;; listener
    (thread (λ ()
              (let loop ()
                (with-handlers ([exn:fail? (λ (e) (log-error "sauron: project tracker: ~a" (exn-message e)))])
                  (match (file-watcher-channel-get)
                    [(list 'robust 'add path)
                     (when (and (module-file? path) (file-exists? path))
                       (update path))]
                    [(list 'robust 'remove path)
                     (when (module-file? path)
                       (forget path))]
                    [(list 'robust 'change path)
                     (when (module-file? path)
                       (update path))]
                    [else (void)]))
                (loop))))
    (void)))

(module+ test
  (require racket/file
           rackunit
           "test-support.rkt")

  (test-case "the project that is current at the start is analyzed, and so is the next one"
    (call-with-folder
     (λ (folder)
       (define (project name)
         (define path (build-path (normalize-path folder) name "main.rkt"))
         (make-parent-directory* path)
         (display-to-file "#lang racket/base" path)
         path)
       (define-values (first-file next-file) (values (project "first") (project "next")))
       (call-with-test-preferences
        #:current-project (path->string (path-only first-file))
        (λ ()
          (start-project-tracker!)
          (check-true (eventually? (λ () (analyzed? first-file))))
          (check-false (analyzed? next-file))
          (preferences:set 'current-project (path->string (path-only next-file)))
          (check-true (eventually? (λ () (analyzed? next-file))))))))))
