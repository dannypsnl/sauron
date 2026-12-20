#lang racket/base

(provide watch-folders)

(define settling-time 0.1)

(define (watch-folders folders changed)
  (define custodian (make-custodian))
  (parameterize ([current-custodian custodian])
    (thread
     (λ ()
       (let loop ()
         (define changes
           (for*/list ([folder (in-list folders)]
                       [change (in-value (with-handlers ([exn:fail? (λ (_) #f)])
                                           (filesystem-change-evt folder (λ () #f))))]
                       #:when change)
             change))
         (changed)
         (apply sync changes)
         (for-each filesystem-change-evt-cancel changes)
         (sleep settling-time)
         (loop)))))
  (λ () (custodian-shutdown-all custodian)))

(module+ test
  (require racket/file
           rackunit)

  (test-case "changes are told until the watch is stopped"
    (define folder (make-temporary-directory "sauron~a"))
    (define told (make-semaphore 0))
    (define (told?) (and (sync/timeout 5 told) #t))
    (define stop! (watch-folders (list folder (build-path folder "gone")) (λ () (semaphore-post told))))
    (check-true (told?))
    (display-to-file "" (build-path folder "new"))
    (check-true (told?))
    (delete-file (build-path folder "new"))
    (check-true (told?))
    (stop!)
    (sleep 0.3)
    (let drain () (when (semaphore-try-wait? told) (drain)))
    (display-to-file "" (build-path folder "unseen"))
    (check-false (sync/timeout 0.5 told))
    (delete-directory/files folder)))
