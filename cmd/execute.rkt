#lang racket/base

(provide run
         (struct-out result))

(require racket/system
         framework/preferences)

(struct result (succeeded? output error-output))

(define (run command [dir (preferences:get 'current-project)])
  (define program-path
    (or (find-executable-path (car command))
        (error 'run "cannot find ~a" (car command))))
  (define output (open-output-string))
  (define error-output (open-output-string))
  (define succeeded?
    (parameterize ([current-directory dir]
                   [current-input-port (open-input-string "")]
                   [current-output-port output]
                   [current-error-port error-output])
      (apply system* program-path (cdr command))))
  (result succeeded? output error-output))

(module+ test
  (require rackunit)

  (test-case "large output on both stdout and stderr"
    (define large 1000000)
    (define script (format "head -c ~a /dev/zero; head -c ~a /dev/zero >&2" large large))
    (define finished (make-channel))
    (define runner
      (thread (λ () (channel-put finished (run (list "sh" "-c" script) (current-directory))))))
    (define r (sync/timeout 10 finished))
    (kill-thread runner)
    (check-equal? (string-length (get-output-string (result-output r))) large)
    (check-equal? (string-length (get-output-string (result-error-output r))) large)))
