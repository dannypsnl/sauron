#lang racket/gui
(provide make-pusher)

(require sauron/cmd/execute)

(define (make-pusher command)
  (run '("git" "fetch"))
  (define logs (string-trim (get-output-string (result-output (run '("git" "log" "fetch_head..head" "--oneline"))))))
  (match (message-box/custom "Push Commits"
                             logs
                             command
                             "cancel"
                             #f)
    [1 (run (list "git" command))]
    [_ (void)]))

(module+ main
  (require framework/preferences)

  (preferences:set-default 'current-project (current-directory) path-string?)
  (make-pusher "push"))
