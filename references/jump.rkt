#lang racket/gui
(provide current-text
         jump-to
         jump-to-span)
(require framework
         "group.rkt"
         "relocate.rkt"
         "../collect/source.rkt"
         "../navigation/history.rkt")

(define (open-definitions path)
  (define frame (send (group:get-the-frame-group) locate-file path))
  (define tab
    (and frame
         (object-method-arity-includes? frame 'find-matching-tab 1)
         (send frame find-matching-tab path)))
  (and tab (send tab get-defs)))

(define (current-text path)
  (define definitions (open-definitions path))
  (if definitions
      (send definitions get-text)
      (with-handlers ([exn:fail:filesystem? (λ (_) #f)])
        (source-text path))))

(define (jump-to r)
  (jump-to-span (reference-path r) (reference-analyzed r) (list (reference-start r) (reference-end r))))

(define (jump-to-span path analyzed span)
  (when (current-text path)
    (remembering-place
     (λ ()
       (handler:edit-file path)
       (define definitions (open-definitions path))
       (when definitions
         (when span
           (define-values (start end _found?)
             (apply (relocator analyzed (send definitions get-text)) span))
           (send definitions set-position start end))
         (define canvas (send definitions get-canvas))
         (when canvas (send canvas focus)))))))

(module+ test
  (require rackunit
           "../collect/record.rkt"
           "../test-preferences.rkt")

  (isolate-preferences!)

  (define directory (normalize-path (make-temporary-directory)))
  (define (file name content)
    (define path (build-path directory name))
    (display-to-file content path #:exists 'truncate)
    path)

  (define fake-tab%
    (class object%
      (init path)
      (define definitions (new text%))
      (when path (send definitions load-file path))
      (super-new)
      (define/public (get-defs) definitions)))
  (define fake-frame%
    (class frame:text%
      (super-new)
      (define tabs '())
      (define untitled (new fake-tab% [path #f]))
      (field [shown-file #f])
      (define/override (show on?) (void))
      (define/override (editing-this-file? path) (and (find-matching-tab path) #t))
      (define/override (make-visible path #:start-pos [_start #f] #:end-pos [_end #f])
        (set! shown-file path))
      (define/public (find-matching-tab path)
        (findf (λ (tab) (equal? path (send (send tab get-defs) get-filename))) tabs))
      (define/public (get-current-tab) (or (find-matching-tab shown-file) untitled))
      (define/public (open path)
        (set! tabs (cons (new fake-tab% [path path]) tabs))
        (set! shown-file path))))
  (define frame (new fake-frame%))
  (handler:insert-format-handler "test" (λ (_) #t) (λ (path) (send frame open path) frame))

  (define (definitions-of path) (send (send frame find-matching-tab path) get-defs))
  (define (reference-to name path)
    (define text (source-text path))
    (define span (first (regexp-match-positions (regexp-quote name) text)))
    (first (file-group-references
            (first (group-references
                    (list (file-references path text (list (list (car span) (cdr span)))))
                    #:current-text current-text)))))
  (define (selected-in path)
    (define definitions (definitions-of path))
    (send definitions get-text (send definitions get-start-position)
          (send definitions get-end-position)))

  (test-case "jumping opens the file and selects the name"
    (define path (file "closed.rkt" ";; 中文\r\n(f)\r\n(name)\r\n"))
    (jump-to (reference-to "name" path))
    (check-equal? (get-field shown-file frame) path)
    (check-equal? (selected-in path) "name"))

  (test-case "jumping in a file with unsaved changes selects the name where it is now"
    (define path (file "open.rkt" "(f)\n(name)\n"))
    (send frame open path)
    (define name (reference-to "name" path))
    (send (definitions-of path) insert ";; unsaved\n" 0)
    (check-equal? (current-text path) ";; unsaved\n(f)\n(name)\n")
    (jump-to name)
    (check-equal? (selected-in path) "name"))

  (test-case "jumping to a line that changed selects nothing"
    (define path (file "changed.rkt" "(f)\n(name)\n"))
    (define name (reference-to "name" path))
    (file "changed.rkt" "(f)\n(names)\n")
    (jump-to name)
    (check-equal? (selected-in path) "")
    (check-equal? (send (definitions-of path) get-start-position) 4))

  (test-case "jumping to a deleted file does nothing"
    (define path (file "deleted.rkt" "(name)"))
    (define name (reference-to "name" path))
    (delete-file path)
    (check-false (current-text path))
    (jump-to name)
    (check-not-equal? (get-field shown-file frame) path))

  (test-case "going to a file that is open keeps its caret, going back returns to the file before"
    (define-values (before after) (values (file "before.rkt" "(before)") (file "after.rkt" "(after)")))
    (send frame open after)
    (send (definitions-of after) set-position 3)
    (send frame open before)
    (jump-to-span after #f #f)
    (check-equal? (get-field shown-file frame) after)
    (check-equal? (send (definitions-of after) get-start-position) 3)
    (go-back!)
    (check-equal? (get-field shown-file frame) before))

  (send (group:get-the-frame-group) remove-frame frame)
  (delete-directory/files directory))
