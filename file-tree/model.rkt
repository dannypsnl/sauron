#lang racket/base

(provide tree%
         (struct-out row))

(require racket/class
         racket/list
         racket/path
         racket/set
         racket/string
         framework/preferences
         "entries.rkt"
         "ignored.rkt"
         "watch.rkt"
         "../project/filter.rkt"
         "../project/projects.rkt")

(struct row (entry depth open?) #:transparent)

(define most-files 50000)

(define tree%
  (class object%
    (init-field post on-change)
    (super-new)

    (field [root #f] [rows '()] [selected #f] [typed ""])
    (define naming #f)
    (define followed #f)
    (define behind? #f)
    (define opened (set))
    (define ignored (set))
    (define check #f)
    (define check-again? #f)
    (define files #f)
    (define latest-scan #f)
    (define running? #f)
    (define watched '())
    (define stop-watching! void)

    (define/public (start!)
      (set! running? #t)
      (go-to! (preferences:get 'current-project)))
    (define/public (stop!)
      (set! running? #f)
      (watch! '()))

    (define/private (go-to! project)
      (define folder (and project (simplify-path (path->complete-path project))))
      (unless (equal? folder root)
        (set! root folder)
        (set! selected #f)
        (set! rows '())
        (set! ignored (set))
        (set! check #f)
        (when root
          (set! opened (set-add opened root)))
        (set! behind? #t))
      (if (and behind? (not (searching?)))
          (select-followed!)
          (refresh!))
      (on-change))
    (define (project-changed! _key project)
      (when running? (go-to! project)))
    (preferences:add-callback 'current-project project-changed! #t)

    (define/public (searching?) (not (string=? (string-trim typed) "")))
    (define/public (scanning?) (and (searching?) (not files)))

    (define/public (refresh!)
      (cond
        [(searching?) (scan!)]
        [else
         (show-tree!)
         (check-ignored!)]))

    (define/private (check-ignored!)
      (cond
        [check (set! check-again? #t)]
        [root
         (define-values (this-check folder) (values (gensym) root))
         (set!-values (check check-again?) (values this-check #f))
         (thread
          (λ ()
            (define found (ignored-paths folder))
            (post (λ ()
                    (when (eq? check this-check)
                      (set! check #f)
                      (unless (equal? found ignored)
                        (set! ignored found)
                        (unless (searching?)
                          (show-tree!)))
                      (when check-again?
                        (check-ignored!)))))))]
        [else (void)]))

    (define/private (show-tree!)
      (set!-values (files latest-scan) (values #f #f))
      (show-rows! (if (and root (directory-exists? root))
                      (rows-from (entry root (project-title root) #t #f) 0)
                      '()))
      (watch! (for/list ([shown (in-list rows)] #:when (row-open? shown)) (path-of shown))))
    (define/private (rows-from found depth)
      (define open? (and (entry-folder? found) (set-member? opened (entry-path found))))
      (cons (row found depth open?)
            (if open?
                (append (if (and (draft? naming) (equal? (entry-path naming) (entry-path found)))
                            (list (row naming (add1 depth) #f))
                            '())
                        (append* (for/list ([inside (in-list (entries-in (entry-path found) ignored
                                                                         #:all-ignored? (entry-ignored? found)))])
                                   (rows-from inside (add1 depth)))))
                '())))

    (define/private (watch! folders)
      (unless (equal? folders watched)
        (stop-watching!)
        (set! watched folders)
        (set! stop-watching!
              (if (null? folders)
                  void
                  (watch-folders folders
                                 (λ () (post (λ () (when (eq? folders watched) (refresh!))))))))))

    (define/public (search! text)
      (define before typed)
      (set! typed text)
      (cond
        [(searching?) (if files (show-found!) (scan!))]
        [behind? (select-followed!)]
        [else (show-tree!)])
      (when (and (searching?) (not (string=? before text)) (pair? rows))
        (select! (path-of (first rows)))))
    (define/private (scan!)
      (define scan (gensym))
      (define folder root)
      (set! latest-scan scan)
      (thread
       (λ ()
         (define found (if folder (files-under folder (ignored-paths folder) #:most most-files) '()))
         (post (λ ()
                 (when (eq? scan latest-scan)
                   (define first-scan? (not files))
                   (set! files found)
                   (show-found!)
                   (when (and first-scan? (pair? rows))
                     (select! (path-of (first rows))))
                   (on-change))))))
      (on-change))
    (define/private (show-found!)
      (show-rows! (for/list ([found (in-list (matching typed files file-name entry-name))])
                    (row found 0 #f))))
    (define (file-name found) (path->string (file-name-from-path (entry-path found))))

    (define/private (show-rows! new-rows)
      (unless (equal? new-rows rows)
        (define before (selected-index))
        (set! rows new-rows)
        (unless (selected-index)
          (set! selected
                (and before (pair? rows)
                     (path-of (list-ref rows (min before (sub1 (length rows))))))))
        (on-change)))

    (define/public (selected-index)
      (and selected (index-where rows (λ (shown) (equal? (path-of shown) selected)))))
    (define/public (selected-row)
      (define index (selected-index))
      (and index (list-ref rows index)))
    (define/public (select! path)
      (set! selected path)
      (on-change))
    (define/public (move! steps)
      (unless (null? rows)
        (define index (selected-index))
        (select! (path-of (list-ref rows (if index
                                             (max 0 (min (+ index steps) (sub1 (length rows))))
                                             0))))))

    (define/public (toggle! folder)
      (set! opened (if (set-member? opened folder) (set-remove opened folder) (set-add opened folder)))
      (refresh!))
    (define/public (step-in!)
      (define shown (selected-row))
      (when (and shown (entry-folder? (row-entry shown)))
        (if (row-open? shown) (move! 1) (toggle! selected))))
    (define/public (step-out!)
      (define shown (selected-row))
      (cond
        [(not shown) (void)]
        [(row-open? shown) (toggle! selected)]
        [(positive? (row-depth shown)) (select! (folder-of selected))]))

    (define/public (reveal! path)
      (for ([folder (in-list (cons root (folders-between root path)))])
        (set! opened (set-add opened folder)))
      (set! selected path)
      (refresh!)
      (on-change))
    (define/public (follow! path)
      (unless (equal? path followed)
        (set!-values (followed behind?) (values path #t))
        (when (and running? (not (searching?)))
          (select-followed!))))
    (define/private (select-followed!)
      (set! behind? #f)
      (define path (and root followed (path-below root followed)))
      (cond
        [path (reveal! path)]
        [else
         (set! selected #f)
         (refresh!)
         (on-change)]))
    (define/public (name-new! folder #:folder? folder?)
      (set! naming (draft folder "" folder? #f))
      (set! opened (set-add opened folder))
      (unless (equal? folder root)
        (reveal! folder))
      (refresh!)
      (on-change))
    (define/public (name-again! path)
      (set! naming path)
      (on-change))
    (define/public (stop-naming!)
      (define new? (draft? naming))
      (set! naming #f)
      (when new? (refresh!))
      (on-change))
    (define/public (naming-index)
      (and naming
           (index-where rows (λ (shown)
                               (if (draft? naming) (eq? (row-entry shown) naming) (equal? (path-of shown) naming))))))

    (define/public (moved! old-path new-path)
      (when (set-member? opened old-path)
        (set! opened (set-add (set-remove opened old-path) new-path)))
      (reveal! new-path))

    (define/public (chosen-folder)
      (define shown (selected-row))
      (cond
        [(not shown) root]
        [(entry-folder? (row-entry shown)) selected]
        [else (folder-of selected)]))))

(define (path-of shown) (entry-path (row-entry shown)))

(define (folder-of path)
  (apply build-path (drop-right (explode-path path) 1)))

(define (path-below root path)
  (for/or ([resolve (in-list (list simple-form-path normalize-path))])
    (define-values (folder steps) (values (explode-path (resolve root)) (explode-path (resolve path))))
    (and (> (length steps) (length folder))
         (equal? folder (take steps (length folder)))
         (apply build-path root (drop steps (length folder))))))

(define (folders-between root path)
  (define steps (drop-right (explode-path (find-relative-path (simple-form-path root) path)) 1))
  (for/list ([count (in-range 1 (add1 (length steps)))])
    (apply build-path root (take steps count))))

(module+ test
  (require racket/async-channel
           racket/file
           rackunit
           "../project/test-support.rkt")

  (define (call-with-tree use #:project [existing #f] . names)
    ((if existing (λ (use) (use existing)) call-with-folder)
     (λ (folder)
       (define project (normalize-path folder))
       (for ([name (in-list names)])
         (define path (build-path project name))
         (make-directory* (path-only path))
         (display-to-file "" path))
       (call-with-test-preferences
        #:current-project (path->string project)
        (λ ()
          (define events (make-async-channel))
          (define tree (new tree% [post (λ (event) (async-channel-put events event))] [on-change void]))
          (define (settle! holds?)
            (check-true (for/or ([_ 200])
                          (or (holds?)
                              (begin
                                (let ([event (sync/timeout 0.05 events)]) (when event (event)))
                                #f)))))
          (send tree start!)
          (use tree project settle!)
          (send tree stop!))))))
  (define (shown tree)
    (for/list ([r (get-field rows tree)] #:unless (and (zero? (row-depth r)) (row-open? r)))
      (string-append (make-string (* 2 (max 0 (sub1 (row-depth r)))) #\space) (entry-name (row-entry r)))))
  (define (selected-name tree)
    (define r (send tree selected-row))
    (and r (entry-name (row-entry r))))

  (test-case "the arrow keys walk into folders and out of them"
    (call-with-tree
     (λ (tree _project _settle!)
       (check-equal? (shown tree) '("lib" "main.rkt"))
       (send tree move! 1)
       (send tree move! 1)
       (send tree step-in!)
       (check-equal? (shown tree) '("lib" "  deep" "  one.rkt" "main.rkt"))
       (send tree step-in!)
       (send tree step-in!)
       (send tree step-in!)
       (check-equal? (selected-name tree) "two.rkt")
       (send tree step-out!)
       (check-equal? (selected-name tree) "deep")
       (send tree step-out!)
       (send tree step-out!)
       (check-equal? (selected-name tree) "lib")
       (send tree step-out!)
       (check-equal? (shown tree) '("lib" "main.rkt")))
     "main.rkt" "lib/one.rkt" "lib/deep/two.rkt"))

  (test-case "files changed elsewhere appear and disappear, the selection stays near"
    (call-with-tree
     (λ (tree project settle!)
       (send tree toggle! (build-path project "lib"))
       (send tree select! (build-path project "lib" "two.rkt"))
       (display-to-file "" (build-path project "lib" "new.rkt"))
       (settle! (λ () (equal? (shown tree) '("lib" "  new.rkt" "  one.rkt" "  two.rkt"))))
       (check-equal? (selected-name tree) "two.rkt")
       (delete-file (build-path project "lib" "two.rkt"))
       (settle! (λ () (equal? (shown tree) '("lib" "  new.rkt" "  one.rkt"))))
       (check-equal? (selected-name tree) "one.rkt"))
     "lib/one.rkt" "lib/two.rkt"))

  (test-case "searching finds files in closed folders, clearing it brings the tree back"
    (call-with-tree
     (λ (tree _project settle!)
       (send tree search! "on")
       (check-true (send tree scanning?))
       (settle! (λ () (equal? (shown tree) '("lib/one.rkt" "lib/deep/icon.rkt"))))
       (check-equal? (selected-name tree) "lib/one.rkt")
       (send tree search! "icon")
       (check-equal? (selected-name tree) "lib/deep/icon.rkt")
       (send tree search! "nothing")
       (check-equal? (shown tree) '())
       (send tree search! "")
       (check-equal? (shown tree) '("lib" "main.rkt")))
     "main.rkt" "lib/one.rkt" "lib/deep/icon.rkt"))

  (test-case "another project replaces the tree, coming back finds the same folders open"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree toggle! (build-path project "lib"))
       (preferences:set 'current-project (path->string (build-path project "lib")))
       (check-equal? (shown tree) '("one.rkt"))
       (preferences:set 'current-project #f)
       (check-equal? (shown tree) '())
       (preferences:set 'current-project (path->string project))
       (check-equal? (shown tree) '("lib" "  one.rkt")))
     "lib/one.rkt"))

  (test-case "the project itself can be closed"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree toggle! project)
       (check-equal? (map row-depth (get-field rows tree)) '(0))
       (send tree reveal! (build-path project "main.rkt"))
       (check-equal? (shown tree) '("main.rkt")))
     "main.rkt"))

  (test-case "files ignored by git are marked once git has answered, also after its rules change"
    (call-with-template
     (λ (_folder repository)
       (call-with-tree
        #:project repository
        (λ (tree project settle!)
          (define (ignored-names)
            (for/list ([r (get-field rows tree)] #:when (entry-ignored? (row-entry r))) (entry-name (row-entry r))))
          (display-to-file "*.log" (build-path project ".gitignore"))
          (display-to-file "" (build-path project "a.log"))
          (settle! (λ () (equal? (ignored-names) '("a.log"))))
          (delete-file (build-path project ".gitignore"))
          (settle! (λ () (equal? (ignored-names) '()))))))))

  (test-case "a new file is revealed, a renamed folder stays open"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree reveal! (build-path project "lib" "deep" "two.rkt"))
       (check-equal? (shown tree) '("lib" "  deep" "    two.rkt"))
       (check-equal? (send tree chosen-folder) (build-path project "lib" "deep"))
       (rename-file-or-directory (build-path project "lib" "deep") (build-path project "lib" "far"))
       (send tree moved! (build-path project "lib" "deep") (build-path project "lib" "far"))
       (check-equal? (shown tree) '("lib" "  far" "    two.rkt"))
       (check-equal? (selected-name tree) "far"))
     "lib/deep/two.rkt"))

  (test-case "the file of the current tab is selected, its folders are opened"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree follow! (build-path project "lib" "deep" "two.rkt"))
       (check-equal? (shown tree) '("lib" "  deep" "    two.rkt" "main.rkt"))
       (check-equal? (selected-name tree) "two.rkt")
       (send tree follow! (build-path project "main.rkt"))
       (check-equal? (selected-name tree) "main.rkt"))
     "main.rkt" "lib/deep/two.rkt"))

  (test-case "nothing is selected for an untitled tab or a file outside the project"
    (call-with-tree
     (λ (tree project _settle!)
       (for ([elsewhere (list #f (build-path (path-only project) "other.rkt"))])
         (send tree follow! (build-path project "main.rkt"))
         (check-equal? (selected-name tree) "main.rkt")
         (send tree follow! elsewhere)
         (check-false (selected-name tree))))
     "main.rkt"))

  (test-case "walking in the tree is not undone while the tab stays the same"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree follow! (build-path project "main.rkt"))
       (send tree move! -1)
       (send tree follow! (build-path project "main.rkt"))
       (check-equal? (selected-name tree) "lib"))
     "main.rkt" "lib/one.rkt"))

  (test-case "changing the tab leaves a typed search alone, clearing it selects the file of the tab"
    (call-with-tree
     (λ (tree project settle!)
       (send tree search! "on")
       (settle! (λ () (equal? (shown tree) '("lib/one.rkt" "lib/only.rkt"))))
       (send tree follow! (build-path project "main.rkt"))
       (check-equal? (shown tree) '("lib/one.rkt" "lib/only.rkt"))
       (check-equal? (selected-name tree) "lib/one.rkt")
       (send tree search! "")
       (check-equal? (selected-name tree) "main.rkt"))
     "main.rkt" "lib/one.rkt" "lib/only.rkt"))

  (test-case "a hidden tree selects the file of the tab when it is shown again"
    (call-with-tree
     (λ (tree project _settle!)
       (send tree stop!)
       (send tree follow! (build-path project "lib" "one.rkt"))
       (check-equal? (shown tree) '("lib" "main.rkt"))
       (send tree start!)
       (check-equal? (selected-name tree) "one.rkt"))
     "main.rkt" "lib/one.rkt"))

  (test-case "switching to the project of the current tab selects its file, also through a link"
    (call-with-tree
     (λ (tree project _settle!)
       (define link (build-path project "link"))
       (make-file-or-directory-link (build-path project "lib") link)
       (preferences:set 'current-project #f)
       (send tree follow! (build-path project "lib" "deep" "two.rkt"))
       (check-false (selected-name tree))
       (preferences:set 'current-project (path->string link))
       (check-equal? (shown tree) '("deep" "  two.rkt"))
       (check-equal? (selected-name tree) "two.rkt"))
     "lib/deep/two.rkt")))
