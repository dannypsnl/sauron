#lang racket/base

(provide finder%
         (struct-out place))

(require racket/class
         racket/list
         racket/path
         racket/string
         "../collect/api.rkt"
         "../collect/record.rkt"
         "../file-tree/entries.rkt"
         "../file-tree/ignored.rkt"
         "../project/filter.rkt")

(struct place (name file path text span) #:transparent)

(define most-files 50000)
(define seconds-between-looks 1)

(define finder%
  (class object%
    (init-field post on-change)
    (super-new)

    (field [found '()] [selected #f] [typed ""] [unfinished 0])
    (define root #f)
    (define current-file #f)
    (define definitions '())
    (define files '())
    (define visit #f)

    (define/public (start! project file)
      (set!-values (root current-file) (values project file))
      (set!-values (definitions files typed) (values '() '() ""))
      (define this-visit (gensym))
      (set! visit this-visit)
      (look! this-visit)
      (when root
        (in-background this-visit
                       (λ () (files-of root))
                       (λ (listed) (set! files listed)))))
    (define/public (stop!)
      (set! visit #f)
      (set!-values (definitions files found selected) (values '() '() '() #f)))

    (define/private (look! this-visit)
      (in-background this-visit
                     (λ () (cons (unfinished-count) (definitions-of root current-file)))
                     (λ (answer)
                       (set!-values (unfinished definitions) (values (car answer) (cdr answer)))
                       (when (> unfinished 0)
                         (thread (λ ()
                                   (sleep seconds-between-looks)
                                   (post (λ () (when (eq? visit this-visit) (look! this-visit))))))))))
    (define/private (in-background this-visit work receive)
      (thread (λ ()
                (define answer (work))
                (post (λ ()
                        (when (eq? visit this-visit)
                          (receive answer)
                          (search!)))))))

    (define/public (filter! text)
      (set! typed (string-trim text))
      (set! selected #f)
      (search!))
    (define/private (search!)
      (set! found
            (if (string=? typed "")
                (sort (filter (λ (p) (equal? (place-path p) current-file)) definitions)
                      < #:key (λ (p) (first (place-span p))))
                (matching typed (append definitions files) place-name place-file)))
      (unless (member selected found)
        (set! selected (and (pair? found) (first found))))
      (on-change))

    (define/public (select! place)
      (set! selected place)
      (on-change))
    (define/public (selected-index) (index-of found selected))
    (define/public (move! step)
      (define index (selected-index))
      (when index
        (select! (list-ref found (modulo (+ index step) (length found))))))))

(define (definitions-of root current-file)
  (define (wanted? path) (or (equal? path current-file) (and root (inside? root path))))
  (shortest-first
   (for*/list ([file (in-list (definitions-in wanted?))]
               [path (in-value (file-definitions-path file))]
               [shown (in-value (name-in root path))]
               [span (in-list (file-definitions-spans file))]
               [name (in-value (substring (file-definitions-text file) (first span) (second span)))]
               #:when (regexp-match? #px"^[^\\s()\\[\\]{}\"]+$" name))
     (place name shown path (file-definitions-text file) span))))

(define (files-of root)
  (shortest-first
   (for/list ([file (in-list (files-under root (ignored-paths root) #:most most-files))])
     (define path (entry-path file))
     (place (path->string (file-name-from-path path)) (entry-name file) path #f #f))))

(define (shortest-first places)
  (sort (sort places string<? #:key (λ (p) (string-append (place-name p) "\n" (place-file p))))
        < #:key (λ (p) (string-length (place-name p)))))

(define (inside? root path)
  (define-values (folders inner) (values (explode-path root) (explode-path path)))
  (and (> (length inner) (length folders))
       (equal? folders (take inner (length folders)))))

(define (name-in root path)
  (if (and root (inside? root path))
      (string-join (map path->string (explode-path (find-relative-path root path))) "/")
      (path->string path)))

(module+ test
  (require racket/async-channel
           racket/file
           rackunit
           "../project/test-support.rkt")

  (define (call-with-finder use)
    (call-with-folder
     (λ (folder)
       (define project (normalize-path folder))
       (define (put name . lines)
         (define path (build-path project name))
         (make-parent-directory* path)
         (display-lines-to-file lines path)
         path)
       (define shapes
         (put "lib/shapes.rkt" "#lang racket/base" "(define (scale x) (define area x) area)" "(struct point (x y))" "(define area 1)"))
       (define garden (put "garden-area.rkt" "#lang racket/base" "(define garden-area 2)"))
       (put "area.txt" "")
       (for-each await-record (list shapes garden))
       (define finder (new finder% [post (λ (act) (queue act))] [on-change void]))
       (define waiting (make-async-channel))
       (define (queue act) (async-channel-put waiting act))
       (define (settle! holds?)
         (check-true (eventually? (λ ()
                                    (let next ()
                                      (define act (async-channel-try-get waiting))
                                      (when act (act) (next)))
                                    (holds?)))))
       (use finder project shapes settle!)
       (send finder stop!))))
  (define (names finder) (map place-name (get-field found finder)))

  (test-case "the definitions of the current file are listed first, in their order"
    (call-with-finder
     (λ (finder project shapes settle!)
       (send finder start! project shapes)
       (settle! (λ () (equal? (names finder) '("scale" "point" "area"))))
       (check-equal? (place-name (get-field selected finder)) "scale")
       (send finder move! -1)
       (check-equal? (place-name (get-field selected finder)) "area"))))

  (test-case "typing finds definitions and files of the whole project, local names are left out"
    (call-with-finder
     (λ (finder project shapes settle!)
       (send finder start! project #f)
       (send finder filter! "area")
       (settle! (λ () (equal? (names finder) '("area" "area.txt" "garden-area" "garden-area.rkt"))))
       (check-equal? (place-file (first (get-field found finder))) "lib/shapes.rkt")
       (send finder filter! "lib/")
       (check-equal? (sort (names finder) string<?) '("area" "point" "scale" "shapes.rkt"))
       (send finder filter! "nothing")
       (check-equal? (names finder) '())
       (check-false (get-field selected finder)))))

  (test-case "definitions of a file that is still being analyzed appear when that is done"
    (call-with-finder
     (λ (finder project _shapes settle!)
       (define late (build-path project "late.rkt"))
       (display-lines-to-file '("#lang racket" "(define late-name 3)") late)
       (update late)
       (send finder start! project late)
       (settle! (λ () (positive? (get-field unfinished finder))))
       (check-equal? (names finder) '())
       (settle! (λ () (equal? (names finder) '("late-name"))))
       (check-equal? (get-field unfinished finder) 0)))))
