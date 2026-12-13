#lang racket/base
(provide raco-mod-root
         call-in-project-environment)
(require racket/path
         setup/dirs)

(define (raco-mod-root path)
  (let loop ([dir (path-only (simplify-path (path->complete-path path)))])
    (cond
      [(not dir) #f]
      [(file-exists? (build-path dir "info.sum")) dir]
      [else
       (define-values (parent _name _dir?) (split-path dir))
       (and (path? parent) (loop parent))])))

(define (call-in-project-environment path thunk)
  (define root (raco-mod-root path))
  (define project-links (and root (build-path root ".rkt" "addon" (version) "links.rktd")))
  (cond
    [(and project-links (file-exists? project-links))
     (define user-links (find-user-links-file))
     (parameterize ([current-library-collection-links
                     (for/list ([links (in-list (current-library-collection-links))])
                       (if (equal? links user-links) project-links links))]
                    [current-compiled-file-roots
                     (list (build-path root ".rkt" "compiled") 'same)])
       (thunk))]
    [else (thunk)]))

(module+ test
  (require rackunit
           racket/file)

  (define workspace (make-temporary-directory))
  (define project (build-path workspace "project"))
  (define dependency (build-path workspace "dependency"))
  (define module-in-project (build-path project "src" "main.rkt"))
  (define (write-file! path content)
    (make-parent-directory* path)
    (display-to-file content path #:exists 'truncate/replace))

  (write-file! (build-path dependency "main.rkt") "#lang racket/base (provide x) (define x 42)")
  (write-file! module-in-project "#lang racket/base")
  (define (require-dependency)
    (parameterize ([current-namespace (make-base-namespace)])
      (dynamic-require 'sauron-raco-mod-test-only 'x)))
  (define (require-dependency-in path)
    (call-in-project-environment path require-dependency))

  (check-false (raco-mod-root module-in-project))
  (check-exn exn:fail? (λ () (require-dependency-in module-in-project)))

  (write-file! (build-path project "info.sum") "")
  (check-equal? (raco-mod-root module-in-project) (path->directory-path project))
  (check-exn exn:fail? (λ () (require-dependency-in module-in-project)))

  (write-file! (build-path project ".rkt" "addon" (version) "links.rktd")
               (format "~s" (list (list "sauron-raco-mod-test-only" (path->string dependency)))))
  (check-equal? (require-dependency-in module-in-project) 42)
  (check-equal? (call-in-project-environment module-in-project current-compiled-file-roots)
                (list (build-path project ".rkt" "compiled") 'same))
  (check-exn exn:fail? require-dependency)

  (delete-directory/files workspace))
