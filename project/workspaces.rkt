#lang racket/base
;;; The list of known projects, shared with files-viewer: it is files-viewer's workspaces,
;;; stored in the preference `'files-viewer:workspaces` as a list of `(list name path-string)`.
(provide get-workspaces
         add-workspace!
         remove-workspace!
         rename-workspace!
         workspace-index
         folder-key)
(require racket/list
         framework/preferences
         "../path/util.rkt")

(define key 'files-viewer:workspaces)

(define (ensure-default!)
  ; files-viewer sets the default in its phase1, but the manager can also run standalone
  (unless (preferences:default-set? key)
    (preferences:set-default key '() list?)))

(define (folder-key p)
  (and (path-string? p)
       (path->directory-path (simplify-path (path->complete-path p)))))

;;; get-workspaces : -> (listof (list string string))
(define (get-workspaces)
  (ensure-default!)
  (preferences:get key))

;;; workspace-index : path-string -> (or natural #f)
; position of the first workspace whose path is `dir`
(define (workspace-index dir)
  (define d (folder-key dir))
  (index-where (get-workspaces) (λ (w) (equal? (folder-key (second w)) d))))

;;; add-workspace! : path-string [string] -> boolean
; returns #f when the directory is already a workspace
(define (add-workspace! dir [name (basename (simplify-path (path->complete-path dir)))])
  (cond
    [(workspace-index dir) #f]
    [else
     (preferences:set key (append (get-workspaces)
                                  (list (list name (path->string (simplify-path (path->complete-path dir)))))))
     #t]))

;;; remove-workspace! : path-string -> void
(define (remove-workspace! dir)
  (define d (folder-key dir))
  (preferences:set key (filter-not (λ (w) (equal? (folder-key (second w)) d)) (get-workspaces))))

;;; rename-workspace! : natural string -> void
(define (rename-workspace! n name)
  (preferences:set key (list-update (get-workspaces) n (λ (w) (list name (second w))))))

(module+ test
  (require rackunit
           "test-support.rkt")

  (test-case "a project is removed by its folder, whatever else changed"
    (call-with-test-preferences
     #:workspaces '(("app" "/work/app") ("app" "/play/app/") ("other" "/play/other"))
     (λ ()
       (remove-workspace! "/play/app")
       (check-equal? (get-workspaces) '(("app" "/work/app") ("other" "/play/other")))
       (remove-workspace! "/play/app")
       (check-equal? (length (get-workspaces)) 2))))

  (test-case "an entry without a folder does not break the others"
    (call-with-test-preferences
     #:workspaces '(("broken" "") ("app" "/work/app"))
     (λ ()
       (check-equal? (workspace-index "/work/app") 1)
       (remove-workspace! "/work/app")
       (check-equal? (get-workspaces) '(("broken" "")))))))
