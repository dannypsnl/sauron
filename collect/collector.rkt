#lang racket/gui

(provide collect-from)

(require drracket/check-syntax
         syntax/modread
         net/url
         data/interval-map
         try-catch-finally
         "record.rkt"
         "source.rkt"
         "../log.rkt")

(struct arrow (binder reference))

(define collector%
  (class (annotations-mixin object%)
    (init-field src text)

    (define doc (make-interval-map))
    (define defs (make-interval-map))
    (define requires (make-hash))
    (define refs (hash))
    (define definitions (make-hash))
    (define arrows '())

    (define/private (add-ref! key reference-info)
      (set! refs (hash-update refs key (λ (s) (set-add s reference-info)) (set))))

    (define/override (syncheck:find-source-object stx) (and (equal? src (syntax-source stx)) src))

    (define/override (syncheck:add-docs-menu source-obj
                                             start
                                             end
                                             id
                                             _label
                                             path
                                             definition-tag
                                             url-tag)
      (when url
        (when (= start end)
          (set! end (add1 end)))
        (define path-url (path->url path))
        (define link+tag
          (cond
            [url-tag (struct-copy url path-url [fragment url-tag])]
            [definition-tag (struct-copy url path-url
                              [fragment (def-tag->html-anchor-tag definition-tag)])]
            [else path-url]))
        (interval-map-set! doc start end (url->string link+tag))))

    (define/override (syncheck:add-require-open-menu source-obj start end required-file)
      (log:debug "require ~a" required-file)
      (hash-update! requires required-file (λ (spans) (set-add spans (list start end))) (set)))

    (define/override (syncheck:add-arrow/name-dup start-src-obj start-left start-right
                                                  end-src-obj end-left end-right
                                                  actual?
                                                  level
                                                  require-arrow?
                                                  name-dup?)
      (unless require-arrow?
        (set! arrows (cons (arrow (list start-left start-right) (list end-left end-right)) arrows))))

    (define/override (syncheck:add-jump-to-definition source-obj start end id filename submods)
      (define key (list (or filename src) id))
      (add-ref! key (list src start end)))

    (define/override (syncheck:add-definition-target source-obj start end id mods)
      (when (equal? source-obj src)
        (log:debug "syncheck:add-definition-target ~a:~a" source-obj id)
        (hash-set! definitions (list start end) id)
        (interval-map-set! defs start end id)))

    (define/private (add-refs-to-definitions!)
      (for ([a (in-list arrows)])
        (define id (hash-ref definitions (arrow-binder a) #f))
        (when id
          (add-ref! (list src id) (cons src (arrow-reference a))))))

    (define/public (build-record)
      (add-refs-to-definitions!)
      (make-record #:doc doc
                   #:defs defs
                   #:requires requires
                   #:refs refs
                   #:text (string->bytes/utf-8 text)))
    (super-new)))

(define (collect-from path ns)
  (define text (source-text path))
  (define collector (new collector% [src path] [text text]))
  (define-values (src-dir file dir?) (split-path path))
  (log:info "collect-from path: ~a" path)
  (define in (open-input-string text))
  (port-count-lines! in)

  (try (define-values (add-syntax done) (make-traversal ns src-dir))
       (parameterize ([current-annotations collector]
                      [current-namespace ns]
                      [current-load-relative-directory src-dir])
         (define stx (expand (with-module-reading-parameterization (λ () (read-syntax path in)))))
         (add-syntax stx)
         (done))
       (log:info "collect-from path done: ~a" path)
       (catch _ (log:error "collect-from path: ~a failed" path)))
  (send collector build-record))

#|
NOTICE: based on MIT/APACHE2.0
modify from https://github.com/jeapostrophe/racket-langserver/blob/master/docs-helpers.rkt
origin author: https://github.com/jeapostrophe/racket-langserver/graphs/contributors
modifier author: Lîm Tsú-thuàn(GitHub: @dannypsnl)
|#
;; mostly a copy of a closed function `anchor-name` in `scribble-lib/scribble/html-render.rkt`
(define (def-tag->html-anchor-tag v)
  (define (encode-byte b)
    (string-append (if (< b 16) "~0" "~") (number->string b 16)))
  (define (encode-bytes str)
    (string->bytes/utf-8 (encode-byte (bytes-ref str 0))))
  (let* ([v (string->bytes/utf-8 (format "~a" v))]
         [v (regexp-replace* #rx#"[A-Z.]" v #".&")]
         [v (regexp-replace* #rx#" " v #"._")]
         [v (regexp-replace* #rx#"\"" v #".'")]
         [v (regexp-replace* #rx#"[^-a-zA-Z0-9_!+*'()/.,]" v encode-bytes)])
    (bytes->string/utf-8 v)))

(module+ main
  (define ns (make-base-namespace))
  (record-doc (collect-from (normalize-path "collector.rkt") ns)))

(module+ test
  (require rackunit)

  (define (collect content)
    (define file (make-temporary-file "sauron~a.rkt"))
    (dynamic-wind
     void
     (λ ()
       (display-to-file content file #:exists 'truncate)
       (collect-from file (make-base-namespace)))
     (λ () (delete-file file))))

  (define (positions-of name content)
    (map car (regexp-match-positions* (pregexp (string-append "\\b" name "\\b")) content)))

  (test-case "references of a global leave out locals of the same name"
    (define content
      (string-join '("#lang racket/base"
                     "(define (early) x)"
                     "(define x 1)"
                     "(define (f x) (define y x) (+ x y))"
                     "(set! x (f x))")
                   "\n"))
    (define refs (record-refs (collect content)))
    (define (reference-starts name)
      (for*/list ([(key references) (in-hash refs)]
                  #:when (eq? (second key) name)
                  [reference (in-set references)])
        (second reference)))
    (match-define (list use-before-definition _definition _parameter _local _local-use set-use last-use)
      (positions-of "x" content))
    (check-equal? (sort (reference-starts 'x) <) (list use-before-definition set-use last-use))
    (check-equal? (reference-starts 'y) '()))

  (test-case "definitions made by a macro in its own file are left out"
    (define content "#lang racket/base\n(require racket/unit)\n(define-unit u@ (import) (export))\n")
    (define defs (record-defs (collect content)))
    (define start (caar (regexp-match-positions #rx"u@" content)))
    (check-equal? (for/list ([(range id) (in-dict defs)]) (list id range))
                  (list (list 'u@ (cons start (+ start 2))))))

  (for ([line-ending '("\n" "\r\n")])
    (test-case (format "positions count the characters an editor shows, lines end with ~s" line-ending)
      (define lines '("#lang racket/base" "(define (f) \"中文 λ 😀\")" "(define after 1)"))
      (define shown (string-join lines "\n"))
      (define defs (record-defs (collect (string-join lines line-ending))))
      (define after (caar (regexp-match-positions #rx"after" shown)))
      (check-equal? (for/list ([position (list (sub1 after) after (+ after 4) (+ after 5))])
                      (interval-map-ref defs position #f))
                    '(#f after after #f)))))
