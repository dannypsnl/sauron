#lang racket/base
(provide source-text)
(require racket/class
         racket/file
         racket/gui/base
         racket/string)

(define (source-text path)
  (if (saved-with-snips? path)
      (editor-text path)
      (string-replace (file->string path) "\r\n" "\n")))

(define (saved-with-snips? path)
  (call-with-input-file path
    (λ (in) (regexp-match-peek #rx#"^(#reader[(]lib\"read[.]ss\"\"wxme\"[)])?WXME" in))))

(define (editor-text path)
  (define text (new text%))
  (send text load-file path)
  (send text get-text))

(module+ test
  (require racket/list
           rackunit)

  (define file (make-temporary-file "sauron~a.rkt"))
  (define (check-same-as-editor write)
    (call-with-output-file file write #:exists 'truncate)
    (check-equal? (source-text file) (editor-text file)))

  (test-case "a file reads the same as in an editor"
    (check-same-as-editor (λ (out) (write-string "(f \"中文 😀\")\n\t(g)\n" out)))
    (check-same-as-editor (λ (out) (write-string "(f)\r\n\r\n(g)\r\n" out)))
    (check-same-as-editor (λ (out) (write-string "" out)))
    (check-same-as-editor (λ (out) (write-bytes #"(f) \377\376 \303\n" out)))
    (check-same-as-editor (λ (out) (write-string (string-append* (make-list 2000 "(f)\r\n")) out))))

  (test-case "a file with snips reads the same as in an editor"
    (define text (new text%))
    (send text insert "#lang racket\n中文")
    (send text insert (new editor-snip%))
    (send text insert "(f)")
    (check-same-as-editor (λ (out) (send text save-port out 'standard)))
    (check-equal? (source-text file) (send text get-text)))

  (delete-file file))
