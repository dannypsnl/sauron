#lang curly-fn racket/base
(provide fetch-project-templates)

(require json
         net/url
         racket/port
         try-catch-finally)

(define (fetch-project-templates)
  (try
    (map #{hash-ref %1 'name}
         (call/input-url
           (string->url "https://api.github.com/repos/racket-templates/racket-templates/contents/templates")
           get-pure-port
           (compose string->jsexpr port->string)))
    (catch _
           '("cli-command" "gui-app" "lang" "package" "ppict-slideshow" "qi-tutorial" "raco-command" "rosette" "template" "web-app"))))

(module+ test
  (require racket/runtime-path
           rackunit)

  (check-pred list? (fetch-project-templates))

  (define (hosts-contacted-by thunk)
    (define hosts '())
    (parameterize ([current-security-guard
                    (make-security-guard (current-security-guard)
                                         void
                                         (λ (_who host _port _mode) (set! hosts (cons host hosts))))])
      (thunk))
    hosts)
  (define-runtime-path this-module "project-templates.rkt")
  (check-equal? (hosts-contacted-by
                  (λ ()
                    (parameterize ([current-namespace (make-base-namespace)])
                      (dynamic-require this-module #f))))
                '()
                "loading the module does not use the network"))
