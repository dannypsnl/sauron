#lang racket/base
(provide (struct-out template)
         built-in-templates
         request-templates)
(require racket/format
         racket/port
         net/url)

(struct template (name description repository) #:transparent)

(define index-url
  "https://raw.githubusercontent.com/racket-templates/racket-templates/refs/heads/main/templates/.all")
(define repositories-that-do-not-exist '("racket-templates/raco-command"))

(define (github name description repository)
  (template name description (string-append "https://github.com/" repository)))

(define built-in-templates
  (list
   (github "cli-command" "A working example of a command line app" "racket-templates/cli-command")
   (github "gui-app" "A small app with a window" "racket-templates/gui-app")
   (github "lang" "A #lang of combinators and numeric constants" "racket-templates/lang")
   (github "library" "A Racket library with tests and documentation" "countvajhula/racket-library")
   (github "package" "A Racket package" "racket-templates/package")
   (github "ppict-slideshow" "A slideshow made with ppict" "racket-templates/ppict-slideshow-template")
   (github "project" "A Racket package with a single collection" "countvajhula/racket-project")
   (github "qi-tutorial" "An interactive tutorial for the Qi language" "countvajhula/qi-tutorial")
   (github "rosette" "Program verification and synthesis with Rosette" "racket-templates/rosette-template")
   (github "template" "A new template for this list" "racket-templates/template")
   (github "web-app" "A small web site" "racket-templates/web-app")))

(define (request-templates receive #:index [index index-url] #:timeout [seconds 3])
  (define connection (make-custodian))
  (define arrived (make-channel))
  (parameterize ([current-custodian connection])
    (thread (λ () (channel-put arrived (read-index index)))))
  (thread
   (λ ()
     (define templates (sync/timeout seconds arrived))
     (custodian-shutdown-all connection)
     (when (pair? templates)
       (receive templates)))))

(define (read-index index)
  (with-handlers ([exn:fail? (λ (_) #f)])
    (for*/list ([entry (in-list (call/input-url (string->url index) get-pure-port read))]
                [fields (in-value (apply hash entry))]
                #:when (eq? (hash-ref fields 'from) 'github)
                #:unless (member (hash-ref fields 'repo) repositories-that-do-not-exist))
      (github (~a (hash-ref fields 'name)) (~a (hash-ref fields 'desc)) (~a (hash-ref fields 'repo))))))

(module+ test
  (require racket/runtime-path
           racket/tcp
           rackunit)

  (define (call-with-server answer use)
    (define server (make-custodian))
    (define listener
      (parameterize ([current-custodian server])
        (define listener (tcp-listen 0 4 #t "127.0.0.1"))
        (thread (λ ()
                  (define-values (in out) (tcp-accept listener))
                  (answer out)))
        listener))
    (define-values (_host port _from-host _from-port) (tcp-addresses listener #t))
    (dynamic-wind
     void
     (λ () (use (format "http://127.0.0.1:~a/" port)))
     (λ () (custodian-shutdown-all server))))
  (define ((answer-with content) out)
    (write-string (string-append "HTTP/1.0 200 OK\r\n\r\n" content) out)
    (close-output-port out))
  (define (never-answer _out) (sync never-evt))
  (define (received-from answer #:timeout [timeout 3])
    (call-with-server
     answer
     (λ (index)
       (define received #f)
       (thread-wait (request-templates (λ (templates) (set! received templates))
                                       #:index index #:timeout timeout))
       received)))

  (test-case "the online list, without the templates that cannot be cloned"
    (define index
      (~s '((name new repo "somebody/new" from github desc "Brand new")
            (name raco-command repo "racket-templates/raco-command" from github desc "Gone")
            (name other repo "somebody/other" from elsewhere desc "Not on GitHub"))))
    (check-equal? (received-from (answer-with index))
                  (list (template "new" "Brand new" "https://github.com/somebody/new"))))

  (test-case "nothing is received when the answer is not a list of templates"
    (for ([answer '("404: Not Found" "" "()" "((name only))" "#<oops")])
      (check-false (received-from (answer-with answer)))))

  (test-case "a server that does not answer is given up"
    (define started (current-inexact-milliseconds))
    (check-false (received-from never-answer #:timeout 0.2))
    (check-true (< (- (current-inexact-milliseconds) started) 2000)))

  (define-runtime-path this-module "templates.rkt")
  (test-case "loading the module does not use the network"
    (define hosts '())
    (parameterize ([current-security-guard
                    (make-security-guard (current-security-guard)
                                         void
                                         (λ (_who host _port _mode) (set! hosts (cons host hosts))))]
                   [current-namespace (make-base-namespace)])
      (dynamic-require this-module #f))
    (check-equal? hosts '())))
