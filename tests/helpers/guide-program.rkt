#lang racket/base

(require racket/match
         (only-in "examples.rkt" module-output)
         (only-in "temporary.rkt" with-temporary-directory))

(provide guide-program-output
         substitute)

(define public-node "https://ethereum-rpc.publicnode.com")

;; What the Guide tells a reader to require, in Concepts.
(define guide-require '(require racket/list racket/match web3))

(define (urls form)
  (match form
    [(cons head tail) (append (urls head) (urls tail))]
    [(pregexp #px"^https?://") (list form)]
    [_ '()]))

(define (substitute form old new)
  (match form
    [(== old) new]
    [(cons head tail) (cons (substitute head old new) (substitute tail old new))]
    [_ form]))

;; What a chapter's forms, typed as one module, print when they read from node-url instead of the
;; public node they name.
(define (guide-program-output forms node-url)
  (define others (remove* (list public-node) (urls forms)))
  (unless (null? others)
    (error 'guide-program-output "the chapter reads from a node other than ~a: ~a"
           public-node others))
  (with-temporary-directory (dir)
    (define file (build-path dir "program.rkt"))
    (with-output-to-file file
      (lambda ()
        (displayln "#lang racket/base")
        (for ([form (in-list (cons guide-require (substitute forms public-node node-url)))])
          (writeln form))))
    (module-output file)))
