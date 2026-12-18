#lang racket/base

(module+ test
  (require (only-in racket/file display-to-file file->string)
           racket/match
           ;; whole-module: define-runtime-path needs bindings only-in strips
           racket/runtime-path
           rackunit
           (only-in web3 current-anvil-path)
           (only-in "helpers/examples.rkt" module-output)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define-runtime-path readme "../README.md")

  (define (fenced-blocks text)
    (regexp-match* #px"```(racket)?\n(.*?)```" text #:match-select cdr))

  ;; Each racket block with the untagged block after it, its output, or #f when there is none.
  (define (readme-programs text)
    (let loop ([blocks (fenced-blocks text)])
      (match blocks
        [(list* (list "racket" program) (list #f output) rest)
         (cons (list program output) (loop rest))]
        [(cons (list "racket" program) rest) (cons (list program #f) (loop rest))]
        [(cons _ rest) (loop rest)]
        ['() '()])))

  (test-case "every racket block of a README is paired with the block after it"
    (check-equal? (readme-programs "```\nraco\n```\n```racket\na\n```\n```\nA\n```\n```racket\nb\n```\n")
                  '(("a\n" "A\n") ("b\n" #f))))

  (test-case "each of the README's programs prints what the README shows after it"
    (define programs (readme-programs (file->string readme)))
    (check-not-equal? programs '())
    (cond
      [(current-anvil-path)
       (for ([entry (in-list programs)])
         (match-define (list program output) entry)
         (check-not-false output (format "no output shown after ~s" program))
         (with-temporary-directory (dir)
           (define file (build-path dir "first.rkt"))
           (display-to-file program file)
           (check-equal? (module-output file) output)))]
      [else (displayln "skipping the README's programs: anvil not found")])))
