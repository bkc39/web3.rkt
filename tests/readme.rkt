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

  (test-case "the README's program prints what the README shows"
    (match-define (list _ ... (list "racket" program) (list #f output) _ ...)
      (fenced-blocks (file->string readme)))
    (cond
      [(current-anvil-path)
       (with-temporary-directory (dir)
         (define file (build-path dir "first.rkt"))
         (display-to-file program file)
         (check-equal? (module-output file) output))]
      [else (printf "skipping the README's program: anvil not found\n")])))
