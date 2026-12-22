#lang racket/base

(module+ test
  (require (only-in racket/file display-lines-to-file)
           (only-in racket/list remove-duplicates)
           ;; whole-module: define-runtime-path needs bindings only-in strips
           racket/runtime-path
           rackunit
           (only-in "../scribblings/record.rkt" anvil-chapters)
           (only-in "helpers/manual.rkt" wide-example-lines)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define-runtime-path real-nodes "../scribblings/guide/mainnet.scrbl")

  (define (xs n)
    (make-string n #\x))

  (define indent (make-string 10 #\space))

  (define (in-block line)
    (string-append indent line))

  (define (wide-lines-in . lines)
    (with-temporary-directory (dir)
      (define scrbl (build-path dir "chapter.scrbl"))
      (display-lines-to-file lines scrbl)
      (for/list ([problem (in-list (wide-example-lines scrbl))])
        (regexp-replace #rx"^[^:]*: " problem ""))))

  (define (wide width form)
    (format "a line of ~a characters in ~.s" width form))

  (test-case "no line of example code in a recorded chapter is wider than 76 characters"
    (for* ([scrbl (in-list (remove-duplicates (hash-values (anvil-chapters))))]
           [problem (in-list (wide-example-lines scrbl))])
      (fail problem)))

  (test-case "no line of example code in Real Nodes is wider than 76 characters"
    (for ([problem (in-list (wide-example-lines real-nodes))])
      (fail problem)))

  (test-case "a wide line names the file and the form"
    (with-temporary-directory (dir)
      (define scrbl (build-path dir "chapter.scrbl"))
      (display-lines-to-file (list "@examples[#:eval ev" (format "~s])" `(list ,(xs 66)))) scrbl)
      (check-equal? (wide-example-lines scrbl)
                    (list (format "~a: ~a" scrbl (wide 77 `(list ,(xs 66))))))))

  (test-case "a line is counted from its form's own column, prompt included"
    (check-equal? (wide-lines-in "@examples[#:eval ev"
                                 (in-block "#:label #f")
                                 (in-block (format "~s" `(list ,(xs 65))))
                                 (in-block "(+ 1")
                                 (in-block (format "   (string-length ~s))" (xs 53)))
                                 (in-block "; a comment")
                                 (in-block (format "(eval:error ~s)" `(list ,(xs 66))))
                                 (in-block "]")
                                 "@module-example[#:eval ev #:file \"f.rkt\""
                                 (format "~s" `(define y ,(xs 63)))
                                 (format "~s" `(define x ,(xs 64)))
                                 "]")
                  (list (wide 77 `(+ 1 (string-length ,(xs 53))))
                        (wide 77 `(list ,(xs 66)))
                        (wide 77 `(define x ,(xs 64))))))

  (test-case "a keyword that takes no value is followed by a form, and #:no-prompt drops the prompt"
    (check-equal? (wide-lines-in "@examples[#:eval ev"
                                 (in-block "#:no-inset")
                                 (in-block (format "~s" `(list ,(xs 66))))
                                 (in-block "]")
                                 "@examples[#:eval ev #:no-prompt"
                                 (in-block (format "~s" `(list ,(xs 67))))
                                 (in-block (format "~s" `(list ,(xs 68))))
                                 (in-block "]"))
                  (list (wide 77 `(list ,(xs 66)))
                        (wide 77 `(list ,(xs 68))))))

  (test-case "a string literal over two source lines is measured on one"
    (check-equal? (wide-lines-in "@examples[#:eval ev"
                                 (in-block (format "(string-length \"~a" (xs 30)))
                                 (format "~a\")]" (xs 30)))
                  (list (wide 81 `(string-length ,(format "~a\n~a" (xs 30) (xs 30)))))))

  (test-case "eval:alts and eval:check are measured by the part they show"
    (check-equal? (wide-lines-in "@examples[#:eval ev"
                                 (in-block (format "(eval:alts (list 1) ~s)" `(list ,(xs 70))))
                                 (in-block (format "(eval:check ~s 0)" `(list ,(xs 66))))
                                 (in-block "]"))
                  (list (wide 77 `(list ,(xs 66))))))

  (test-case "a block comment is skipped"
    (check-equal? (wide-lines-in "@examples[#:eval ev"
                                 (in-block (format "~s" `(list ,(xs 66))))
                                 (in-block "#| a comment |#]"))
                  (list (wide 77 `(list ,(xs 66))))))

  (test-case "racketblock and racketmod forms have no prompt"
    (check-equal? (wide-lines-in "@racketblock["
                                 (format "~s" `(list ,(xs 67)))
                                 (format "~s]" `(list ,(xs 68)))
                                 "@racketmod[#:file \"f.rkt\" racket/base"
                                 (format "~s]" `(list ,(xs 68))))
                  (list (wide 77 `(list ,(xs 68)))
                        (wide 77 `(list ,(xs 68)))))))
