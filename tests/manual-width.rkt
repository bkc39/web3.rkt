#lang racket/base

(module+ test
  (require (only-in racket/file display-lines-to-file)
           (only-in racket/list remove-duplicates)
           rackunit
           (only-in "../scribblings/record.rkt" anvil-chapters)
           (only-in "helpers/manual.rkt" wide-example-lines)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define (xs n)
    (make-string n #\x))

  (test-case "no line of example code in a recorded chapter is wider than 76 characters"
    (for* ([scrbl (in-list (remove-duplicates (hash-values (anvil-chapters))))]
           [problem (in-list (wide-example-lines scrbl))])
      (fail problem)))

  (test-case "a wide line names the file and the form, counted from the form's own column"
    (with-temporary-directory (dir)
      (define scrbl (build-path dir "chapter.scrbl"))
      (define indent (make-string 10 #\space))
      (define (in-block line)
        (string-append indent line))
      (define fits `(list ,(xs 65)))
      (define nested `(+ 1 (string-length ,(xs 53))))
      (define raised `(list ,(xs 66)))
      (define defined `(define x ,(xs 64)))
      (display-lines-to-file
       (list "@examples[#:eval ev"
             (in-block "#:label #f")
             (in-block (format "~s" fits))
             (in-block "(+ 1")
             (in-block (format "   (string-length ~s))" (xs 53)))
             (in-block "; a comment")
             (in-block (format "(eval:error ~s)" raised))
             (in-block "]")
             "@module-example[#:eval ev"
             (format "~s" `(define y ,(xs 63)))
             (format "~s" defined)
             "]")
       scrbl)
      (check-equal? (wide-example-lines scrbl)
                    (list (format "~a: a line of 77 characters in ~.s" scrbl nested)
                          (format "~a: a line of 77 characters in ~.s" scrbl raised)
                          (format "~a: a line of 77 characters in ~.s" scrbl defined))))))
