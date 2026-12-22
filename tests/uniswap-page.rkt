#lang racket/base

(module+ test
  (require racket/match
           rackunit
           (only-in "helpers/examples.rkt" module-output)
           (only-in "helpers/manual.rkt" manual-page-examples)
           (only-in "helpers/recorded-node.rkt" call-with-recorded-node)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define page (collection-file-path "uniswap.scrbl" "web3" "scribblings" "guide"))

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
      [(cons head tail) (cons (substitute head old new) (substitute tail old new))]
      [(== old) new]
      [_ form]))

  (define expected
    (string-append "26641957\n"
                   "\"7550569.230692\"\n"
                   "\"5569.007340708001398292\"\n"
                   "\"1351.510171\"\n"
                   "-169626.141957 USDC, 128.260098967183244273 WETH\n"
                   "18434.816194 USDC, -14.139748113375273028 WETH\n"
                   "137684.355018 USDC, -103.424741140601410414 WETH\n"
                   "856.996032 USDC, -0.63192506228807811 WETH\n"))

  (test-case "the Uniswap chapter's examples, typed as one module, print what the chapter shows"
    (define forms (manual-page-examples page))
    (define others (remove* (list public-node) (urls forms)))
    (cond
      [(not (null? others)) (fail (format "the chapter reads from a node not recorded: ~a" others))]
      [else
       (call-with-recorded-node
        (lambda (url)
          (with-temporary-directory (dir)
            (define file (build-path dir "uniswap.rkt"))
            (with-output-to-file file
              (lambda ()
                (displayln "#lang racket/base")
                (for ([form (in-list (cons guide-require (substitute forms public-node url)))])
                  (writeln form))))
            (check-equal? (module-output file) expected))))])))
