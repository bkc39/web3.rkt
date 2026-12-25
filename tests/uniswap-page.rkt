#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/guide-program.rkt" guide-program-output)
           (only-in "helpers/manual.rkt" manual-page-forms)
           (only-in "helpers/recorded-node.rkt" call-with-recorded-node))

  (define page (collection-file-path "uniswap.scrbl" "web3" "scribblings" "guide"))

  (define expected
    (string-append "26641957\n"
                   "\"7550569.230692\"\n"
                   "\"5569.007340708001398292\"\n"
                   "\"1351.510171\"\n"
                   "-169626.141957 USDC, 128.260098967183244273 WETH\n"
                   "18434.816194 USDC, -14.139748113375273028 WETH\n"
                   "137684.355018 USDC, -103.424741140601410414 WETH\n"
                   "856.996032 USDC, -0.63192506228807811 WETH\n"
                   "\"1356.67776\"\n"))

  (test-case "the Uniswap chapter's examples, typed as one module, print what the chapter shows"
    (call-with-recorded-node
     (lambda (url)
       (check-equal? (guide-program-output (manual-page-forms page "examples") url) expected)))))
