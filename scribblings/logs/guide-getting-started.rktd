(recorded-with "anvil/v1.8.4")
((module program racket/base
   (require racket/match web3)
   (with-anvil
    ()
    (match-define (list alice bob _ ...) (eth-accounts))
    (define receipt
      (send-transaction/receipt alice bob #:value (ether->wei 1)))
    (printf "block ~a\n" (receipt-block-number receipt))
    (printf "succeeded ~a\n" (receipt-succeeded? receipt))
    (printf "alice ~a ether\n" (wei->string (eth-get-balance alice)))
    (printf "bob ~a ether\n" (wei->string (eth-get-balance bob)))))
 (values "")
 ""
 "")
((require 'program)
 (values "")
 "block 1\nsucceeded #t\nalice 9998.999958 ether\nbob 10001 ether\n"
 "")
