#lang racket/base

(require (for-syntax racket/base
                     racket/provide-transform
                     syntax/parse
                     "../abi/description.rkt"
                     (only-in "../abi/type.rkt" abi-signature-name)
                     "bound-application.rkt"
                     "define-contract.rkt")
         racket/contract/base
         (only-in racket/match match-define)
         syntax/parse/define
         "../abi.rkt"
         (only-in (submod "../abi/description.rkt" private) bytecode/c)
         (only-in "argument.rkt" address/c)
         (only-in "binding-rules.rkt" arity-message)
         "contract-call.rkt"
         (only-in "contract-keywords.rkt" bound-procedure/c)
         "exn.rkt"
         "keyword-rules.rkt")

(provide contract-bindings-out
         define-contract)

(define function/c (bound-procedure/c function address/c))
(define deploy/c (bound-procedure/c deploy))

(define (call-or-send who address f args options)
  (define run
    (if (calls? 'function (abi-function-state-mutability f)) call-function send-function))
  (run who address f args options))

(struct role (run contract))

(define function-roles
  (hasheq 'function (role call-or-send function/c)
          'call (role call-function function/c)
          'fill (role fill-function function/c)
          'estimate (role estimate-function (bound-procedure/c estimate address/c))))

(define deploy-roles
  (hasheq 'deploy (role deploy-address deploy/c)
          'fill (role fill-deploy deploy/c)
          'estimate (role estimate-deploy (bound-procedure/c estimate))))

(struct bound (procedure contract positive name uses))

(define (bound-reference b negative)
  (define neg (or negative 'top-level))
  (hash-ref! (bound-uses b) neg
             (lambda ()
               (contract (bound-contract b) (bound-procedure b) (bound-positive b) neg
                         (bound-name b) #f))))

(define-syntax-parse-rule (here)
  (variable-reference->module-source (#%variable-reference)))

(define-syntax-parse-rule (define-bound id:id procedure:expr roles:id
                            (~and function (~or* _:str #f))
                            (overload ...) kind:id)
  #:with (record) (generate-temporaries #'(id))
  (begin
    (define record
      (bound procedure (role-contract (hash-ref roles 'kind)) (here) 'id (make-hash)))
    (define-syntax id
      (bound-procedure-info (quote-syntax (bound-reference record (here)))
                            'id 'function '(overload ...) 'kind))))

(define (raise-arity name message)
  (raise (exn:fail:contract:arity (format "~a: ~a" name message) (current-continuation-marks))))

(define (options name kind function mutability kws kw-args)
  (define allowed (keywords-of kind mutability))
  (for/hasheq ([kw (in-list kws)]
               [v (in-list kw-args)])
    (unless (memq kw allowed)
      (raise (exn:fail:contract (format "~a: ~a" name (keyword-message kind function mutability kw))
                                (current-continuation-marks))))
    (values kw v)))

(define (function-procedure name d indices kind)
  (define items (contract-abi-items d))
  (define functions (for/list ([k (in-list indices)]) (list-ref items k)))
  (define errors (contract-abi-errors d))
  (define function (abi-signature-name (car functions)))
  (define run-function (role-run (hash-ref function-roles kind)))
  (define (inputs f)
    (length (abi-signature-inputs f)))
  (define (run kws kw-args positional)
    (define given (max 0 (sub1 (length positional))))
    (define f (and (pair? positional) (findf (lambda (f) (= (inputs f) given)) functions)))
    (unless f
      (raise-arity name (arity-message function (map inputs functions) given)))
    (define given-options
      (options name kind function (abi-function-state-mutability f) kws kw-args))
    (match-define (cons address args) positional)
    (run-function name address f args (options-within given-options errors)))
  (procedure-rename (make-keyword-procedure (lambda (kws kw-args . positional)
                                              (run kws kw-args positional)))
                    name))

(define (deploy-procedure name d kind)
  (define run-deploy (role-run (hash-ref deploy-roles kind)))
  (define constructor (contract-abi-constructor d))
  (define arity (if constructor (length (abi-signature-inputs constructor)) 0))
  (define mutability
    (if constructor (abi-constructor-state-mutability constructor) 'nonpayable))
  (define errors (contract-abi-errors d))
  (define bytecode (contract-abi-bytecode d))
  (define (run kws kw-args args)
    (unless bytecode
      (raise (exn:fail:web3 (format "~a: no bytecode" name) (current-continuation-marks))))
    (unless (= (length args) arity)
      (raise-arity name (arity-message "the constructor" (list arity) (length args) #:deploy? #t)))
    (define given-options (options name kind #f mutability kws kw-args))
    (run-deploy name bytecode (or constructor "constructor()") args
                (options-within given-options errors)))
  (procedure-rename (make-keyword-procedure (lambda (kws kw-args . args) (run kws kw-args args)))
                    name))

(begin-for-syntax
  (define (binding-definition b d abi)
    (define id (binding-id b))
    (define indices (binding-indices b))
    (define items (contract-abi-items d))
    (define kind (binding-kind b))
    (cond
      [(eq? kind 'event) #`(define #,id (list-ref (contract-abi-items #,abi) #,indices))]
      [(deployment? b)
       (define constructor (contract-abi-constructor d))
       (define arity (if constructor (length (abi-constructor-parameters constructor)) 0))
       (define mutability
         (if constructor (abi-constructor-state-mutability constructor) 'nonpayable))
       #`(define-bound #,id (deploy-procedure '#,id #,abi '#,kind) deploy-roles
           #f (#,(overload arity mutability)) #,kind)]
      [else
       (define functions (for/list ([k (in-list indices)]) (list-ref items k)))
       (define overloads
         (for/list ([f (in-list functions)])
           (overload (length (abi-function-parameters f)) (abi-function-state-mutability f))))
       #`(define-bound #,id (function-procedure '#,id #,abi '#,indices '#,kind) function-roles
           #,(abi-signature-name (car functions)) #,overloads #,kind)])))

(define-syntax (define-contract stx)
  (syntax-parse stx
    [(_ name:id
        (~alt src:source
              (~optional (~seq #:bytecode
                               (~var bytecode (expr/c #'bytecode/c
                                                      #:name "the #:bytecode expression"))
                               (~bind [bytecode? #t]))
                         #:name "#:bytecode clause"
                         #:too-many "too many #:bytecode clauses"
                         #:defaults ([bytecode? #f]))
              (~optional (~seq #:rename (~describe "([key rename-id] ...) after #:rename"
                                                   (rename:rename-clause ...)))
                         #:name "#:rename clause"
                         #:too-many "too many #:rename clauses"
                         #:defaults ([(rename 1) '()])))
        ...)
     #:fail-when (null? (attribute src.start)) "expected #:file or at least one item"
     #:do [(define-values (second-source reason) (source-conflict (attribute src.start)))]
     #:fail-when second-source reason
     #:do [(define d (car (attribute src.description)))
           (define deploy? (or (attribute bytecode?) (and (contract-abi-bytecode d) #t)))
           (define bindings
             (description-bindings stx #'name d (car (attribute src.where))
                                   (syntax->list #'(rename ...)) deploy?))]
     #:with (abi) (generate-temporaries '(abi))
     #:with items #`'#,(map abi-item->sexp (contract-abi-items d))
     #:with artifact-bytecode (datum->syntax #'name (contract-abi-bytecode d))
     #:with (id ...) (map binding-id bindings)
     #:with (definition ...) (map (lambda (b) (binding-definition b d #'abi)) bindings)
     #'(begin
         (define abi (contract-abi items #:bytecode (~? bytecode.c artifact-bytecode)))
         (define-syntax name
           (contract-binding-info (quote-syntax abi) (list (quote-syntax id) ...)))
         definition ...)]))

(define-syntax contract-bindings-out
  (make-provide-transformer
   (lambda (stx modes)
     (syntax-parse stx
       [(_ id:id ...)
        (define names
          (for/list ([i (in-list (syntax->list #'(id ...)))])
            (define info (syntax-local-value i (lambda () #f)))
            (unless (contract-binding-info? info)
              (raise-syntax-error #f "not a define-contract binding" stx i))
            (cons i (contract-binding-info-names info))))
        (expand-export #`(combine-out #,@(apply append names)) modes)]))))
