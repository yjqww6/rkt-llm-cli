#lang typed/racket/base/shallow
(provide (all-defined-out))

(require/typed/provide
 "ordered-json.rkt"
 [#:struct JObj ([assoc : (Listof (Pairof Symbol Ordered-JSExpr))])])

(define-type Ordered-JSExpr
  (U 'null Boolean String Integer Inexact-Real (Listof Ordered-JSExpr) JObj))

(require/typed/provide
 "ordered-json.rkt"
 [jobj-has-key? (JObj Symbol -> Boolean)]
 [jobj-ref (All (a) (JObj Symbol (-> a) -> (U Ordered-JSExpr a)))]
 [jobj-set (JObj Symbol Ordered-JSExpr -> JObj)]
 [read-json-ordered (Input-Port -> Ordered-JSExpr)]
 [write-json-ordered (Ordered-JSExpr Output-Port -> Void)]
 [ojson->string (Ordered-JSExpr -> String)]
 [ojson->bytes (Ordered-JSExpr -> Bytes)]
 [string->ojson (String -> Ordered-JSExpr)]
 [bytes->ojson (Bytes -> Ordered-JSExpr)])

(require/typed/provide
 net/base64
 [base64-encode (-> Bytes Bytes Bytes)])

(require/typed/provide
 net/url
 [#:opaque URL url?]
 [string->url (-> String URL)]
 [http-sendrecv/url
  (URL
   [#:method (U Bytes String Symbol)]
   [#:headers (Listof (U Bytes String))]
   [#:data (Option (U Bytes String))]
   [#:content-decode (Listof Symbol)]
   -> (Values Bytes (Listof Bytes) Input-Port))])

(module+ ext
  (require racket/match (for-syntax racket/base))
  (provide jobj*)
  #;
  (define-match-expander jobj*
    (λ (stx)
      (syntax-case stx ()
        [(_ [K V] ...)
         #'(? JObj? (app jobj-assoc (list-no-order (cons K V) ... _ (... ...))))])))

  (define-match-expander jobj*
    (λ (stx)
      (define (f one)
        (syntax-case one ()
          [(K V)
           #'(app
              (λ (l)
                (assq K l))
              (cons _ V))]
          [(K V #:default D)
           #'(app (λ (l) : (Option (Pairof Symbol Ordered-JSExpr))
                    (define k K)
                    (or (assq k l) (cons k D)))
                  (cons _ V))]))
      (syntax-case stx ()
        [(_ P ...)
         (with-syntax ([(L ...) (map f (syntax->list #'(P ...)))])
           #`(? JObj? (app JObj-assoc (and L ...))))])))
  #;
  (match (jobj '((a . 1)))
    [(jobj* ['a x] ['b y #:default 3]) (cons x y)]))