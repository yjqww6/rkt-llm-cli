#lang racket/base

(require json
         racket/symbol
         racket/port
         (submod json for-extension))

(provide (struct-out JObj)
         jobj-has-key? jobj-ref jobj-set
         read-json-ordered
         write-json-ordered
         ojson->string ojson->bytes
         string->ojson bytes->ojson)

(struct JObj (assoc) #:transparent)

(define (read-json-ordered in)
  (read-json* 'read-json-ordered in
              #:replace-malformed-surrogate? #f
              #:null (json-null)
              #:make-object  (λ (pairs) (JObj pairs))
              #:make-list    values
              #:make-key     string->symbol
              #:make-string  values))

(define (jobj-has-key? o key)
  (unless (JObj? o) (raise-argument-error 'jobj-has-key? "JObj?" o))
  (and (assq key (JObj-assoc o)) #t))

(define (jobj-ref o key [fail (λ () (error 'jobj-ref "key not found: ~a" key))])
  (unless (JObj? o) (raise-argument-error 'jobj-ref "JObj?" o))
  (cond
    [(assq key (JObj-assoc o)) => cdr]
    [else (fail)]))

(define (jobj-set o key val)
  (unless (JObj? o) (raise-argument-error 'jobj-set "JObj?" o))
  (JObj
   (let loop ([ls (JObj-assoc o)])
     (cond
       [(null? ls) (list (cons key val))]
       [(eq? (caar ls) key) (cons (cons (caar ls) val) (cdr ls))]
       [else (cons (car ls) (loop (cdr ls)))]))))

(define (write-json-ordered x o)
  (define (reject who)
    (λ (v) (raise-argument-error who "unreachable" v)))
  (define (write-scalar! v)
    (write-json* 'write-json-ordered v o
                 #:null (json-null)
                 #:encode 'control
                 #:indent #f
                 #:object-rep?       (λ (v) #f)
                 #:object-rep->hash  (reject 'write-json-ordered)
                 #:list-rep?         (λ (v) #f)
                 #:list-rep->list    (reject 'write-json-ordered)
                 #:key-rep?          (λ (v) #f)
                 #:key-rep->string   (reject 'write-json-ordered)
                 #:string-rep?       string?
                 #:string-rep->string values))
  (let loop ([x x])
    (cond
      [(JObj? x)
       (write-bytes #"{" o)
       (let ([first? #t])
         (for ([kv (in-list (JObj-assoc x))])
           (unless first? (write-bytes #"," o))
           (set! first? #f)
           (write-scalar! (symbol->immutable-string (car kv)))
           (write-bytes #":" o)
           (loop (cdr kv))))
       (write-bytes #"}" o)]
      [(list? x)
       (write-bytes #"[" o)
       (for/fold ([first? #t]) ([e (in-list x)])
         (unless first? (write-bytes #"," o))
         (loop e)
         #f)
       (write-bytes #"]" o)]
      [else
       (write-scalar! x)]))
  (void))
(define (ojson->string x)
  (define o (open-output-string))
  (write-json-ordered x o)
  (get-output-string o))

(define (ojson->bytes x)
  (define o (open-output-bytes))
  (write-json-ordered x o)
  (get-output-bytes o))

(define (string->ojson s)
  (read-json-ordered (open-input-string s)))

(define (bytes->ojson b)
  (read-json-ordered (open-input-bytes b)))
