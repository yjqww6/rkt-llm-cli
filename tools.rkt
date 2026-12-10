#lang racket/base
(require (for-syntax racket/base)
         "private/main.rkt"
         "private/ordered-json.rkt"
         racket/system
         racket/string
         syntax/parse/define
         racket/port)
(provide define-tool tool->string tools->string (struct-out Tool)
         shell_exec default-shell-confirm current-shell-confirm current-shell-output)

(begin-for-syntax
  (define-syntax-class Param #:datum-literals (:)
    (pattern [Name:id : Type:id
                      (~alt
                       (~once (~seq #:desc Desc:string))
                       (~optional (~seq #:enum Enum:expr))
                       (~optional (~and (~seq #:def E:expr)
                                        (~bind [(Def 1) (list #'(λ () E))]
                                               [(Required 1) '()]))
                                  #:defaults ([(Def 1) '()]
                                              [(Required 1) (list #'Name)]))
                       (~optional (~seq #:items Items:expr)))
                      ...]
      #:with Prop
      #'(jobj-build 'type (symbol->string 'Type)
                    'description Desc
                    (~? (~@ 'enum Enum))
                    (~? (~@ 'items Items))))))

(define-syntax-parser define-tool
  [(_ (Name:id Param:Param ...) #:desc Desc:expr Body:expr ...+)
   #'(define Name
       (Tool
        (symbol->string 'Name)
        (jobj-build
         'type "function"
         'function
         (jobj-build 'name (symbol->string 'Name)
                     'description Desc
                     'parameters
                     (jobj-build 'type "object"
                                 'properties (jobj-build (~@ 'Param.Name Param.Prop) ...)
                                 'required (map symbol->string (list 'Param.Required ... ...)))))
        (λ (arg)
          (define h (string->ojson arg))
          (define missing (check-missing h '(Param.Required ... ...)))
          (cond
            [missing missing]
            [else
             (define Param.Name (jobj-ref h 'Param.Name Param.Def ...)) ...
             Body ...]))))])

(define (check-missing j reqs)
  (define missings
    (for/list ([x (in-list reqs)]
               #:unless
               (assq x (JObj-assoc j)))
      x))
  (if (null? missings)
      #f
      (format "missing arguments: ~a"
              (string-join (map symbol->string missings) ", "))))

(define (tool->string tool)
  (ojson->string (Tool-desc tool)))

(define (tools->string tools)
  (ojson->string (map Tool-desc tools)))

(define current-shell-output (make-parameter #f))

(define (system/string cmd timeout)
  (define o (open-output-string))
  (define out (cond
                [(current-shell-output)
                 =>
                 (λ (p)
                   (combine-output o p))]
                [else o]))
  (define cust (make-custodian))
  (parameterize ([current-output-port out]
                 [current-error-port out]
                 [current-input-port (open-input-nowhere)]
                 [current-custodian cust]
                 [current-subprocess-custodian-mode 'kill]
                 [subprocess-group-enabled #t])
    (define t (thread (λ () (system cmd))))
    (dynamic-wind
     void
     (λ ()
       (cond
         [(sync/timeout timeout t)
          (get-output-string o)]
         [else
          (define s (get-output-string o))
          (cond
            [(> (string-length s) 0) (format "TIMEOUT\nOUTPUT:\n~a" s)]
            [else "TIMEOUT"])]))
     (λ ()
       (custodian-shutdown-all cust)))))

(define (default-shell-confirm cmd [desc #f])
  (call/color
   'red
   (λ () (display cmd)))
  (call/color
   'blue
   (λ () (printf "Desc: ~a" desc)))
  (printf "Confirm[y/n]:")
  (string=? "y" (read-line)))

(define current-shell-confirm (make-parameter default-shell-confirm))

(define-tool (shell_exec [cmd : string #:desc "command line to be executed"]
                         [timeout : integer #:desc "timeout in seconds. default to 60" #:def 60]
                         [desc : string #:desc "a short description about this command for user"])
  #:desc (format "execute shell command. system type: ~a" (system-type 'os))
  (cond
    [(current-shell-confirm)
     (if ((current-shell-confirm) cmd desc)
         (system/string cmd timeout)
         "Error: rejected by user")]
    [else
     (system/string cmd timeout)]))
