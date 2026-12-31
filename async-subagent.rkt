#lang racket/base

(module implementation typed/racket/base/shallow
  (require "main.rkt"
           "tools-loop.rkt"
           "private/types.rkt"
           racket/list
           racket/match
           racket/port
           typed/racket/date)
  (provide call-with-subagent-manager
           async-subagent-progress-json
           async-subagent-launch
           async-subagent-wait-tool
           async-subagent-cancel-tool
           inspect-subagent
           (struct-out AsyncSubagentProgressEntry))

  (define-type AsyncSubagentStatus (U 'running 'succeeded 'failed 'cancelled))
  (define-type WaitMode (U 'when_all 'when_any))
  (define-type AsyncSubagentResult (U MessageContent #f))
  (define-type AsyncSubagentHook (-> (-> MessageContent) MessageContent))

  (struct AsyncSubagentProgressEntry
    ([seq : Integer] [time : String] [text : String])
    #:transparent)

  (struct AsyncSubagentTask
    ([id : String]
     [name : String]
     [prompt : String]
     [hook : AsyncSubagentHook]
     [cust : Custodian]
     [thread : (Option Thread)]
     [lock : Semaphore]
     [status : AsyncSubagentStatus]
     [result : AsyncSubagentResult]
     [error : (Option String)]
     [done : Semaphore]
     [progress : (Listof AsyncSubagentProgressEntry)]
     [progress-next : Integer]
     [history : History])
    #:mutable #:transparent)

  (struct AsyncSubagentRegistry
    ([tasks : (HashTable String AsyncSubagentTask)]
     [lock : Semaphore]
     [closed? : Boolean]
     [hook : AsyncSubagentHook]
     [original-tools : (Listof Tool)]
     [max-running : (Option Natural)])
    #:mutable #:transparent)

  (define current-async-subagent-registry
    (make-parameter (ann #f (Option AsyncSubagentRegistry))))

  (define current-async-subagent-task
    (make-parameter (ann #f (Option AsyncSubagentTask))))

  (define (utc-iso8601 [timestamp : Real]) : String
    (parameterize ([date-display-format 'iso-8601])
      (string-append
       (date->string (seconds->date timestamp #t) #t)
       "Z")))

  (define (record-async-subagent-progress! [task : AsyncSubagentTask] [text : String])
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       (define seq (AsyncSubagentTask-progress-next task))
       (define entry
         (AsyncSubagentProgressEntry seq (utc-iso8601 (current-seconds)) text))
       (set-AsyncSubagentTask-progress!
        task (cons entry (AsyncSubagentTask-progress task)))
       (set-AsyncSubagentTask-progress-next! task (add1 seq))
       entry)))

  (define (snapshot-async-subagent-history! [task : AsyncSubagentTask] [history : History]) : Void
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       (set-AsyncSubagentTask-history! task (append history '()))))
    (void))

  (define (snapshot-async-subagent-history-on-exit! [task : AsyncSubagentTask]) : Void
    (define h (current-history))
    ;; Before the first interactive chat commits, current-history is empty;
    ;; retain the initial prompt snapshot in that case.
    (when (pair? h)
      (snapshot-async-subagent-history! task h)))

  (define (find-async-subagent [id : String] #:registry [registry : (Option AsyncSubagentRegistry) (current-async-subagent-registry)])
    (and registry
        (call-with-semaphore
         (AsyncSubagentRegistry-lock registry)
         (λ () (hash-ref (AsyncSubagentRegistry-tasks registry) id #f)))))

  (define (register-async-subagent-task!-locked [registry : AsyncSubagentRegistry] [task : AsyncSubagentTask])
    (define id (AsyncSubagentTask-id task))
    (when (hash-has-key? (AsyncSubagentRegistry-tasks registry) id)
      (error 'register-async-subagent-task! "duplicate async subagent id: ~a" id))
    (hash-set! (AsyncSubagentRegistry-tasks registry) id task))

  (struct exn:fail:async-subagent-limit exn:fail ()
    #:transparent)

  ;; The registry lock is held by the caller. Task completion never acquires
  ;; the registry lock, so this lock ordering cannot deadlock.
  (define (running-async-subagent-count-locked [registry : AsyncSubagentRegistry]) : Natural
    (for/fold ([count : Natural 0])
              ([task (in-list (hash-values (AsyncSubagentRegistry-tasks registry)))])
      (if (call-with-semaphore
           (AsyncSubagentTask-lock task)
           (λ () (eq? (AsyncSubagentTask-status task) 'running)))
          (add1 count)
          count)))

  (define (check-async-subagent-capacity! [registry : AsyncSubagentRegistry]) : Void
    (define max-running (AsyncSubagentRegistry-max-running registry))
    (when (and max-running
               (>= (running-async-subagent-count-locked registry) max-running))
      (raise
       (exn:fail:async-subagent-limit
        (format "maximum number of running async subagents reached (running limit: ~a)"
                max-running)
        (current-continuation-marks)))))

  (define (finish-async-subagent-task! [task : AsyncSubagentTask] [status : AsyncSubagentStatus] [result : AsyncSubagentResult] [error : (Option String)])
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       ;; The first terminal state wins, including cancellation races.
       (when (eq? (AsyncSubagentTask-status task) 'running)
         (set-AsyncSubagentTask-status! task status)
         (set-AsyncSubagentTask-result! task result)
         (set-AsyncSubagentTask-error! task error)
         (semaphore-post (AsyncSubagentTask-done task)))))
    task)

  (define (remaining-wait-seconds [deadline : Real]) : Nonnegative-Real
    (define remaining (/ (- deadline (current-inexact-milliseconds)) 1000))
    (if (<= remaining 0) 0 remaining))

  ;; `semaphore-peek-evt' is persistent, so completion can wake any number of
  ;; waiters without consuming the semaphore.
  (define (await-async-subagents [tasks : (Listof AsyncSubagentTask)] [mode : WaitMode] [timeout : (Option Real)])
    (define deadline
      (and timeout
           (+ (current-inexact-milliseconds) (* timeout 1000))))
    (if (null? tasks)
        (void)
        (if (eq? mode 'when_any)
            (let ([events
                   (map (λ ([task : AsyncSubagentTask])
                          (semaphore-peek-evt (AsyncSubagentTask-done task)))
                        tasks)])
              (if deadline
                  (apply sync/timeout (remaining-wait-seconds deadline) events)
                  (apply sync/timeout #f events)))
            (for/and ([task tasks])
              (let ([event (semaphore-peek-evt (AsyncSubagentTask-done task))])
                (if deadline
                    (and (sync/timeout (remaining-wait-seconds deadline) event) #t)
                    (and (sync/timeout #f event) #t))))))
    tasks)

  (define (async-subagent-cancelled? [task : AsyncSubagentTask]) : Boolean
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ () (eq? (AsyncSubagentTask-status task) 'cancelled))))

  (define (raise-async-subagent-cancel! [task : AsyncSubagentTask]) : Void
    (when (async-subagent-cancelled? task)
      (break-thread (current-thread))))

  (define (cancel-async-subagent [task : AsyncSubagentTask])
    (define should-stop?
      (call-with-semaphore
       (AsyncSubagentTask-lock task)
       (λ ()
         (if (eq? (AsyncSubagentTask-status task) 'running)
             (begin
               (set-AsyncSubagentTask-status! task 'cancelled)
               (set-AsyncSubagentTask-result! task #f)
               (set-AsyncSubagentTask-error! task "cancelled")
               #t)
             #f))))
    (define th (AsyncSubagentTask-thread task))
    (when should-stop?
      ;; Let the child unwind through call/interrupt and snapshot its history
      ;; before shutting down its custodian.
      (when (and th (thread-running? th) (not (eq? th (current-thread))))
        (with-handlers ([exn:fail? void])
          (break-thread th))
        ;; Give call/interrupt a chance to unwind, but do not let a tool
        ;; that swallows breaks block cancellation forever.
        (unless (sync/timeout 0.5 th)
          (with-handlers ([exn:fail? void])
            (break-thread th))))
      (with-handlers ([exn:fail? void])
        (custodian-shutdown-all (AsyncSubagentTask-cust task)))
      (semaphore-post (AsyncSubagentTask-done task)))
    task)

  (define (close-async-subagent-registry! [registry : AsyncSubagentRegistry])
    (define should-close?
      (call-with-semaphore
       (AsyncSubagentRegistry-lock registry)
       (λ ()
         (if (AsyncSubagentRegistry-closed? registry)
             #f
             (begin
               (set-AsyncSubagentRegistry-closed?! registry #t)
               #t)))))
    (when should-close?
      (define tasks
        (call-with-semaphore
         (AsyncSubagentRegistry-lock registry)
         (λ () (hash-values (AsyncSubagentRegistry-tasks registry)))))
      (for ([task (in-list tasks)])
        (cancel-async-subagent task))
      (call-with-semaphore
       (AsyncSubagentRegistry-lock registry)
       (λ () (hash-clear! (AsyncSubagentRegistry-tasks registry))))))

  (define (run-async-subagent-task [task : AsyncSubagentTask] [tools : (Listof Tool)])
    (define (run!)
      (define prompt
        (make-user
         (list "You are the subagent, prompt:\n"
               (AsyncSubagentTask-prompt task))))
      ;; Keep a raw history snapshot in the task so the parent does not have
      ;; to parse JSON or depend on the child's parameterization.
      (snapshot-async-subagent-history! task (list prompt))
      (define chatter (current-interactive-chatter))
      (current-interactive-chatter
       (λ ([i : Interactive] [s : Streaming] [o : Options]) : Msg
         (raise-async-subagent-cancel! task)
         (define response (chatter i s o))
         (snapshot-async-subagent-history! task (current-history))
         (raise-async-subagent-cancel! task)
         response))
      (chat (User #f prompt))
      (snapshot-async-subagent-history! task (current-history))
      (execute-loop)
      (snapshot-async-subagent-history! task (current-history))
      (Msg-content (last (current-history))))
    (define outcome
      (with-handlers
       ([exn:break?
         (λ ([e : exn:break])
           (snapshot-async-subagent-history-on-exit! task)
           (list 'cancelled #f "interrupted"))]
        [exn?
         (λ ([e : exn])
           (snapshot-async-subagent-history-on-exit! task)
           (list 'failed #f (exn-message e)))])
       (define response
         ;; Install tools before the hook so it can customize them.
         (parameterize ([current-tools tools])
           ((AsyncSubagentTask-hook task) run!)))
       (list 'succeeded response #f)))
    (match outcome
      [(list status result error)
       (finish-async-subagent-task! task status result error)])
    ;; Publish the result before releasing resources; cancellation may already
    ;; have shut the custodian down.
    (with-handlers ([exn:fail? void])
      (custodian-shutdown-all (AsyncSubagentTask-cust task))))

  (define (start-async-subagent-task! [task : AsyncSubagentTask] [tools : (Listof Tool)])
    (define output (open-output-nowhere))
    ;; `thread' inherits parameters, so snapshot a private environment here.
    (parameterize
     ([current-custodian (AsyncSubagentTask-cust task)]
      [current-history '()]
      [current-async-subagent-registry #f]
      [current-async-subagent-task task]
      [current-output-port output]
      [current-error-port output]
      [current-input-port (open-input-string "")]
      [current-streaming (λ () (λ (s type) (void)))])
     (define th
       (thread
        (λ ()
          (call-with-continuation-prompt
           (λ () (run-async-subagent-task task tools))
           break-prompt-tag
           (λ ([cc : (-> Nothing)]) (cc))))))
     (set-AsyncSubagentTask-thread! task th)))

  (define (spawn-async-subagent [id : String] [prompt : String] #:name [name : String "subagent"] #:tools [tools : (Listof Tool)])
    (define registry (current-async-subagent-registry))
    (unless registry
      (error 'spawn-async-subagent "call-with-subagent-manager is required"))
    (define hook (AsyncSubagentRegistry-hook registry))
    (define lock (AsyncSubagentRegistry-lock registry))
    (call-with-semaphore
     lock
     (λ ()
       (when (AsyncSubagentRegistry-closed? registry)
         (error 'spawn-async-subagent "async subagent manager is closed"))
       (when (hash-has-key? (AsyncSubagentRegistry-tasks registry) id)
         (error 'register-async-subagent-task! "duplicate async subagent id: ~a" id))
       (check-async-subagent-capacity! registry)
       (define cust (make-custodian))
       (define task
         (AsyncSubagentTask
          id name prompt hook cust #f
          (make-semaphore 1) 'running #f #f (make-semaphore 0) '() 1 '()))
       (register-async-subagent-task!-locked registry task)
       (with-handlers
        ([exn?
          (λ ([e : exn])
            (finish-async-subagent-task! task 'failed #f (exn-message e))
            (with-handlers ([exn:fail? void])
              (custodian-shutdown-all cust))
            (raise e))])
        (start-async-subagent-task! task tools))
       task)))

  (define (content->string [content : AsyncSubagentResult]) : String
    (cond
      [(string? content) content]
      [(list? content)
       (apply string-append
              (map (λ (part) (if (string? part) part (format "~s" part))) content))]
      [(not content) ""]
      [else (format "~s" content)]))

  (define (progress-entry->jobj [entry : AsyncSubagentProgressEntry]) : JObj
    (jobj-build
     'seq (AsyncSubagentProgressEntry-seq entry)
     'time (AsyncSubagentProgressEntry-time entry)
     'text (AsyncSubagentProgressEntry-text entry)))

  (define (task->jobj [task : AsyncSubagentTask]) : JObj
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       (define status (AsyncSubagentTask-status task))
       (define result (AsyncSubagentTask-result task))
       (define error (AsyncSubagentTask-error task))
       (define progress (reverse (AsyncSubagentTask-progress task)))
       (jobj-build
        'id (AsyncSubagentTask-id task)
        'name (AsyncSubagentTask-name task)
        'status (symbol->string status)
        'result (if (eq? status 'succeeded) (content->string result) "")
        'error (or error "")
        'progress (map progress-entry->jobj progress)))))

  (define (async-subagent-task->json [task : AsyncSubagentTask]) : String
    (ojson->string (task->jobj task)))

  (define (unknown-task [id : String]) : String
    (format "Error: unknown async subagent id: ~a" id))

  (: inspect-subagent
   (case->
    (-> String 'status (U AsyncSubagentStatus #f))
    (-> String 'history (U History #f))
    (-> String 'progress (U (Listof AsyncSubagentProgressEntry) #f))))
  (define (inspect-subagent id what)
    (define task (find-async-subagent id))
    (and task
         (call-with-semaphore
          (AsyncSubagentTask-lock task)
          (λ ()
            (case what
              [(status) (AsyncSubagentTask-status task)]
              [(history) (append (AsyncSubagentTask-history task) '())]
              [(progress) (reverse (AsyncSubagentTask-progress task))])))))

  (define (async-subagent-progress-json [message : String]) : String
    (define task (current-async-subagent-task))
    (unless task
      (error 'async-subagent-progress-json "no active async subagent task"))
    (define entry (record-async-subagent-progress! task message))
    (ojson->string (progress-entry->jobj entry)))

  (define (async-subagent-launch [id : String] [name : String] [prompt : String]
                                 [progress-tool : Tool]) : String
    (define registry (current-async-subagent-registry))
    (cond
      [(not registry) "Error: call-with-subagent-manager is required"]
      [(find-async-subagent id #:registry registry)
       (format "Error: async subagent id already exists: ~a" id)]
      [else
       (with-handlers
        ([exn:fail:async-subagent-limit?
          (λ ([e : exn:fail:async-subagent-limit])
            (format "Error: ~a" (exn-message e)))])
         (async-subagent-task->json
          (spawn-async-subagent
           id prompt #:name name
           #:tools (append (AsyncSubagentRegistry-original-tools registry)
                           (list progress-tool)))))]))

  (define (find-async-subagent-tasks [task-ids : (Listof String)] [registry : AsyncSubagentRegistry])
    : (U String (Listof AsyncSubagentTask))
    (let loop ([ids : (Listof String) task-ids]
               [tasks : (Listof AsyncSubagentTask) '()])
      (cond
        [(null? ids) (reverse tasks)]
        [else
         (define task (find-async-subagent (car ids) #:registry registry))
         (if task
             (loop (cdr ids) (cons task tasks))
             (unknown-task (car ids)))])))

  (define (wait-for-task-ids [task-ids : (Listof String)] [single? : Boolean]
                             [mode : String] [timeout : Real] [registry : AsyncSubagentRegistry]) : String
    (define wait-mode : WaitMode
      (if (string=? mode "when_any") 'when_any 'when_all))
    (define found (find-async-subagent-tasks task-ids registry))
    (if (string? found)
        found
        (begin
          (await-async-subagents found wait-mode timeout)
          (if single?
              (async-subagent-task->json (car found))
              (ojson->string
               (jobj-build 'mode (symbol->string wait-mode)
                           'tasks (map task->jobj found)))))))

  (define (async-subagent-wait-tool [id : Ordered-JSExpr] [ids : Ordered-JSExpr] [mode : Ordered-JSExpr] [timeout : Ordered-JSExpr]) : String
    (define registry (current-async-subagent-registry))
    (cond
      [(not registry) "Error: call-with-subagent-manager is required"]
      [(and id ids) "Error: provide either id or ids, not both"]
      [(not (or id ids)) "Error: provide either id or ids"]
      [(and id (not (string? id))) "Error: id must be a task id string"]
      [(and ids
            (not (and (list? ids)
                      (pair? ids)
                      (andmap string? ids))))
       "Error: ids must be a non-empty array of task id strings"]
      [(not (and (string? mode) (member mode '("when_all" "when_any"))))
       "Error: mode must be when_all or when_any"]
      [(not (and (real? timeout) (>= timeout 0)))
       "Error: timeout must be a non-negative real number"]
      [(string? id)
       (wait-for-task-ids (list id) #t mode timeout registry)]
      [else
       (wait-for-task-ids (remove-duplicates ids) #f mode timeout registry)]))

  (define (async-subagent-cancel-tool [id : String]) : String
    (define registry (current-async-subagent-registry))
    (if (not registry)
        "Error: call-with-subagent-manager is required"
        (let ([task (find-async-subagent id #:registry registry)])
          (if task
              (begin
                (cancel-async-subagent task)
                (async-subagent-task->json task))
              (unknown-task id)))))

  ;; Cancel remaining tasks and clear the registry on every exit, including
  ;; exceptions and continuation escapes.
  (define #:forall (a)
    (call-with-subagent-manager [thunk : (-> a)]
                                #:hook [hook : AsyncSubagentHook
                                          (λ ([next : (-> MessageContent)]) (next))]
                                #:max-running [max-running : (Option Natural) #f])
    : a
    (define registry
      (AsyncSubagentRegistry (make-hash) (make-semaphore 1) #f hook
                             (current-tools) max-running))
    (dynamic-wind
      (λ () : Void (void))
      (λ () : a
        (parameterize ([current-async-subagent-registry registry])
          (thunk)))
      (λ () : Void (close-async-subagent-registry! registry))))

  (module+ test
    (provide content->string
             utc-iso8601
             register-async-subagent-task!-locked
             finish-async-subagent-task!
             AsyncSubagentTask
             AsyncSubagentTask-status
             AsyncSubagentTask-result
             AsyncSubagentTask-id
             AsyncSubagentTask-progress
             AsyncSubagentTask-history
             AsyncSubagentProgressEntry-time
             AsyncSubagentRegistry-lock
             AsyncSubagentRegistry-tasks
             AsyncSubagentRegistry-original-tools
             current-async-subagent-registry
             spawn-async-subagent
             cancel-async-subagent
             find-async-subagent
             await-async-subagents
             record-async-subagent-progress!
             progress-entry->jobj))

)

(require (submod "." implementation)
         "main.rkt"
         "tools.rkt"
         "private/ordered-json.rkt")

(provide call-with-async-subagents
         inspect-subagent
         (struct-out AsyncSubagentProgressEntry))

(define-tool (subagent_progress [message : string #:desc "progress note to record"])
  #:desc "Record a progress note that the parent agent can query. Subagents must call this tool promptly to report progress and significant findings while running."
  (async-subagent-progress-json message))

(define-tool (async_subagent [id : string #:desc "unique task id"]
                             [name : string #:desc "name of this subagent"]
                             [prompt : string #:desc "initial prompt to the subagent"])
  #:desc "Start a subagent with an empty history in the background using the supplied task id. Use async_subagent_wait with that id (timeout 0 polls) or async_subagent_cancel to cancel it. Async subagents cannot be nested in this manager scope."
  (async-subagent-launch id name prompt subagent_progress))

(define-tool (async_subagent_wait
              [id : string #:desc "single async subagent task id" #:def #f]
              [ids : array #:desc "multiple async subagent task ids; cannot be combined with id"
                   #:items (jobj-build 'type "string") #:def #f]
              [mode : string #:desc "wait until all tasks finish (when_all) or any task finishes (when_any)"
                    #:enum '("when_all" "when_any") #:def "when_all"]
              [timeout : number #:desc "maximum seconds to wait; default 60. timeout 0 polls and never cancels tasks" #:def 60])
  #:desc "Wait for one task using id, or multiple tasks using ids. with id the result is one task object; with ids it is an object containing mode and a tasks array in input order. when_all waits for every task to reach a terminal state; when_any returns as soon as any task reaches a terminal state. A timeout never cancels tasks."
  (async-subagent-wait-tool id ids mode timeout))

(define-tool (async_subagent_cancel [id : string #:desc "async subagent task id"])
  #:desc "Cancel a running async subagent and release its custodian and subprocesses."
  (async-subagent-cancel-tool id))

(define (call-with-async-subagents thunk
                                   #:hook [hook (λ (next) (next))]
                                   #:max-running [max-running #f])
  ;; Capture original tools before adding management tools to this scope.
  (call-with-subagent-manager
   (λ ()
     (parameterize ([current-tools
                     (append (current-tools)
                             (list async_subagent async_subagent_wait
                                   async_subagent_cancel))])
       (thunk)))
   #:hook hook
   #:max-running max-running))

(module+ test
  (require (submod ".." implementation test)
           rackunit racket/string)

  (define (install-fake-chat! [gate #f] [started #f] [seen-history #f])
    (current-history '())
    (current-tools '())
    (current-streaming (λ () (λ (s type) (void))))
    (current-interactive-chatter
     (λ (i s o)
       (when seen-history (set-box! seen-history (current-history)))
       (when started (semaphore-post started))
       (when gate (semaphore-wait gate))
       (define resp (make-assistant "async-done"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp)))

  (define (spawn-test-subagent id prompt)
    (async-subagent-launch id "test" prompt subagent_progress)
    (find-async-subagent id))

  (define (register-manual-task! registry id)
    (define task
      (AsyncSubagentTask id "manual" ""
                           (λ (next) (next))
                           (current-custodian) #f (make-semaphore 1)
                           'running #f #f (make-semaphore 0) '() 1 '()))
    (register-async-subagent-task!-locked registry task)
    task)

  (define (start-multi-wait ids mode result done)
    (thread
     (λ ()
       (set-box! result
                 ((Tool-callback async_subagent_wait)
                  (ojson->string
                   (jobj-build 'ids ids 'mode mode 'timeout 2))))
       (semaphore-post done))))

  (test-case "call-with-subagent-manager finishes without changing parent history"
    (install-fake-chat!)
    (current-history (list (make-user "parent")))
    (define parent (current-history))
    (call-with-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (check-equal? (content->string (AsyncSubagentTask-result task)) "async-done")
       (check-equal? (current-history) parent))))

  (test-case "launch is non-blocking and starts with empty history"
    (define gate (make-semaphore 0))
    (define started (make-semaphore 0))
    (define seen-history (box #f))
    (install-fake-chat! gate started seen-history)
    (current-history (list (make-user "parent")))
    (define parent (current-history))
    (call-with-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (semaphore-wait started)
       (check-eq? (AsyncSubagentTask-status task) 'running)
       (check-equal? (current-history) parent)
       (semaphore-post gate)
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (check-equal? (unbox seen-history) '()))))

  (test-case "call-with-async-subagents installs tools and preserves original tools"
    (install-fake-chat!)
    (current-tools (list shell_exec))
    (call-with-async-subagents
     (λ ()
       (check-equal? (map Tool-name (current-tools))
                     (list "shell_exec" "async_subagent" "async_subagent_wait"
                           "async_subagent_cancel"))
       (define registry (current-async-subagent-registry))
       (check-equal? (AsyncSubagentRegistry-original-tools registry)
                     (list shell_exec))
       (define launched
         ((Tool-callback async_subagent)
          "{\"id\":\"test-task\",\"name\":\"test\",\"prompt\":\"hello\"}"))
       (define id (jobj-ref (string->ojson launched) 'id))
       (check-equal? id "test-task")
       (define task (find-async-subagent id))
       (check-not-false task)
       (define waited
         ((Tool-callback async_subagent_wait)
          (ojson->string (jobj-build 'id id 'timeout 2))))
       (check-true (string-contains? waited "\"status\":\"succeeded\""))
       (check-equal?
        ((Tool-callback async_subagent)
         "{\"name\":\"test\",\"prompt\":\"hello\"}")
        "missing arguments: id")
       (check-equal?
        ((Tool-callback async_subagent)
         "{\"id\":\"test-task\",\"name\":\"test\",\"prompt\":\"hello\"}")
        "Error: async subagent id already exists: test-task"))))

  (test-case "hook customizes the complete worker behavior"
    (install-fake-chat!)
    (define seen-history (box #f))
    (define seen-tools (box '()))
    (call-with-async-subagents
     #:hook
     (λ (next)
       (parameterize
        ([current-interactive-chatter
          (λ (i s o)
            (set-box! seen-tools (map Tool-name (current-tools)))
            (define resp (make-assistant "customized"))
            (current-history
             (append (current-history) (list (User-msg i) resp)))
            (set-box! seen-history (current-history))
            resp)]
         [current-tools (list shell_exec)])
        (next)))
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (check-equal? (content->string (AsyncSubagentTask-result task))
                     "customized")
       (check-equal? (length (unbox seen-history)) 2)
       (check-equal? (unbox seen-tools) '("shell_exec")))))

  (test-case "subagent management tools are hidden only from the child"
    (install-fake-chat!)
    (current-tools (list shell_exec))
    (define parent-tools (current-tools))
    (define seen (box '()))
    (define seen-registry (box 'unset))
    (current-interactive-chatter
     (λ (i s o)
       (set-box! seen (map Tool-name (current-tools)))
       (set-box! seen-registry (current-async-subagent-registry))
       (define resp (make-assistant "async-done"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (call-with-subagent-manager
     (λ ()
       (parameterize ([current-tools
                       (list async_subagent async_subagent_wait
                             async_subagent_cancel shell_exec)])
         (define task (spawn-test-subagent "test-task" "hello"))
         (await-async-subagents (list task) 'when_all 2)
         (check-eq? (AsyncSubagentTask-status task) 'succeeded))))
    (check-equal? (unbox seen) '("shell_exec" "subagent_progress"))
    (check-false (unbox seen-registry))
    (check-equal? (current-tools) parent-tools))

  (test-case "registry retains original tools for later spawns"
    (install-fake-chat!)
    (current-tools (list shell_exec))
    (define parent-tools (current-tools))
    (define seen (box '()))
    (current-interactive-chatter
     (λ (i s o)
       (set-box! seen (map Tool-name (current-tools)))
       (define resp (make-assistant "async-done"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (call-with-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (check-equal? (AsyncSubagentRegistry-original-tools registry) parent-tools)
       (parameterize ([current-tools '()])
         (define task (spawn-test-subagent "test-task" "hello"))
         (await-async-subagents (list task) 'when_all 2))))
    (check-equal? (unbox seen) '("shell_exec" "subagent_progress"))
    (check-equal? (current-tools) parent-tools))

  (test-case "progress entries are recorded and queryable by the parent"
    (define gate (make-semaphore 0))
    (define progressed (make-semaphore 0))
    (install-fake-chat!)
    (current-interactive-chatter
     (λ (i s o)
       (for ([message '("step 1" "step 2")])
         ((Tool-callback subagent_progress)
          (ojson->string (jobj-build 'message message))))
       (semaphore-post progressed)
       (semaphore-wait gate)
       (define resp (make-assistant "async-done"))
       (current-history (append (current-history) (list (User-msg i) resp)))
       resp))
    (call-with-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (check-not-false (sync/timeout 2 progressed))
       (define queried
         ((Tool-callback async_subagent_wait)
          (ojson->string
           (jobj-build 'id (AsyncSubagentTask-id task) 'timeout 0))))
       (define queried-json (string->ojson queried))
       (define progress (jobj-ref queried-json 'progress))
       (check-equal? (jobj-ref queried-json 'status) "running")
       (check-equal? (length progress) 2)
       (check-equal? (jobj-ref (car progress) 'seq) 1)
       (check-equal? (jobj-ref (car progress) 'text) "step 1")
       (check-equal? (jobj-ref (cadr progress) 'seq) 2)
       (check-equal? (jobj-ref (cadr progress) 'text) "step 2")
       (semaphore-post gate)
       (await-async-subagents (list task) 'when_all 2)
       (void))))

  (test-case "async_subagent_wait supports when_all for multiple tasks"
    (call-with-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (define second (register-manual-task! registry "second"))
       (define result (box #f))
       (define done (make-semaphore 0))
       (define waiter
         (start-multi-wait
          (list (AsyncSubagentTask-id first) (AsyncSubagentTask-id second))
          "when_all" result done))
       (finish-async-subagent-task! first 'succeeded "first" #f)
       (check-false (sync/timeout 0.05 done))
       (check-eq? (AsyncSubagentTask-status second) 'running)
       (finish-async-subagent-task! second 'succeeded "second" #f)
       (check-not-false (sync/timeout 1 done))
       (thread-wait waiter)
       (define waited (string->ojson (unbox result)))
       (check-equal? (jobj-ref waited 'mode) "when_all")
       (define tasks (jobj-ref waited 'tasks))
       (check-equal?
        (map (λ (task) (jobj-ref task 'id)) tasks)
        (list (AsyncSubagentTask-id first) (AsyncSubagentTask-id second)))
       (check-equal?
        (map (λ (task) (jobj-ref task 'status)) tasks)
        '("succeeded" "succeeded")))))

  (test-case "async_subagent_wait supports when_any for multiple tasks"
    (call-with-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (define second (register-manual-task! registry "second"))
       (define result (box #f))
       (define done (make-semaphore 0))
       (define waiter
         (start-multi-wait
          (list (AsyncSubagentTask-id first) (AsyncSubagentTask-id second))
          "when_any" result done))
       (finish-async-subagent-task! second 'failed #f "boom")
       (check-not-false (sync/timeout 1 done))
       (thread-wait waiter)
       (check-eq? (AsyncSubagentTask-status first) 'running)
       (define waited (string->ojson (unbox result)))
       (check-equal? (jobj-ref waited 'mode) "when_any")
       (define tasks (jobj-ref waited 'tasks))
       (check-equal?
        (map (λ (task) (jobj-ref task 'status)) tasks)
        '("running" "failed"))
       (finish-async-subagent-task! first 'succeeded "first" #f)
       (void))))

  (test-case "multi-task wait timeout returns snapshots without cancellation"
    (call-with-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (define second (register-manual-task! registry "second"))
       (define started (current-inexact-milliseconds))
       (define raw
         ((Tool-callback async_subagent_wait)
          (ojson->string
           (jobj-build
            'ids (list (AsyncSubagentTask-id first)
                       (AsyncSubagentTask-id second))
            'mode "when_all" 'timeout 0.05))))
       (define elapsed (- (current-inexact-milliseconds) started))
       (check-true (< elapsed 1000))
       (define waited (string->ojson raw))
       (check-equal?
        (map (λ (task) (jobj-ref task 'status)) (jobj-ref waited 'tasks))
        '("running" "running"))
       (check-eq? (AsyncSubagentTask-status first) 'running)
       (check-eq? (AsyncSubagentTask-status second) 'running)
       (finish-async-subagent-task! first 'succeeded "first" #f)
       (finish-async-subagent-task! second 'succeeded "second" #f)
       (void))))

  (test-case "multi-task wait validates its arguments"
    (call-with-subagent-manager
     (λ ()
       (define (wait-error value)
         ((Tool-callback async_subagent_wait) (ojson->string value)))
       (check-equal? (wait-error (jobj-build))
                     "Error: provide either id or ids")
       (check-equal?
        (wait-error (jobj-build 'id "one" 'ids (list "two")))
        "Error: provide either id or ids, not both")
       (check-equal? (wait-error (jobj-build 'ids '()))
                     "Error: ids must be a non-empty array of task id strings")
       (check-equal?
        (wait-error (jobj-build 'ids (list "missing") 'mode "sometimes"))
        "Error: mode must be when_all or when_any")
       (check-equal?
        (wait-error (jobj-build 'ids (list "missing") 'timeout 0))
        "Error: unknown async subagent id: missing"))))

  (test-case "progress timestamps use UTC ISO 8601"
    (check-equal? (utc-iso8601 0) "1970-01-01T00:00:00Z")
    (define task
      (AsyncSubagentTask "timed" #f #f #f (current-custodian) #f
                           (make-semaphore 1)
                           'running #f #f (make-semaphore 0) '() 1 '()))
    (record-async-subagent-progress! task "timed step")
    (define entry (car (AsyncSubagentTask-progress task)))
    (define time (jobj-ref (progress-entry->jobj entry) 'time))
    (check-equal? time (AsyncSubagentProgressEntry-time entry))
    (check-true
     (regexp-match?
      #px"^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$"
      time)))

  (test-case "inspect-subagent returns raw values selected by argument"
    (install-fake-chat!)
    (call-with-subagent-manager
     (λ ()
       (spawn-test-subagent "inspect-task" "hello")
       (define task (find-async-subagent "inspect-task"))
       (record-async-subagent-progress! task "working")
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (inspect-subagent "inspect-task" 'status) 'succeeded)
       (define history (inspect-subagent "inspect-task" 'history))
       (check-equal? (length history) 2)
       (check-equal? (Msg-role (car history)) "user")
       (check-equal? (Msg-role (cadr history)) "assistant")
       (define progress (inspect-subagent "inspect-task" 'progress))
       (check-equal? (length progress) 1)
       (check-equal? (AsyncSubagentProgressEntry-text (car progress)) "working")
       (check-false (inspect-subagent "missing" 'status)))))

  (test-case "max-running rejects excess tasks and releases finished slots"
    (install-fake-chat!)
    (call-with-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (define blocked
         (async-subagent-launch "second" "test" "hello" subagent_progress))
       (check-true (string-contains? blocked "running limit"))
       (check-false (find-async-subagent "second"))
       (finish-async-subagent-task! first 'succeeded "first" #f)
       (define second (spawn-test-subagent "second" "hello"))
       (await-async-subagents (list second) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status second) 'succeeded))
     #:max-running 1)
    (call-with-async-subagents
     (λ ()
       (check-true
        (string-contains?
         (async-subagent-launch "zero" "test" "hello" subagent_progress)
         "running limit")))
     #:max-running 0))

  (test-case "scope exit cancels tasks and clears the registry"
    (define gate (make-semaphore 0))
    (define started (make-semaphore 0))
    (install-fake-chat! gate started)
    (define registry #f)
    (define task #f)
    (call-with-subagent-manager
     (λ ()
       (set! registry (current-async-subagent-registry))
       (set! task (spawn-test-subagent "test-task" "hello"))
       (semaphore-wait started)))
    (check-eq? (AsyncSubagentTask-status task) 'cancelled)
    (check-true
     (call-with-semaphore
      (AsyncSubagentRegistry-lock registry)
      (λ () (hash-empty? (AsyncSubagentRegistry-tasks registry))))))
  (test-case "cancel preserves the interrupted chat history"
    (define gate (make-semaphore 0))
    (define started (make-semaphore 0))
    (define aborted (box #f))
    (current-tools '())
    (current-interactive-chatter
     (make-interactive-chat
      (λ (i s o)
        (s "partial" 'content)
        (semaphore-post started)
        (call/interrupt
         (λ () (semaphore-wait gate))
         (λ ()
           (set-box! aborted #t)
           (last-interrupted-msg (make-assistant "partial"))))
        (make-assistant "partial"))))
    (call-with-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "cancel-task" "hello"))
       (semaphore-wait started)
       (cancel-async-subagent task)
       (check-eq? (AsyncSubagentTask-status task) 'cancelled)
       (check-true (unbox aborted))
       (define history (AsyncSubagentTask-history task))
       (check-equal? (length history) 2)
       (check-equal? (Msg-content (cadr history)) "partial"))))

  )
