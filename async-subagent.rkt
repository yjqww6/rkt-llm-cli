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
           async-subagent-prompt-tool
           async-subagent-current-logger
           inspect-subagent
           (struct-out AsyncSubagentProgressEntry))

  (define-type AsyncSubagentStatus (U 'running 'succeeded 'failed 'cancelled))
  (define-type WaitMode (U 'when_all 'when_any 'progress))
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
     [progress-event : Semaphore]
     [progress : (Listof AsyncSubagentProgressEntry)]
     [progress-next : Integer]
     [history : History]
     [restart : Boolean]
     [logger : Logger])
    #:mutable #:transparent)

  (struct AsyncSubagentRegistry
    ([tasks : (HashTable String AsyncSubagentTask)]
     [lock : Semaphore]
     [closed? : Boolean]
     [hook : AsyncSubagentHook]
     [original-tools : (Listof Tool)]
     [max-running : (Option Natural)]
     [logger : Logger]
     [lifecycle-lock : Semaphore])
    #:mutable #:transparent)

  (define (set-async-subagent-restart! [task : AsyncSubagentTask] [value : Boolean]) : Void
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ () (set-AsyncSubagentTask-restart! task value))))

  (define (async-subagent-restart-requested? [task : AsyncSubagentTask]) : Boolean
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ () (AsyncSubagentTask-restart task))))

  (define current-async-subagent-registry
    (make-parameter (ann #f (Option AsyncSubagentRegistry))))

  (define current-async-subagent-task
    (make-parameter (ann #f (Option AsyncSubagentTask))))

  (define (async-subagent-current-logger) : (Option Logger)
    (define registry (current-async-subagent-registry))
    (and registry (AsyncSubagentRegistry-logger registry)))

  (define (utc-iso8601 [timestamp : Real]) : String
    (parameterize ([date-display-format 'iso-8601])
      (string-append
       (date->string (seconds->date timestamp #t) #t)
       "Z")))

  (define (record-async-subagent-progress! [task : AsyncSubagentTask] [text : String])
    (define entry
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
    (define logger (AsyncSubagentTask-logger task))
    (semaphore-post (AsyncSubagentTask-progress-event task))
    (log-message logger 'info
                 (format "[~a] ~a"
                         (AsyncSubagentTask-id task) text)
                 (current-continuation-marks))
    entry)

  (define (snapshot-async-subagent-history! [task : AsyncSubagentTask] [history : History]) : Void
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       (set-AsyncSubagentTask-history! task (append history '()))))
    (void))

  (define (find-async-subagent [id : String] #:registry [registry : (Option AsyncSubagentRegistry) (current-async-subagent-registry)])
    (and registry
        (call-with-semaphore
         (AsyncSubagentRegistry-lock registry)
         (λ () (hash-ref (AsyncSubagentRegistry-tasks registry) id #f)))))

  ;; Lock order: registry -> task.
  (define (running-async-subagent-count-locked [registry : AsyncSubagentRegistry]
                                               [excluded : (Option AsyncSubagentTask) #f]) : Natural
    (for/fold ([count : Natural 0])
              ([task (in-list (hash-values (AsyncSubagentRegistry-tasks registry)))])
      (if (and (not (and excluded (eq? task excluded)))
               (call-with-semaphore
                (AsyncSubagentTask-lock task)
                (λ () (eq? (AsyncSubagentTask-status task) 'running))))
          (add1 count)
          count)))

  (define (check-async-subagent-capacity! [registry : AsyncSubagentRegistry]
                                          [excluded : (Option AsyncSubagentTask) #f]) : Void
    (define max-running (AsyncSubagentRegistry-max-running registry))
    (when (and max-running
               (>= (running-async-subagent-count-locked registry excluded) max-running))
      (error (format "maximum number of running async subagents reached (running limit: ~a)"
                     max-running))))

  (define (finish-async-subagent-task! [task : AsyncSubagentTask] [status : AsyncSubagentStatus] [result : AsyncSubagentResult] [error : (Option String)])
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ ()
       ;; First terminal state wins.
       (when (eq? (AsyncSubagentTask-status task) 'running)
         (set-AsyncSubagentTask-status! task status)
         (set-AsyncSubagentTask-result! task result)
         (set-AsyncSubagentTask-error! task error)
         (semaphore-post (AsyncSubagentTask-done task)))))
    task)

  (define (remaining-wait-seconds [deadline : Real]) : Nonnegative-Real
    (define remaining (/ (- deadline (current-inexact-milliseconds)) 1000))
    (if (<= remaining 0) 0 remaining))

  (define (async-subagent-task-status [task : AsyncSubagentTask]) : AsyncSubagentStatus
    (call-with-semaphore
     (AsyncSubagentTask-lock task)
     (λ () (AsyncSubagentTask-status task))))

  (define (drain-async-subagent-progress! [task : AsyncSubagentTask]) : Void
    (let loop ()
      (when (semaphore-try-wait? (AsyncSubagentTask-progress-event task))
        (loop))))

  (define (await-async-subagents [tasks : (Listof AsyncSubagentTask)] [mode : WaitMode] [timeout : (Option Real)])
    (define deadline
      (and timeout
           (+ (current-inexact-milliseconds) (* timeout 1000))))
    (if (null? tasks)
        (void)
        (if (eq? mode 'progress)
            (let ([events
                   (map (λ ([task : AsyncSubagentTask])
                          (AsyncSubagentTask-progress-event task))
                        tasks)])
              ;; Drain all queued progress notifications before returning.
              (if deadline
                  (apply sync/timeout (remaining-wait-seconds deadline) events)
                  (apply sync/timeout #f events))
              (for ([task (in-list tasks)])
                (drain-async-subagent-progress! task)))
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
                        (and (sync/timeout #f event) #t)))))))
    tasks)

  (define (shutdown-async-subagent-custodian! [cust : Custodian]) : Void
    (with-handlers ([exn:fail? void])
      (custodian-shutdown-all cust)))

  (define (raise-async-subagent-cancel! [task : AsyncSubagentTask]) : Void
    (when (eq? (async-subagent-task-status task) 'cancelled)
      (break-thread (current-thread))))

  (define (cancel-async-subagent-unlocked [task : AsyncSubagentTask])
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
      (when (and th (thread-running? th) (not (eq? th (current-thread))))
        (with-handlers ([exn:fail? void])
          (break-thread th))
        (unless (sync/timeout 0.5 th)
          (with-handlers ([exn:fail? void])
            (break-thread th))))
      (shutdown-async-subagent-custodian! (AsyncSubagentTask-cust task))
      (semaphore-post (AsyncSubagentTask-done task)))
    task)

  (define (cancel-async-subagent [task : AsyncSubagentTask]
                                 [registry : AsyncSubagentRegistry])
    (call-with-semaphore
     (AsyncSubagentRegistry-lifecycle-lock registry)
     (λ () (cancel-async-subagent-unlocked task))))

  (define (stop-async-subagent-run-for-prompt! [task : AsyncSubagentTask]) : Boolean
    (define th (AsyncSubagentTask-thread task))
    (define cust (AsyncSubagentTask-cust task))
    (if (and th (thread-running? th) (not (eq? th (current-thread))))
        (begin
          (with-handlers ([exn:fail? void])
            (break-thread th))
          (unless (sync/timeout 0.1 th)
            (shutdown-async-subagent-custodian! cust)
            (sync/timeout 1 th))
          (not (thread-running? th)))
        #t))

  (define (restart-async-subagent-task! [task : AsyncSubagentTask] [prompt : String]
                                        [registry : AsyncSubagentRegistry])
    (define saved-history
      (call-with-semaphore
       (AsyncSubagentTask-lock task)
       (λ () (append (AsyncSubagentTask-history task) '()))))
    (call-with-semaphore
     (AsyncSubagentRegistry-lock registry)
     (λ ()
       (when (AsyncSubagentRegistry-closed? registry)
         (error 'async-subagent-prompt "async subagent manager is closed"))
       (check-async-subagent-capacity! registry task)
       (define cust (make-custodian))
       (with-handlers
        ([exn?
          (λ ([e : exn])
            (finish-async-subagent-task! task 'failed #f (exn-message e))
            (shutdown-async-subagent-custodian! cust)
            (raise e))])
        (call-with-semaphore
         (AsyncSubagentTask-lock task)
         (λ ()
           (set-AsyncSubagentTask-prompt! task prompt)
           (set-AsyncSubagentTask-status! task 'running)
           (set-AsyncSubagentTask-result! task #f)
           (set-AsyncSubagentTask-error! task #f)
           (set-AsyncSubagentTask-cust! task cust)
           (set-AsyncSubagentTask-done! task (make-semaphore 0))))
        (start-async-subagent-task! task registry saved-history))))
    task)

  (define (prompt-async-subagent [task : AsyncSubagentTask] [prompt : String]
                                 [registry : AsyncSubagentRegistry])
    (call-with-semaphore
     (AsyncSubagentRegistry-lifecycle-lock registry)
     (λ ()
       (define status (async-subagent-task-status task))
       (unless (memq status '(running succeeded))
         (error 'async-subagent-prompt
                (format "cannot prompt a ~a async subagent" status)))
       (when (eq? status 'running)
         (set-async-subagent-restart! task #t)
         (define stopped?
           (with-handlers
            ([exn?
              (λ ([e : exn])
                (set-async-subagent-restart! task #f)
                (raise e))])
            (stop-async-subagent-run-for-prompt! task)))
         (set-async-subagent-restart! task #f)
         (unless stopped?
           (cancel-async-subagent-unlocked task)
           (error 'async-subagent-prompt "could not interrupt the running subagent")))
       (restart-async-subagent-task! task prompt registry))))

  (define (close-async-subagent-registry! [registry : AsyncSubagentRegistry])
    (call-with-semaphore
     (AsyncSubagentRegistry-lifecycle-lock registry)
     (λ ()
       (define tasks
         (call-with-semaphore
          (AsyncSubagentRegistry-lock registry)
          (λ ()
            (set-AsyncSubagentRegistry-closed?! registry #t)
            (hash-values (AsyncSubagentRegistry-tasks registry)))))
       (for ([task (in-list tasks)])
         (cancel-async-subagent-unlocked task))
       (call-with-semaphore
        (AsyncSubagentRegistry-lock registry)
        (λ () (hash-clear! (AsyncSubagentRegistry-tasks registry)))))))

  (define (run-async-subagent-task [task : AsyncSubagentTask] [tools : (Listof Tool)]
                                   [cust : Custodian])
    (define (run!)
      (define prompt
        (make-user
         (list "You are the subagent, prompt:\n"
               (AsyncSubagentTask-prompt task)
               "\n\nThe subagent must call subagent_progress promptly throughout execution to report progress and significant findings")))
      (define chatter (current-interactive-chatter))
      (current-interactive-chatter
       (λ ([i : Interactive] [s : Streaming] [o : Options]) : Msg
         (raise-async-subagent-cancel! task)
         (define response (chatter i s o))
         (snapshot-async-subagent-history! task (current-history))
         (raise-async-subagent-cancel! task)
         response))
      (current-history (append (current-history) (list prompt)))
      (chat (Continue))
      (execute-loop)
      (snapshot-async-subagent-history! task (current-history))
      (Msg-content (last (current-history))))
    (define outcome
      (with-handlers
       ([exn?
         (λ ([e : exn])
           (snapshot-async-subagent-history! task (current-history))
           (if (exn:break? e)
               (list 'cancelled #f "interrupted")
               (list 'failed #f (exn-message e))))])
       (define response
         (parameterize ([current-tools tools])
           ((AsyncSubagentTask-hook task) run!)))
       (list 'succeeded response #f)))
    (match outcome
      [(list status result error)
       ;; Don't publish the replaced run's result.
       (unless (async-subagent-restart-requested? task)
         (finish-async-subagent-task! task status result error))])
    (shutdown-async-subagent-custodian! cust))

  (: start-async-subagent-task! (-> AsyncSubagentTask AsyncSubagentRegistry History Void))
  (define (start-async-subagent-task! task registry history)
    (define tools (AsyncSubagentRegistry-original-tools registry))
    (define output (open-output-nowhere))
    (define cust (AsyncSubagentTask-cust task))
    (parameterize
     ([current-custodian cust]
      [current-history (append history '())]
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
           (λ () (run-async-subagent-task task tools cust))
           break-prompt-tag
           (λ ([cc : (-> Nothing)]) (cc))))))
     (set-AsyncSubagentTask-thread! task th)))

  (define (spawn-async-subagent [id : String] [prompt : String]
                                [registry : AsyncSubagentRegistry]
                                #:name [name : String "subagent"])
    (define hook (AsyncSubagentRegistry-hook registry))
    (define lock (AsyncSubagentRegistry-lock registry))
    (call-with-semaphore
     lock
     (λ ()
       (when (AsyncSubagentRegistry-closed? registry)
         (error 'spawn-async-subagent "async subagent manager is closed"))
       (when (hash-has-key? (AsyncSubagentRegistry-tasks registry) id)
         (error (format "async subagent id already exists: ~a" id)))
       (check-async-subagent-capacity! registry)
       (define cust (make-custodian))
       (define task
         (AsyncSubagentTask
          id name prompt hook cust #f
          (make-semaphore 1) 'running #f #f (make-semaphore 0) (make-semaphore 0) '() 1 '() #f (AsyncSubagentRegistry-logger registry)))
       (hash-set! (AsyncSubagentRegistry-tasks registry)
                  (AsyncSubagentTask-id task) task)
       (with-handlers
        ([exn?
          (λ ([e : exn])
            (finish-async-subagent-task! task 'failed #f (exn-message e))
            (shutdown-async-subagent-custodian! cust)
            (raise e))])
        (start-async-subagent-task! task registry '()))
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

  (define (async-subagent-launch [id : String] [name : String] [prompt : String]) : String
    (define registry (current-async-subagent-registry))
    (if (not registry)
        "Error: call-with-subagent-manager is required"
        (with-handlers
         ([exn:fail?
           (λ ([e : exn:fail]) (format "Error: ~a" (exn-message e)))])
         (async-subagent-task->json
          (spawn-async-subagent id prompt registry #:name name)))))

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
      (cond
        [(string=? mode "when_any") 'when_any]
        [(string=? mode "progress") 'progress]
        [else 'when_all]))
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
      [(not (and (string? mode) (member mode '("when_all" "when_any" "progress"))))
       "Error: mode must be when_all, when_any, or progress"]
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
                (cancel-async-subagent task registry)
                (async-subagent-task->json task))
              (unknown-task id)))))

  (define (async-subagent-prompt-tool [id : Ordered-JSExpr] [prompt : Ordered-JSExpr]) : String
    (define registry (current-async-subagent-registry))
    (cond
      [(not registry) "Error: call-with-subagent-manager is required"]
      [(not (string? id)) "Error: id must be a task id string"]
      [(not (string? prompt)) "Error: prompt must be a string"]
      [else
       (let ([task (find-async-subagent id #:registry registry)])
         (if task
             (with-handlers
              ([exn:fail?
                (λ ([e : exn:fail]) (format "Error: ~a" (exn-message e)))])
              (prompt-async-subagent task prompt registry)
              "Done")
             (unknown-task id)))]))

  (define #:forall (a)
    (call-with-subagent-manager [thunk : (-> a)]
                                #:hook [hook : AsyncSubagentHook
                                          (λ ([next : (-> MessageContent)]) (next))]
                                #:max-running [max-running : (Option Natural) #f]
                                #:progress-tool [progress-tool : Tool])
    : a
    (define registry
      (AsyncSubagentRegistry (make-hash) (make-semaphore 1) #f hook
                             (append (current-tools) (list progress-tool)) max-running
                             (make-logger 'async-subagent)
                             (make-semaphore 1)))
    (dynamic-wind
      (λ () : Void (void))
      (λ () : a
        (parameterize ([current-async-subagent-registry registry])
          (thunk)))
      (λ () : Void (close-async-subagent-registry! registry))))

  (module+ test
    (provide content->string
             utc-iso8601
             finish-async-subagent-task!
             AsyncSubagentTask
             AsyncSubagentTask-status
             AsyncSubagentTask-result
             AsyncSubagentTask-id
             AsyncSubagentTask-progress
             AsyncSubagentTask-progress-event
             AsyncSubagentTask-history
             AsyncSubagentProgressEntry-time
             AsyncSubagentRegistry-lock
             AsyncSubagentRegistry-tasks
             AsyncSubagentRegistry-original-tools
             current-async-subagent-registry
             cancel-async-subagent
             find-async-subagent
             await-async-subagents
             record-async-subagent-progress!
             progress-entry->jobj))

)

(require (submod "." implementation)
         "main.rkt"
         "tools.rkt"
         "private/ordered-json.rkt"
         racket/logging)

(provide call-with-async-subagents
         inspect-subagent
         (struct-out AsyncSubagentProgressEntry))

(define-tool (subagent_progress [message : string #:desc "progress note to record"])
  #:desc "Record a progress note that the parent agent can query. Subagents must call this tool promptly to report progress and significant findings while running."
  (async-subagent-progress-json message))

(define-tool (async_subagent [id : string #:desc "unique task id"]
                             [name : string #:desc "name of this subagent"]
                             [prompt : string #:desc "initial prompt to the subagent"])
  #:desc "Start a subagent with an empty history in the background using the supplied task id. The parent agent must specify clear work boundaries, termination conditions (when to stop or finish), expected deliverables, and constraints in the prompt. Use async_subagent_wait with that id (timeout 0 polls), async_subagent_prompt to send another prompt, or async_subagent_cancel to cancel it. Async subagents cannot be nested in this manager scope."
  (async-subagent-launch id name prompt))

(define (async-subagent-tool-for-limit max-running)
  (if max-running
      (let* ([desc (Tool-desc async_subagent)]
             [function-desc (jobj-ref desc 'function)]
             [description
              (string-append
               (jobj-ref function-desc 'description)
               (format " Max concurrent subagents: ~a." max-running))])
        (struct-copy Tool async_subagent
          [desc (jobj-set desc 'function
                          (jobj-set function-desc 'description description))]))
      async_subagent))

(define-tool (async_subagent_wait
              [id : string #:desc "single async subagent task id" #:def #f]
              [ids : array #:desc "multiple async subagent task ids; cannot be combined with id"
                   #:items (jobj-build 'type "string") #:def #f]
              [mode : string #:desc "any task finishes (when_any), or any task reports progress (progress)"
                    #:enum '(#;"when_all" "when_any" "progress") #:def "when_any"]
              [timeout : number #:desc "maximum seconds to wait; default 60. timeout 0 polls and never cancels tasks" #:def 60])
  #:desc "Wait for one task using id, or multiple tasks using ids. with id the result is one task object; with ids it is an object containing mode and a tasks array in input order. when_any returns as soon as any task reaches a terminal state; progress returns as soon as any task reports progress. A timeout never cancels tasks. Progress notes are printed to the console while waiting."
  (define output (current-output-port))
  (define logger (async-subagent-current-logger))
  (if logger
      (with-intercepted-logging
       (λ (event)
         (displayln (vector-ref event 1) output)
         (flush-output output))
       (λ () (async-subagent-wait-tool id ids mode timeout))
       'info
       #:logger logger)
      (async-subagent-wait-tool id ids mode timeout)))

(define-tool (async_subagent_cancel [id : string #:desc "async subagent task id"])
  #:desc "Cancel a running async subagent and release its custodian and subprocesses."
  (async-subagent-cancel-tool id))

(define-tool (async_subagent_prompt
              [id : string #:desc "async subagent task id"]
              [prompt : string #:desc "new user prompt for the subagent"])
  #:desc "Send a prompt to an async subagent. If it is running, interrupt its current operation and restart it with this prompt and the saved history; if it succeeded, start it again. Failed and cancelled tasks cannot be prompted. Returns Done."
  (async-subagent-prompt-tool id prompt))

(define (call-with-async-subagents thunk
                                   #:hook [hook (λ (next) (next))]
                                   #:max-running [max-running #f])
  (call-with-subagent-manager
   (λ ()
     (parameterize ([current-tools
                     (append (current-tools)
                             (list (async-subagent-tool-for-limit max-running)
                                   async_subagent_wait async_subagent_cancel
                                   async_subagent_prompt))])
       (thunk)))
   #:hook hook
   #:max-running max-running
   #:progress-tool subagent_progress))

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
       (append-test-response i resp)
       resp)))

  (define (append-test-response i resp)
    (current-history
     (append (current-history)
             (append (if (User? i) (list (User-msg i)) '())
                     (list resp)))))

  (define (test-prompt-text i)
    (if (User? i)
        (content->string (Msg-content (User-msg i)))
        (content->string (Msg-content (car (reverse (current-history)))))))

  (define (spawn-test-subagent id prompt)
    (async-subagent-launch id "test" prompt)
    (find-async-subagent id))

  (define (register-manual-task! registry id)
    (define task
      (AsyncSubagentTask id "manual" ""
                           (λ (next) (next))
                           (current-custodian) #f (make-semaphore 1)
                           'running #f #f (make-semaphore 0) (make-semaphore 0) '() 1 '() #f (make-logger 'async-subagent-test)))
    (hash-set! (AsyncSubagentRegistry-tasks registry)
               (AsyncSubagentTask-id task) task)
    task)

  (define (start-multi-wait ids mode result done)
    (thread
     (λ ()
       (set-box! result
                 ((Tool-callback async_subagent_wait)
                  (ojson->string
                   (jobj-build 'ids ids 'mode mode 'timeout 2))))
       (semaphore-post done))))

  (define (call-with-test-subagent-manager thunk
                                          #:hook [hook (λ (next) (next))]
                                          #:max-running [max-running #f])
    (call-with-subagent-manager thunk
                                #:hook hook
                                #:max-running max-running
                                #:progress-tool subagent_progress))

  (test-case "call-with-subagent-manager finishes without changing parent history"
    (install-fake-chat!)
    (current-history (list (make-user "parent")))
    (define parent (current-history))
    (call-with-test-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (check-equal? (content->string (AsyncSubagentTask-result task)) "async-done")
       (check-equal? (current-history) parent))))

  (test-case "launch is non-blocking and preserves parent history"
    (define gate (make-semaphore 0))
    (define started (make-semaphore 0))
    (define seen-history (box #f))
    (install-fake-chat! gate started seen-history)
    (current-history (list (make-user "parent")))
    (define parent (current-history))
    (call-with-test-subagent-manager
     (λ ()
       (define task (spawn-test-subagent "test-task" "hello"))
       (semaphore-wait started)
       (check-eq? (AsyncSubagentTask-status task) 'running)
       (check-equal? (current-history) parent)
       (semaphore-post gate)
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (define seen (unbox seen-history))
       (check-equal? (length seen) 1)
       (check-true (string-contains? (content->string (Msg-content (car seen))) "hello")))))

  (test-case "call-with-async-subagents installs tools and preserves original tools"
    (install-fake-chat!)
    (current-tools (list shell_exec))
    (call-with-async-subagents
     (λ ()
       (check-equal? (map Tool-name (current-tools))
                     (list "shell_exec" "async_subagent" "async_subagent_wait"
                           "async_subagent_cancel" "async_subagent_prompt"))
       (define registry (current-async-subagent-registry))
       (check-equal? (AsyncSubagentRegistry-original-tools registry)
                     (list shell_exec subagent_progress))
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

  (test-case "call-with-async-subagents describes the max-running limit"
    (current-tools '())
    (call-with-async-subagents
     (λ ()
       (define tool (car (current-tools)))
       (check-equal? (Tool-name tool) "async_subagent")
       (define description
         (jobj-ref (jobj-ref (Tool-desc tool) 'function) 'description))
       (check-true (string-contains? description "Max concurrent subagents"))
       (check-true (string-contains? description ": 1.")))
     #:max-running 1)
    (current-tools '())
    (call-with-async-subagents
     (λ ()
       (check-eq? (car (current-tools)) async_subagent))))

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
            (append-test-response i resp)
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
       (append-test-response i resp)
       resp))
    (call-with-test-subagent-manager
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
       (append-test-response i resp)
       resp))
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (check-equal? (AsyncSubagentRegistry-original-tools registry)
                     (append parent-tools (list subagent_progress)))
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
       (append-test-response i resp)
       resp))
    (call-with-test-subagent-manager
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
    (call-with-test-subagent-manager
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
    (call-with-test-subagent-manager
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

  (test-case "async_subagent_wait supports progress mode"
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (define second (register-manual-task! registry "second"))
       (define result (box #f))
       (define done (make-semaphore 0))
       (define waiter
         (start-multi-wait
          (list (AsyncSubagentTask-id first) (AsyncSubagentTask-id second))
          "progress" result done))
       (check-false (sync/timeout 0.05 done))
       (record-async-subagent-progress! second "working")
       (check-not-false (sync/timeout 1 done))
       (thread-wait waiter)
       (define waited (string->ojson (unbox result)))
       (check-equal? (jobj-ref waited 'mode) "progress")
       (define tasks (jobj-ref waited 'tasks))
       (check-equal?
        (map (λ (task) (jobj-ref task 'id)) tasks)
        (list (AsyncSubagentTask-id first) (AsyncSubagentTask-id second)))
       (check-equal? (length (jobj-ref (cadr tasks) 'progress)) 1)
       (check-equal? (jobj-ref (car (jobj-ref (cadr tasks) 'progress)) 'text)
                     "working")
       (finish-async-subagent-task! first 'succeeded "first" #f)
       (finish-async-subagent-task! second 'succeeded "second" #f)
       (void))))

  (test-case "progress wait drains all queued notifications"
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define task (register-manual-task! registry "backlog"))
       (for ([message '("one" "two" "three")])
         (record-async-subagent-progress! task message))
       ((Tool-callback async_subagent_wait)
        (ojson->string
         (jobj-build 'id "backlog" 'mode "progress" 'timeout 1)))
       (check-false (sync/timeout 0 (AsyncSubagentTask-progress-event task)))
       (finish-async-subagent-task! task 'succeeded "done" #f)
       (void))))

  (test-case "multi-task wait timeout returns snapshots without cancellation"
    (call-with-test-subagent-manager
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
    (call-with-test-subagent-manager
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
        "Error: mode must be when_all, when_any, or progress")
       (check-equal?
        (wait-error (jobj-build 'ids (list "missing") 'timeout 0))
        "Error: unknown async subagent id: missing"))))

  (test-case "progress timestamps use UTC ISO 8601"
    (check-equal? (utc-iso8601 0) "1970-01-01T00:00:00Z")
    (define task
      (AsyncSubagentTask "timed" #f #f #f (current-custodian) #f
                           (make-semaphore 1)
                           'running #f #f (make-semaphore 0) (make-semaphore 0) '() 1 '() #f (make-logger 'async-subagent-test)))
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
    (call-with-test-subagent-manager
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
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define first (register-manual-task! registry "first"))
       (check-true
        (string-contains? (async-subagent-launch "first" "test" "hello")
                          "already exists"))
       (define blocked
         (async-subagent-launch "second" "test" "hello"))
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
         (async-subagent-launch "zero" "test" "hello")
         "running limit")))
     #:max-running 0))

  (test-case "scope exit cancels tasks and clears the registry"
    (define gate (make-semaphore 0))
    (define started (make-semaphore 0))
    (install-fake-chat! gate started)
    (define registry #f)
    (define task #f)
    (call-with-test-subagent-manager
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
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define task (spawn-test-subagent "cancel-task" "hello"))
       (semaphore-wait started)
       (cancel-async-subagent task registry)
       (check-eq? (AsyncSubagentTask-status task) 'cancelled)
       (check-true (unbox aborted))
       (define history (AsyncSubagentTask-history task))
       (check-equal? (length history) 2)
       (check-equal? (Msg-content (cadr history)) "partial")
       (define prompted
         ((Tool-callback async_subagent_prompt)
          (ojson->string (jobj-build 'id "cancel-task" 'prompt "next"))))
       (check-true (string-contains? prompted "cancelled"))
       (check-eq? (AsyncSubagentTask-status task) 'cancelled))))

  (test-case "prompt rejects failed tasks"
    (call-with-test-subagent-manager
     (λ ()
       (define registry (current-async-subagent-registry))
       (define task (register-manual-task! registry "failed-task"))
       (finish-async-subagent-task! task 'failed #f "boom")
       (define raw
         ((Tool-callback async_subagent_prompt)
          (ojson->string (jobj-build 'id "failed-task" 'prompt "next"))))
       (check-true (string-contains? raw "failed"))
       (check-eq? (AsyncSubagentTask-status task) 'failed))))

  (test-case "async_subagent_wait prints progress produced while waiting"
    (define output (open-output-string))
    (install-fake-chat!)
    (current-interactive-chatter
     (λ (i s o)
       (sleep 0.1)
       ((Tool-callback subagent_progress)
        (ojson->string (jobj-build 'message "during wait")))
       (define resp (make-assistant "async-done"))
       (append-test-response i resp)
       resp))
    (call-with-async-subagents
     (λ ()
       (spawn-test-subagent "progress-wait-task" "hello")
       (parameterize ([current-output-port output])
         ((Tool-callback async_subagent_wait)
          (ojson->string
           (jobj-build 'id "progress-wait-task" 'timeout 2))))))
    (check-true (string-contains? (get-output-string output) "during wait")))

  (test-case "async_subagent_prompt restarts a stopped task with saved history"
    (define histories (box '()))
    (define prompts (box '()))
    (install-fake-chat!)
    (current-interactive-chatter
     (λ (i s o)
       (set-box! histories (cons (current-history) (unbox histories)))
       (set-box! prompts (cons (test-prompt-text i) (unbox prompts)))
       (define resp (make-assistant "async-done"))
       (append-test-response i resp)
       resp))
    (call-with-async-subagents
     (λ ()
       (define task (spawn-test-subagent "restart-stopped-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       (define raw
         ((Tool-callback async_subagent_prompt)
          (ojson->string (jobj-build 'id "restart-stopped-task" 'prompt "next"))))
       (check-equal? raw "Done")
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)))
    (define ordered-histories (reverse (unbox histories)))
    (define ordered-prompts (reverse (unbox prompts)))
    (check-equal? (map length ordered-histories) '(1 3))
    (check-equal? (length ordered-prompts) 2)
    (check-true (string-contains? (cadr ordered-prompts) "next")))

  (test-case "async_subagent_prompt interrupts and replaces a running task"
    (define started (make-semaphore 0))
    (define calls (box 0))
    (define prompts (box '()))
    (install-fake-chat!)
    (current-interactive-chatter
     (λ (i s o)
       (define n (unbox calls))
       (set-box! calls (add1 n))
       (set-box! prompts (cons (test-prompt-text i) (unbox prompts)))
       (when (zero? n)
         (semaphore-post started)
         (semaphore-wait (make-semaphore 0)))
       (define resp (make-assistant "replacement-done"))
       (append-test-response i resp)
       resp))
    (call-with-async-subagents
     (λ ()
       (define task (spawn-test-subagent "restart-running-task" "hello"))
       (check-not-false (sync/timeout 2 started))
       (define raw
         ((Tool-callback async_subagent_prompt)
          (ojson->string
           (jobj-build 'id "restart-running-task" 'prompt "replacement"))))
       (check-false (string-contains? raw "Error:"))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (check-equal? (content->string (AsyncSubagentTask-result task))
                     "replacement-done")))
    (check-equal? (unbox calls) 2)
    (check-true (string-contains? (cadr (reverse (unbox prompts))) "replacement")))


  (test-case "prompt restart respects the running limit"
    (install-fake-chat!)
    (call-with-async-subagents
     (λ ()
       (define registry (current-async-subagent-registry))
       (define task (spawn-test-subagent "limited-restart-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       (define blocker (register-manual-task! registry "blocker"))
       (define raw
         ((Tool-callback async_subagent_prompt)
          (ojson->string
           (jobj-build 'id "limited-restart-task" 'prompt "next"))))
       (check-true (string-contains? raw "running limit"))
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)
       (finish-async-subagent-task! blocker 'succeeded "blocker" #f)
       ((Tool-callback async_subagent_prompt)
        (ojson->string
         (jobj-build 'id "limited-restart-task" 'prompt "next")))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded))
     #:max-running 1))

  (test-case "prompt restart preserves interactive chat history"
    (define histories (box '()))
    (install-fake-chat!)
    (current-interactive-chatter
     (make-interactive-chat
      (λ (h s o)
        (set-box! histories (cons h (unbox histories)))
        (make-assistant "async-done"))))
    (call-with-async-subagents
     (λ ()
       (define task (spawn-test-subagent "restart-interactive-task" "hello"))
       (await-async-subagents (list task) 'when_all 2)
       ((Tool-callback async_subagent_prompt)
        (ojson->string
         (jobj-build 'id "restart-interactive-task" 'prompt "next")))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)))
    (check-equal? (map length (reverse (unbox histories))) '(1 3)))

  (test-case "running prompt restart retains the interrupted prompt"
    (define started (make-semaphore 0))
    (define calls (box 0))
    (define histories (box '()))
    (install-fake-chat!)
    (current-interactive-chatter
     (make-interactive-chat
      (λ (h s o)
        (define n (unbox calls))
        (set-box! calls (add1 n))
        (set-box! histories (cons h (unbox histories)))
        (when (zero? n)
          (semaphore-post started)
          (semaphore-wait (make-semaphore 0)))
        (make-assistant "replacement-done"))))
    (call-with-async-subagents
     (λ ()
       (define task (spawn-test-subagent "restart-interrupted-history-task" "hello"))
       (check-not-false (sync/timeout 2 started))
       ((Tool-callback async_subagent_prompt)
        (ojson->string
         (jobj-build 'id "restart-interrupted-history-task" 'prompt "next")))
       (await-async-subagents (list task) 'when_all 2)
       (check-eq? (AsyncSubagentTask-status task) 'succeeded)))
    (define ordered (reverse (unbox histories)))
    (check-equal? (map length ordered) '(1 2))
    (check-true (string-contains? (content->string (Msg-content (car (cadr ordered)))) "hello")))

  )
