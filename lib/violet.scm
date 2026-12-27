(define-module violet
  (use rfc.uri)
  (use rfc.822)
  (use rfc.http)
  (use data.queue)
  (use gauche.vport)
  (use gauche.net)
  (use gauche.threads)
  (use gauche.connection)
  (use control.plumbing)

  (use makiki)

  (export violet-init
          violet-on-read
          violet-on-new-connection
          violet-on-write-done
          violet-on-disconnect
          violet-dequeue-response!
          violet-async)
)

(select-module violet)

(define *task-queue* (make-mtqueue))

(define *max-queued-tasks* 10000)

;; Follow-up work for something already in progress (disconnects,
;; write completions, resumed continuations).  Never dropped: losing
;; it would leak threads or leave connections open.  Its volume is
;; bounded by the connections and writes already admitted.
(define (enqueue-task! proc)
  (enqueue! *task-queue* proc))

;; New work (incoming data, violet-async).  Returns #f instead of
;; queueing when the queue is full, so the caller can shed load.
(define (try-enqueue-task! proc)
  (and (< (queue-length *task-queue*) *max-queued-tasks*)
       (begin (enqueue! *task-queue* proc) #t)))

(define (violet-init)
  (print #"Initializing Violet ~|*violet-version*|...")
  (thread-start!
   (make-thread
    (lambda ()
      (let loop ()
         (let ((task (dequeue/wait! *task-queue*)))
           (guard (exc [else (report-error exc)])
                  (task))             ; task may return multiple times!
           (flush))
         (loop))))))

(define *response-queue* (make-mtqueue))

(define (violet-dequeue-response!)
  (dequeue! *response-queue* #f)
  )

(define (violet-on-new-connection)
  )

(define *client-vsock-table* (make-hash-table))

(define (close-stream vsock)
  (push-task! `(close ,(slot-ref vsock 'client))))

(define (violet-on-disconnect client)
  (enqueue-task!
   (^[] (let ((entry (hash-table-get *client-vsock-table* client #f)))
          (when entry
            (hash-table-delete! *client-vsock-table* client)
            ;; Closing the pipe gives makiki's reader EOF so its
            ;; thread can finish instead of blocking forever.
            (guard (exc [else #f]) (close-output-port (car (list-ref entry 2))))
            (guard (exc [else #f]) (close-output-port (cadr (list-ref entry 2)))))))))

(define (violet-on-write-done client)
  (let ((entry (hash-table-get *client-vsock-table* client #f)))
    (when entry
      (let ((vsock (car entry)))
    (enqueue-task!
     (^[] (dec-writes! vsock)
       (when (and (ref vsock 'closed?)
                  (zero? (slot-ref vsock 'remaining-writes)))
         (hash-table-delete! *client-vsock-table* client)
         (close-stream vsock))))))))

(define (make-output-port client)
  (define (respond-to-client str)
    (let ((vsock-and-proc (hash-table-get *client-vsock-table* client #f)))
      ;; do nothing if the client was already disconnected.
      (when vsock-and-proc
        (let ((vsock (car vsock-and-proc)))
          ;; Once a chunk has been dropped, sending the rest would
          ;; deliver a corrupted response.
          (unless (slot-ref vsock 'overflowed?)
            (inc-writes! vsock)
            (unless (try-push-task! `(res ,client ,str))
              ;; Response queue full: close the connection instead.
              (dec-writes! vsock)
              (slot-set! vsock 'overflowed? #t)
              (push-task! `(close ,client))))))))

  (define (close)
    ;; Do nothing here. The socket will be closed after all the tasks are done.
    )
  (make <virtual-output-port> :puts respond-to-client :close close))

(define (add-vsock! client buf peer)
  (let-values (((inlets outlets) (make-pipe)))
    (let* ((vsock (make <violet-socket>
                    :client client
                    :peer peer
                    :input-port (car outlets)
                    :output-port (make-output-port client)))
           (input-proc (^[buf]
                         (guard (exc [else (report-error exc)])
                                (display buf (car inlets))
                                (flush (car inlets))))))
      (hash-table-put! *client-vsock-table*
                       client (list vsock input-proc inlets))
      (input-proc buf)

      (thread-start!
       (make-thread
        (^[]
          (guard (exc [else (report-error exc)])
                 (with-module makiki (handle-client #f vsock)))))))))

;; Returns #f when the task queue is full; the caller then closes
;; the connection rather than lose part of the request.
(define (violet-on-read client buf peer)
  (let ([bufcopy (string-copy buf)])
    (try-enqueue-task!
     (^[]
  (let ([vsock-and-proc (hash-table-get *client-vsock-table* client #f)])
    (if vsock-and-proc
        ((cadr vsock-and-proc) bufcopy)
        (add-vsock! client bufcopy peer)))))))

(define-class <violet-socket> (<connection>)
  ((client :init-value #f :init-keyword :client)
   (input-port :init-value #f :init-keyword :input-port)
   (output-port :init-value #f :init-keyword :output-port)
   (peer :init-value #f :init-keyword :peer)
   (addr :init-value #f)
   (closed? :init-value #f)
   (overflowed? :init-value #f)
   (remaining-writes :init-value 0)))


;; (define-generic connection-address-name)
;; (define-method connection-address-name ((a <string>)) a)

(define-method inc-writes! ((vsock <violet-socket>))
  (inc! (slot-ref vsock 'remaining-writes)))

(define-method dec-writes! ((vsock <violet-socket>))
  (dec! (slot-ref vsock 'remaining-writes)))

(define-method connection-input-port ((vsock <violet-socket>))
  (slot-ref vsock 'input-port))
(define-method connection-output-port ((vsock <violet-socket>))
  (slot-ref vsock 'output-port))

(define-method connection-peer-address ((vsock <violet-socket>))
  (or (slot-ref vsock 'addr)
      (let ((peer (slot-ref vsock 'peer)))
        (and peer
             (rxmatch-let (#/^(.*):([0-9]+)$/ peer) (_ host port)
               (let ((addr (car (make-sockaddrs host (string->number port)))))
                 (slot-set! vsock 'addr addr)
                 addr))))))
(define-method connection-self-address ((vsock <violet-socket>))
  (connection-peer-address vsock))

(define-method connection-close ((vsock <violet-socket>))
  (if (ref vsock 'closed?)
      (print #"double closing attempt: ~vsock")
      (set! (ref vsock 'closed?) #t)))

(define-method connection-shutdown ((vsock <violet-socket>) param)
  ;; Not sure what should be done here??
  )

(define *task-id* 0)
;; Control messages such as close: never dropped.
(define (push-task! task)
  (inc! *task-id*)
  (enqueue! *response-queue* (cons *task-id* task)))

;; Response data: returns #f instead of queueing when the queue is full.
(define (try-push-task! task)
  (and (< (queue-length *response-queue*) *max-queued-tasks*)
       (begin (push-task! task) #t)))

;;;;;

(define (await yield)
  (^[proc]
    (call/cc (lambda (cont)
               (thread-start!
                (make-thread
                 (^[]
                   (let ((result
                          (guard (exc [else (cons exc #f)])
                                 (cons #f (proc)))))
                     (enqueue-task! (^[] (if (car result)
                                             (raise (car result))
                                             (cont (cdr result)))))))))
               (yield)))))

(define (violet-async func)
  (try-enqueue-task!
   (^[]
     (call/cc (lambda (yield)
                (func (await yield)))))))
