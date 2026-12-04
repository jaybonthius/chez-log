(library (srfi :215 logging)
  (export
    send-log current-log-fields current-log-callback
    EMERGENCY ALERT CRITICAL ERROR WARNING NOTICE INFO DEBUG)
  (import (chezscheme))

  (define EMERGENCY 0)
  (define ALERT 1)
  (define CRITICAL 2)
  (define ERROR 3)
  (define WARNING 4)
  (define NOTICE 5)
  (define INFO 6)
  (define DEBUG 7)

  (define (field-value value)
    (if (or (string? value) (and (integer? value) (exact? value)) (bytevector? value) (condition? value))
        value
        (call-with-string-output-port (lambda (port) (write value port)))))

  (define (fields->alist who fields)
    (let loop ([rest fields])
      (cond
        [(null? rest) '()]
        [(not (and (pair? rest) (pair? (cdr rest))))
         (assertion-violation who "not a list of keys and values" fields)]
        [(not (symbol? (car rest)))
         (assertion-violation who "not a symbol" (car rest))]
        [(cadr rest) (cons (cons (car rest) (field-value (cadr rest))) (loop (cddr rest)))]
        [else (loop (cddr rest))])))

  ;; Every thread whose callback is still the default writes this buffer.
  (define buffer-size 100)
  (define buffer (make-vector buffer-size #f))
  (define buffer-start 0)
  (define buffer-count 0)
  (define buffer-mutex (make-mutex))

  (define (default-callback message)
    (with-mutex buffer-mutex
      (vector-set! buffer (fxmod (fx+ buffer-start buffer-count) buffer-size) message)
      (if (fx= buffer-count buffer-size)
          (set! buffer-start (fxmod (fx+ buffer-start 1) buffer-size))
          (set! buffer-count (fx+ buffer-count 1)))))

  (define (take-buffered!)
    (with-mutex buffer-mutex
      (let loop ([i (fx- buffer-count 1)] [messages '()])
        (cond
          [(fx>= i 0)
           (loop (fx- i 1) (cons (vector-ref buffer (fxmod (fx+ buffer-start i) buffer-size)) messages))]
          [else
           (vector-fill! buffer #f)
           (set! buffer-start 0)
           (set! buffer-count 0)
           messages]))))

  ;; Callbacks receive buffered messages in the order they were buffered,
  ;; however many threads take them.
  (define delivery-mutex (make-mutex))

  (define (deliver-buffered! callback)
    (with-mutex delivery-mutex
      (for-each callback (take-buffered!))))

  (define (in-critical-section?)
    (let ([count (disable-interrupts)])
      (enable-interrupts)
      (fx> count 1)))

  ;; parameterize runs the filter in a critical section, with collection
  ;; disabled, so a callback waiting there on a mutex whose holder needs a
  ;; collection deadlocks every thread; buffered messages then wait for the
  ;; callback's first message. The default is left its buffer: taking it
  ;; and sending it back would put another thread's newer messages before
  ;; its older ones.
  (define current-log-callback
    (make-thread-parameter default-callback
      (lambda (callback)
        (unless (procedure? callback)
          (assertion-violation 'current-log-callback "not a procedure" callback))
        (unless (or (eq? callback default-callback) (in-critical-section?))
          (deliver-buffered! callback))
        callback)))

  (define current-log-fields
    (make-thread-parameter '()
      (lambda (fields)
        (fields->alist 'current-log-fields fields)
        fields)))

  (define (send-log severity message . fields)
    (unless (and (fixnum? severity) (fx<= EMERGENCY severity DEBUG))
      (assertion-violation 'send-log "not a severity from 0 to 7" severity))
    (unless (string? message)
      (assertion-violation 'send-log "not a string" message))
    (let ([callback (current-log-callback)]
          [entry (cons* (cons 'SEVERITY severity) (cons 'MESSAGE message)
                   (fields->alist 'send-log (append fields (current-log-fields))))])
      (unless (or (eq? callback default-callback) (fx= buffer-count 0))
        (deliver-buffered! callback))
      (callback entry))))
