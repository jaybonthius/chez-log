(import (chezscheme) (test) (srfi :215))

(define (field message key) (cond [(assq key message) => cdr] [else #f]))

(define (collector)
  (let ([messages '()])
    (values
      (lambda (message) (set! messages (cons message messages)))
      (lambda () (reverse messages)))))

(define (drain!)
  (let-values ([(callback received) (collector)])
    (let ([previous (current-log-callback)])
      (current-log-callback callback)
      (current-log-callback previous)
      (received))))

(define-syntax raised
  (syntax-rules ()
    [(_ e) (guard (c [#t c]) e #f)]))

(test "a message sent before any callback is set reaches the first callback set"
  (send-log DEBUG "first message")
  (let-values ([(callback received) (collector)])
    (parameterize ([current-log-callback callback])
      (send-log INFO "second message" 'FOO 'bar))
    (check-equal?
      '(((SEVERITY . 7) (MESSAGE . "first message"))
        ((SEVERITY . 6) (MESSAGE . "second message") (FOO . "bar")))
      (received))))

(test "the default callback keeps the last 100 messages, oldest first"
  (do ([i 0 (+ i 1)]) ((= i 150)) (send-log INFO (number->string i)))
  (let ([messages (drain!)])
    (check-equal? 100 (length messages))
    (check-equal? "50" (field (car messages) 'MESSAGE))
    (check-equal? "149" (field (list-ref messages 99) 'MESSAGE)))
  (check-equal? '() (drain!)))

(test "leaving parameterize restores the default, which buffers again"
  (let-values ([(callback received) (collector)])
    (parameterize ([current-log-callback callback])
      (send-log INFO "inside"))
    (send-log INFO "outside")
    (check-equal? '("inside") (map (lambda (m) (field m 'MESSAGE)) (received))))
  (check-equal? '("outside") (map (lambda (m) (field m 'MESSAGE)) (drain!))))

(test "current-log-fields are added after the fields send-log is given"
  (let-values ([(callback received) (collector)])
    (parameterize ([current-log-callback callback]
                   [current-log-fields '(FACILITY 1 APP-NAME "test")])
      (send-log WARNING "merged" 'ID 7))
    (check-equal?
      '(((SEVERITY . 4) (MESSAGE . "merged") (ID . 7) (FACILITY . 1) (APP-NAME . "test")))
      (received))))

(test "values are kept or written to a string; a field whose value is #f is dropped"
  (let-values ([(callback received) (collector)])
    (let ([bytes (bytevector 1 2)]
          [text (string #\a)]
          [c (make-message-condition "boom")])
      (parameterize ([current-log-callback callback])
        (send-log INFO "values" 'TEXT text 'N -12 'BIG (expt 2 70) 'BYTES bytes 'CONDITION c
          'SYMBOL 'bar 'REAL 1.5 'LIST '(1 "two") 'NONE #f))
      (let ([m (car (received))])
        (check (eq? text (field m 'TEXT)))
        (check-equal? -12 (field m 'N))
        (check-equal? (expt 2 70) (field m 'BIG))
        (check (eq? bytes (field m 'BYTES)))
        (check (eq? c (field m 'CONDITION)))
        (check-equal? "bar" (field m 'SYMBOL))
        (check-equal? "1.5" (field m 'REAL))
        (check-equal? "(1 \"two\")" (field m 'LIST))
        (check (not (assq 'NONE m)))))))

(test "send-log refuses a bad severity, message, field list or key, naming itself"
  (for-each
    (lambda (thunk)
      (let ([c (raised (thunk))])
        (check (assertion-violation? c))
        (check-equal? 'send-log (and (who-condition? c) (condition-who c)))))
    (list
      (lambda () (send-log 8 "x"))
      (lambda () (send-log -1 "x"))
      (lambda () (send-log 1.0 "x"))
      (lambda () (send-log 'INFO "x"))
      (lambda () (send-log INFO 'x))
      (lambda () (send-log INFO "x" 'KEY))
      (lambda () (send-log INFO "x" "KEY" 1))))
  (check-equal? '() (drain!)))

(test "the parameters refuse what is not a callback or a field list"
  (check (assertion-violation? (raised (current-log-callback 'not-a-procedure))))
  (check (assertion-violation? (raised (current-log-fields '(KEY)))))
  (check (assertion-violation? (raised (current-log-fields '("KEY" 1)))))
  (check-equal? '() (current-log-fields)))

(test "a parameterize in one thread is not seen by another"
  (let ([m (make-mutex)] [c (make-condition)] [stage 0] [seen #f])
    (define (wait-for n) (with-mutex m (let loop () (unless (>= stage n) (condition-wait c m) (loop)))))
    (define (advance! n) (with-mutex m (set! stage n) (condition-broadcast c)))
    (let-values ([(callback received) (collector)])
      (let ([other (fork-thread
                     (lambda ()
                       (wait-for 1)
                       (set! seen (list (eq? callback (current-log-callback)) (current-log-fields)))
                       (advance! 2)))])
        (parameterize ([current-log-callback callback]
                       [current-log-fields '(THREAD "main")])
          (advance! 1)
          (wait-for 2))
        (thread-join other)
        (check-equal? '(#f ()) seen)))))

(test "a callback set directly receives the buffered messages at once; one parameterized, before its first message"
  (send-log INFO "early")
  (let-values ([(callback received) (collector)])
    (parameterize ([current-log-callback callback])
      (check-equal? '() (received))
      (send-log INFO "late"))
    (check-equal? '("early" "late") (map (lambda (m) (field m 'MESSAGE)) (received))))
  (send-log INFO "early")
  (check-equal? '("early") (map (lambda (m) (field m 'MESSAGE)) (drain!))))

;; A filter that waited on a mutex inside parameterize, while the mutex's
;; holder needed a collection, stopped every thread; and the default, given
;; back its own buffer, reordered another thread's messages.
(test "one thread entering and leaving parameterize while another logs neither stops nor reorders them"
  (let ([seen '()] [seen-mutex (make-mutex)] [done? #f])
    (define (sink m)
      (when (field m 'N)
        (with-mutex seen-mutex (set! seen (cons (field m 'N) seen)))))
    (let ([switcher (fork-thread
                      (lambda ()
                        (let loop ()
                          (unless done?
                            (parameterize ([current-log-callback sink])
                              (send-log DEBUG "switch"))
                            (loop)))))])
      (do ([i 0 (+ i 1)]) ((= i 100000))
        (send-log INFO "b" 'N i))
      (set! done? #t)
      (thread-join switcher)
      (current-log-callback sink)
      (current-log-callback (lambda (m) (void)))
      (let loop ([ns (reverse seen)] [previous -1] [out-of-order 0])
        (if (null? ns)
            (check-equal? 0 out-of-order)
            (loop (cdr ns) (car ns) (if (< (car ns) previous) (+ out-of-order 1) out-of-order)))))))
