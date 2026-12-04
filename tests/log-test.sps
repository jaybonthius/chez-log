(import (chezscheme) (test) (log))

(define-syntax raised
  (syntax-rules ()
    [(_ e) (guard (c [#t c]) e #f)]))

(define (collector)
  (let ([messages '()])
    (values
      (lambda (message) (set! messages (cons message messages)))
      (lambda () (reverse messages)))))

(define (utc-now)
  (let ([date (time-utc->date (current-time 'time-utc) 0)])
    (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d.~3,'0dZ"
      (date-year date) (date-month date) (date-day date)
      (date-hour date) (date-minute date) (date-second date)
      (quotient (date-nanosecond date) 1000000))))

(define (lines text)
  (let loop ([start 0] [i 0] [acc '()])
    (cond
      [(= i (string-length text)) (reverse acc)]
      [(char=? (string-ref text i) #\newline)
       (loop (+ i 1) (+ i 1) (cons (substring text start i) acc))]
      [else (loop start (+ i 1) acc)])))

(test "log-message-ref finds a field, else the default or #f"
  (let ([m '((SEVERITY . 6) (MESSAGE . "hello") (ID . 3))])
    (check-equal? "hello" (log-message-ref m 'MESSAGE))
    (check-equal? 3 (log-message-ref m 'ID))
    (check-equal? #f (log-message-ref m 'LOG))
    (check-equal? "none" (log-message-ref m 'LOG "none"))
    (check (assertion-violation? (raised (log-message-ref m "ID"))))))

(test "severity names are lower case and cannot be changed"
  (check-equal? '("emergency" "alert" "critical" "error" "warning" "notice" "info" "debug")
    (map severity-name (list EMERGENCY ALERT CRITICAL ERROR WARNING NOTICE INFO DEBUG)))
  (check (immutable-string? (severity-name INFO)))
  (check (assertion-violation? (raised (severity-name 8)))))

(test "filter-callback passes messages at its level or more severe"
  (let-values ([(callback received) (collector)])
    (let ([filtered (filter-callback WARNING callback)])
      (for-each (lambda (s) (filtered (list (cons 'SEVERITY s) (cons 'MESSAGE (severity-name s)))))
        (list DEBUG INFO NOTICE WARNING ERROR CRITICAL ALERT EMERGENCY)))
    (check-equal? '("warning" "error" "critical" "alert" "emergency")
      (map (lambda (m) (log-message-ref m 'MESSAGE)) (received))))
  (check (assertion-violation? (raised (filter-callback 9 values))))
  (check (assertion-violation? (raised (filter-callback INFO 'x)))))

(test "tee-callback hands each message to every callback, in order"
  (let ([seen '()])
    (let ([tee (tee-callback (lambda (m) (set! seen (cons 'a seen))) (lambda (m) (set! seen (cons 'b seen))))])
      (tee '((SEVERITY . 6) (MESSAGE . "x")))
      (check-equal? '(b a) seen)))
  (check (assertion-violation? (raised (tee-callback values 'x)))))

(test "a port callback writes one line: UTC time, severity name, message, then KEY=value"
  (let-values ([(port take) (open-string-output-port)])
    (let ([before (utc-now)])
      (parameterize ([current-log-callback (make-port-callback port)])
        (send-log INFO "Building chez-json" 'STEP "start" 'COUNT 3 'SUBJECT "chez-json"))
      (let* ([text (take)] [after (utc-now)] [stamp (substring text 0 24)])
        (check (string<=? before stamp after))
        (check-equal? " info Building chez-json STEP=start COUNT=3 SUBJECT=chez-json\n"
          (substring text 24 (string-length text)))))))

(test "a value that is not one word is written as a string; so is a message that would end the line"
  (let-values ([(port take) (open-string-output-port)])
    (parameterize ([current-log-callback (make-port-callback port)])
      (send-log WARNING "two\nlines" 'SPACE "a b" 'EQUALS "a=b" 'QUOTE "say \"hi\"" 'EMPTY ""
        'TAB "a\tb" 'BYTES (bytevector 1 2) 'CONDITION (condition (make-error) (make-who-condition 'build) (make-message-condition "boom"))
        'PLAIN "ok")
      (send-log ERROR "plain message with spaces"))
    (let ([text (lines (take))])
      (check-equal? 2 (length text))
      (check-equal?
        " warning \"two\\nlines\" SPACE=\"a b\" EQUALS=\"a=b\" QUOTE=\"say \\\"hi\\\"\" EMPTY=\"\" TAB=\"a\\tb\" BYTES=\"#vu8(1 2)\" CONDITION=\"Exception in build: boom\" PLAIN=ok"
        (substring (car text) 24 (string-length (car text))))
      (check-equal? " error plain message with spaces"
        (substring (cadr text) 24 (string-length (cadr text)))))))

(test "a port callback refuses what is not a textual output port"
  (check (assertion-violation? (raised (make-port-callback (open-bytevector-output-port)))))
  (check (assertion-violation? (raised (make-port-callback (open-string-input-port "x"))))))

(test "eight threads logging through one port callback give whole lines, each thread's in order"
  (let-values ([(port take) (open-string-output-port)])
    (let* ([callback (make-port-callback port)]
           [threads
            (map (lambda (t)
                   (fork-thread
                     (lambda ()
                       (parameterize ([current-log-callback callback])
                         (do ([i 0 (+ i 1)]) ((= i 1000))
                           (send-log INFO "tick" 'THREAD t 'N i))))))
                 (iota 8))])
      (for-each thread-join threads)
      (let ([text (lines (take))] [next (make-vector 8 0)] [bad 0])
        (check-equal? 8000 (length text))
        (for-each
          (lambda (line)
            (let ([fields (substring line 24 (string-length line))])
              (let ([p (open-string-input-port fields)])
                (let* ([severity (get-datum p)] [message (get-datum p)]
                       [thread-field (symbol->string (get-datum p))]
                       [n-field (symbol->string (get-datum p))])
                  (let ([t (string->number (substring thread-field 7 (string-length thread-field)))]
                        [n (string->number (substring n-field 2 (string-length n-field)))])
                    (if (and (eq? severity 'info) (eq? message 'tick) t n (= n (vector-ref next t)))
                        (vector-set! next t (+ n 1))
                        (set! bad (+ bad 1))))))))
          text)
        (check-equal? 0 bad)
        (check-equal? (make-vector 8 1000) next)))))
