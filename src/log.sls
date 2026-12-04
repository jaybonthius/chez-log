(library (log)
  (export
    ;; SRFI 215
    send-log current-log-fields current-log-callback
    EMERGENCY ALERT CRITICAL ERROR WARNING NOTICE INFO DEBUG

    ;; Messages
    log-message-ref severity-name

    ;; Callbacks
    make-port-callback filter-callback tee-callback)
  (import (chezscheme) (srfi :215 logging))

  (define (severity? x) (and (fixnum? x) (fx<= EMERGENCY x DEBUG)))

  (define log-message-ref
    (case-lambda
      [(message key) (log-message-ref message key #f)]
      [(message key default)
       (unless (list? message) (assertion-violation 'log-message-ref "not a log message" message))
       (unless (symbol? key) (assertion-violation 'log-message-ref "not a symbol" key))
       (cond
         [(assq key message) => cdr]
         [else default])]))

  (define severity-names
    (vector-map string->immutable-string
      (vector "emergency" "alert" "critical" "error" "warning" "notice" "info" "debug")))

  (define (severity-name severity)
    (unless (severity? severity)
      (assertion-violation 'severity-name "not a severity from 0 to 7" severity))
    (vector-ref severity-names severity))

  (define (line-breaking? c)
    (memq (char-general-category c) '(Cc Zl Zp)))

  (define (value-text value)
    (cond
      [(string? value) value]
      [(and (integer? value) (exact? value)) (number->string value)]
      [(condition? value) (call-with-string-output-port (lambda (p) (display-condition value p)))]
      [else (call-with-string-output-port (lambda (p) (write value p)))]))

  ;; A value is quoted when it could not be read back as one KEY=value
  ;; word; the message is quoted only when it would end the line.
  (define (put-value port value)
    (let ([text (value-text value)])
      (if (or (string=? text "")
              (exists (lambda (c) (or (char-whitespace? c) (char=? c #\=) (char=? c #\") (line-breaking? c)))
                (string->list text)))
          (write text port)
          (put-string port text))))

  (define (put-message port text)
    (if (exists line-breaking? (string->list text))
        (write text port)
        (put-string port text)))

  (define (utc-timestamp)
    (let ([date (time-utc->date (current-time 'time-utc) 0)])
      (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d.~3,'0dZ"
        (date-year date) (date-month date) (date-day date)
        (date-hour date) (date-minute date) (date-second date)
        (quotient (date-nanosecond date) 1000000))))

  (define (message->line message)
    (call-with-string-output-port
      (lambda (port)
        (put-string port (utc-timestamp))
        (put-char port #\space)
        (put-string port (severity-name (log-message-ref message 'SEVERITY)))
        (put-char port #\space)
        (put-message port (value-text (log-message-ref message 'MESSAGE "")))
        (for-each
          (lambda (field)
            (unless (memq (car field) '(SEVERITY MESSAGE))
              (put-char port #\space)
              (put-string port (symbol->string (car field)))
              (put-char port #\=)
              (put-value port (cdr field))))
          message)
        (put-char port #\newline))))

  ;; Threads that log through one port would otherwise interleave inside a
  ;; line, and two threads writing one Chez port can corrupt it.
  (define (make-port-callback port)
    (unless (and (output-port? port) (textual-port? port))
      (assertion-violation 'make-port-callback "not a textual output port" port))
    (let ([mutex (make-mutex)])
      (lambda (message)
        (let ([line (message->line message)])
          (with-mutex mutex
            (put-string port line)
            (flush-output-port port))))))

  (define (filter-callback level callback)
    (unless (severity? level)
      (assertion-violation 'filter-callback "not a severity from 0 to 7" level))
    (unless (procedure? callback)
      (assertion-violation 'filter-callback "not a procedure" callback))
    (lambda (message)
      (when (fx<= (log-message-ref message 'SEVERITY) level)
        (callback message))))

  (define (tee-callback . callbacks)
    (for-each
      (lambda (callback)
        (unless (procedure? callback)
          (assertion-violation 'tee-callback "not a procedure" callback)))
      callbacks)
    (lambda (message)
      (for-each (lambda (callback) (callback message)) callbacks))))
