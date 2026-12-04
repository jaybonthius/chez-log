# chez-log

[SRFI 215](https://srfi.schemers.org/srfi-215/), Central Log Exchange, for threaded Chez Scheme 10.4.1 on Linux and macOS, as `(srfi :215)` and `(srfi :215 logging)`, and `(log)`, which adds callbacks that write, filter and copy log messages.

```scheme
(import (chezscheme) (log))

(define file
  (open-file-output-port "build.log" (file-options no-truncate no-fail append)
    (buffer-mode block) (native-transcoder)))

(current-log-callback
  (tee-callback
    (make-port-callback file)
    (filter-callback WARNING (make-port-callback (current-error-port)))))

(send-log INFO "Building chez-json" 'STEP "start" 'SUBJECT "chez-json")
;; build.log: 2026-12-04T09:41:02.113Z info Building chez-json STEP=start SUBJECT=chez-json
```

| Form | What it does |
|---|---|
| `(send-log severity message key value ...)` | builds a message, an association list of `SEVERITY`, `MESSAGE`, the keys and values given, then `(current-log-fields)`, and hands it to `(current-log-callback)`. A value that is `#f` is dropped; a string, exact integer, bytevector or condition is kept; anything else is `write`n to a string. Raises `&assertion` for a severity other than 0 to 7, a message that is not a string, an odd field list or a key that is not a symbol |
| `EMERGENCY` `ALERT` `CRITICAL` `ERROR` `WARNING` `NOTICE` `INFO` `DEBUG` | the severities 0 to 7, most severe first |
| `current-log-callback` | a thread parameter holding the procedure each message is handed to. Until a callback is set, the default keeps the last 100 messages, in order. A callback set directly receives them at once; one set by `parameterize` receives them before its first message, since `parameterize` sets a parameter with collection disabled, where a callback that waits could stop every thread. A thread forked before the callback is set keeps the default |
| `current-log-fields` | a thread parameter holding keys and values added to every message, `()` at first |
| `(log-message-ref message key)`, `(log-message-ref message key default)` | the value of a field, or `default`, `#f` if not given |
| `(severity-name severity)` | `"emergency"` to `"debug"` |
| `(make-port-callback port)` | a callback that writes each message to a textual output port as one line, and flushes it: the UTC time to the millisecond, the severity's name, the message, then `KEY=value` for each other field. A value that is empty or holds white space, `=`, `"` or a control character is written as a string with `write`, as is a message holding a control character; a condition is written as `display-condition` shows it. Threads may share it: lines never interleave, and each thread's arrive in order |
| `(filter-callback level callback)` | a callback that passes to `callback` the messages whose severity is `level` or more severe |
| `(tee-callback callback ...)` | a callback that passes each message to every callback, in order |

`(log)` exports everything `(srfi :215)` does, so a program imports one or the other.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`. Programs import `(log)` with `--libdirs /path/to/chez-log/src::/path/to/chez-log/build/obj/src`. `CAP` prefixes every build and test process.
