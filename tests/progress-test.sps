(import (chezscheme) (test) (ansi) (log) (progress) (progress-test-support))

;; Messages sent before a callback is set would reach the first collector.
(current-log-callback (lambda (message) (void)))

(define (collector)
  (let ([messages '()] [mutex (make-mutex)])
    (values
      (lambda (message) (with-mutex mutex (set! messages (cons message messages))))
      (lambda () (with-mutex mutex (reverse messages))))))

(define (bold text) (esc 'e "[1m" text 'e "[0m"))
(define (dim text) (esc 'e "[2m" text 'e "[0m"))

(define (region-line spinner verb-column subject rest)
  (string-append spinner " " (esc 'e "[1;36m" verb-column 'e "[0m") " " subject rest))

(test "a plain output prints a start line and a done line per step, and returns the step's values"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (check (not (output-live? out)))
    (check-equal? '(1 2)
      (call-with-values
        (lambda () (call-with-step out "Building" "Built" "chez-json" (lambda (step) (step-note! step "compiling") (values 1 2))))
        list))
    (call-with-step out "Testing" "Tested" "chez-ansi" (lambda (step) #t))
    (check-equal?
      (string-append
        "    Building chez-json\n"
        "       Built chez-json  T\n"
        "     Testing chez-ansi\n"
        "      Tested chez-ansi  T\n")
      (normalize-durations (take)))))

(test "the plain option keeps a terminal plain"
  (let-values ([(out take) (string-output live-caps 80 (output-options plain))])
    (check (not (output-live? out)))
    (call-with-step out "Building" "Built" "x" (lambda (step) (output-redraw! out)))
    (check-equal?
      (string-append (esc 'e "[1;36m    Building" 'e "[0m x\n") (esc 'e "[1;32m       Built" 'e "[0m x  T\n"))
      (normalize-durations (take)))))

(test "a quiet output prints only failure reports and summaries"
  (let-values ([(out take) (string-output plain-caps 80 (output-options quiet plain))])
    (call-with-step out "Building" "Built" "a" (lambda (step) #t))
    (guard (c [(symbol? c) #t])
      (call-with-step out "Building" "Built" "b" (lambda (step) (step-note! step "it broke") (raise 'broken))))
    (output-summary! out "Installed" "2 libraries" 75.4)
    (check-equal?
      (string-append
        "      Failed b  T\n"
        "it broke\n"
        "   Installed 2 libraries  T\n")
      (normalize-durations (take)))))

(test "output-redraw! draws one row per step: spinner, verb, subject, count, time and the dim note"
  (let-values ([(out take) (string-output live-caps 80 (output-options))])
    (check (output-live? out))
    (call-with-step out "Building" "Built" "chez-json"
      (lambda (a)
        (step-count! a 3 10)
        (step-note! a "compiling json.sls")
        (call-with-step out "Testing" "Tested" "chez-ansi"
          (lambda (b)
            (output-redraw! out)
            (output-redraw! out)))))
    (let ([a-rest (string-append " 3/10 T " (esc 'e "[2mcompiling json.sls" 'e "[0m"))])
      (check-equal?
        (string-append
          (region-line "⠋" "  Building" "chez-json" a-rest) "\n"
          (region-line "⠋" "   Testing" "chez-ansi" " T")
          "\r" (esc 'e "[1A" 'e "[J")
          (region-line "⠙" "  Building" "chez-json" a-rest) "\n"
          (region-line "⠙" "   Testing" "chez-ansi" " T")
          "\r" (esc 'e "[1A" 'e "[J")
          (esc 'e "[1;32m      Tested" 'e "[0m chez-ansi  T\n")
          (region-line "⠹" "  Building" "chez-json" a-rest)
          "\r" (esc 'e "[J")
          (esc 'e "[1;32m       Built" 'e "[0m chez-json  T\n"))
        (normalize-durations (take))))))

(test "without Unicode the spinner is ASCII, and live rows are cut one column short of the width"
  (let-values ([(out take) (string-output ascii-live-caps 40 (output-options))])
    (call-with-step out "Building" "Built" "chez-json"
      (lambda (step)
        (step-note! step "a note far too long to fit on a thirty column line")
        (output-redraw! out)
        (let ([frame (take)])
          (check-equal? "|   Building chez-json" (substring (strip-sequences frame) 0 22))
          (check-equal? 39 (visible-width frame))
          (check-equal? (esc "..." 'e "[0m") (substring frame (- (string-length frame) 7) (string-length frame))))))))

(test "a note loses its escape sequences and control characters"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (call-with-step out "Building" "Built" "x"
      (lambda (step)
        (step-note! step (esc 'e "[31merror" 'e "[0m:\tline" 'e "[2A\rend"))
        (output-redraw! out)
        (check-equal? (string-append "| " (bold "  Building") " x T " (dim "error: line end"))
          (normalize-durations (take)))))))

(test "output-line! while live erases the region, prints the line and draws the region again"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (call-with-step out "Building" "Built" "x"
      (lambda (step)
        (output-line! out "before the first draw")
        (output-redraw! out)
        (output-line! out "warning: something")))
    (check-equal?
      (string-append
        "before the first draw\n"
        "| " (bold "  Building") " x T"
        "\r" (esc 'e "[J") "warning: something\n"
        "/ " (bold "  Building") " x T"
        "\r" (esc 'e "[J") (bold "       Built") " x  T\n")
      (normalize-durations (take)))))

(test "a failure prints its line, its last 20 notes and its log path, and the caller gets the same condition"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))]
               [(callback received) (collector)])
    (let* ([raised (condition (make-error) (make-message-condition "boom"))]
           [caught (parameterize ([current-log-callback callback])
                     (guard (c [#t c])
                       (call-with-step out "Building" "Built" "chez-json"
                         (lambda (step)
                           (do ([i 1 (+ i 1)]) ((> i 25)) (step-note! step (format "line ~a" i)))
                           (step-log-path! step "/tmp/chez-json.log")
                           (raise raised)))))])
      (check (eq? raised caught))
      (check-equal?
        (apply string-append
          "    Building chez-json\n"
          "      Failed chez-json  T\n"
          (append
            (map (lambda (i) (format "line ~a\n" (+ i 6))) (iota 20))
            (list "         Log /tmp/chez-json.log\n")))
        (normalize-durations (take)))
      (let ([events (received)])
        (check-equal? '("start" "fail") (map (lambda (m) (log-message-ref m 'STEP)) events))
        (check-equal? (list INFO ERROR) (map (lambda (m) (log-message-ref m 'SEVERITY)) events))
        (check-equal? "Failed chez-json" (log-message-ref (cadr events) 'MESSAGE))
        (check-equal? "/tmp/chez-json.log" (log-message-ref (cadr events) 'LOG))
        (check (eq? raised (log-message-ref (cadr events) 'CONDITION)))))))

(test "a guard with no clause for the raise re-enters the step, which still ends once"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))]
               [(callback received) (collector)])
    (check-equal? 'outer
      (parameterize ([current-log-callback callback])
        (guard (c [(symbol? c) 'outer])
          (guard (c [(string? c) 'inner])
            (call-with-step out "Building" "Built" "x" (lambda (step) (raise 'boom)))))))
    (check-equal? 1 (count-occurrences "Failed x" (take)))
    (check-equal? '("start" "fail") (map (lambda (m) (log-message-ref m 'STEP)) (received)))))

(test "a warning raised in a step passes through and the step finishes"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (check-equal? 'done
      (with-exception-handler
        (lambda (c) (if (warning? c) 'handled (raise-continuable c)))
        (lambda ()
          (call-with-step out "Building" "Built" "x"
            (lambda (step)
              (check-equal? 'handled (raise-continuable (condition (make-warning) (make-message-condition "careful"))))
              'done)))))
    (check-equal? "    Building x\n       Built x  T\n" (normalize-durations (take)))))

(test "an escape from a step removes its row and prints no done line"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))]
               [(callback received) (collector)])
    (check-equal? 'escaped
      (parameterize ([current-log-callback callback])
        (call/cc
          (lambda (k)
            (call-with-step out "Building" "Built" "x"
              (lambda (step)
                (output-redraw! out)
                (k 'escaped)))))))
    (check-equal? (string-append "| " (bold "  Building") " x T" "\r" (esc 'e "[J")) (normalize-durations (take)))
    (check-equal? '("start") (map (lambda (m) (log-message-ref m 'STEP)) (received)))))

(test "start-step, finish-step! and fail-step! end steps by call, in any order, as call-with-step does"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))]
               [(callback received) (collector)])
    (let ([raised (condition (make-error) (make-message-condition "boom"))])
      (parameterize ([current-log-callback callback])
        (let* ([a (start-step out "Building" "Built" "chez-json")]
               [b (start-step out "Testing" "Tested" "chez-ansi")])
          (step-note! b "it broke")
          (step-log-path! b "/tmp/chez-ansi.log")
          (fail-step! b raised)
          (finish-step! a)))
      (check-equal?
        (string-append
          "    Building chez-json\n"
          "     Testing chez-ansi\n"
          "      Failed chez-ansi  T\n"
          "it broke\n"
          "         Log /tmp/chez-ansi.log\n"
          "       Built chez-json  T\n")
        (normalize-durations (take)))
      (let ([events (received)])
        (check-equal? '("start" "start" "fail" "finish") (map (lambda (m) (log-message-ref m 'STEP)) events))
        (check (eq? raised (log-message-ref (caddr events) 'CONDITION)))))))

(test "a step started by call stays in the region until it ends"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (let ([step (start-step out "Building" "Built" "x")])
      (output-redraw! out)
      (output-redraw! out)
      (finish-step! step))
    (check-equal?
      (string-append
        "| " (bold "  Building") " x T"
        "\r" (esc 'e "[J") "/ " (bold "  Building") " x T"
        "\r" (esc 'e "[J") (bold "       Built") " x  T\n")
      (normalize-durations (take)))))

(test "a step ends once: ending it again is refused, and call-with-step leaves alone a step its procedure ended"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (let ([step (start-step out "Building" "Built" "x")])
      (finish-step! step)
      (check (assertion-violation? (guard (c [#t c]) (finish-step! step) #f)))
      (check (assertion-violation? (guard (c [#t c]) (fail-step! step 'boom) #f))))
    (call-with-step out "Testing" "Tested" "y" (lambda (step) (fail-step! step 'boom)))
    (check-equal?
      (string-append
        "    Building x\n"
        "       Built x  T\n"
        "     Testing y\n"
        "      Failed y  T\n")
      (normalize-durations (take)))))

(test "each finished step sends its subject, seconds and log path"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))]
               [(callback received) (collector)])
    (parameterize ([current-log-callback callback])
      (call-with-step out "Building" "Built" "chez-json"
        (lambda (step) (step-log-path! step "/tmp/b.log"))))
    (let ([events (received)])
      (check-equal? '("Building chez-json" "Built chez-json") (map (lambda (m) (log-message-ref m 'MESSAGE)) events))
      (check-equal? '("chez-json" "chez-json") (map (lambda (m) (log-message-ref m 'SUBJECT)) events))
      (check-equal? '(#f "/tmp/b.log") (map (lambda (m) (log-message-ref m 'LOG)) events))
      (check (string? (log-message-ref (cadr events) 'SECONDS))))))

(test "call-with-output-suspended erases the region, holds lines, then prints them and draws again"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (call-with-step out "Building" "Built" "x"
      (lambda (step)
        (output-redraw! out)
        (check-equal? (string-append "| " (bold "  Building") " x T") (normalize-durations (take)))
        (call-with-output-suspended out
          (lambda ()
            (output-line! out "held")
            (output-redraw! out)
            (check-equal? (string-append "\r" (esc 'e "[J")) (take))))
        (check-equal? (string-append "held\n/ " (bold "  Building") " x T") (normalize-durations (take)))))))

(test "a summary is a done line"
  (let-values ([(out take) (string-output live-caps 80 (output-options))])
    (output-summary! out "Installed" "24 libraries" 192.4)
    (check-equal? (esc 'e "[1;32m   Installed" 'e "[0m 24 libraries  3 m 12 s\n") (take))))

(test "seconds that round up to a minute print as that minute"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (output-summary! out "Built" "a" 59.94)
    (output-summary! out "Built" "b" 59.96)
    (output-summary! out "Built" "c" 119.97)
    (check-equal? "       Built a  59.9 s\n       Built b  1 m 0 s\n       Built c  2 m 0 s\n" (take))))

(test "the log callback prints warnings and worse, not information or step events"
  (let-values ([(out take) (string-output live-caps 80 (output-options))])
    (parameterize ([current-log-callback (output-log-callback out)])
      (send-log INFO "quiet")
      (send-log WARNING "disk almost full")
      (send-log ERROR "Failed x" 'STEP "fail")
      (send-log CRITICAL "on fire"))
    (check-equal?
      (string-append (esc 'e "[1;33mwarning:" 'e "[0m disk almost full\n") (esc 'e "[1;31mcritical:" 'e "[0m on fire\n"))
      (take))))

(test "the procedures refuse what they cannot use"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (for-each
      (lambda (thunk) (check (assertion-violation? (guard (c [#t c]) (thunk) #f))))
      (list
        (lambda () (make-output (open-bytevector-output-port) plain-caps (lambda () 80) (output-options)))
        (lambda () (make-output (current-error-port) 'caps (lambda () 80) (output-options)))
        (lambda () (make-output (current-error-port) plain-caps 80 (output-options)))
        (lambda () (make-output (current-error-port) plain-caps (lambda () 80) '(quiet)))
        (lambda () (call-with-step out 'Building "Built" "x" values))
        (lambda () (call-with-step 'out "Building" "Built" "x" values))
        (lambda () (call-with-step out "Building" "Built" "x" 'proc))
        (lambda () (start-step out "Building" 'Built "x"))
        (lambda () (start-step 'out "Building" "Built" "x"))
        (lambda () (finish-step! 'step))
        (lambda () (fail-step! 'step 'boom))
        (lambda () (start-progress! 'out))
        (lambda () (stop-progress! 'out))
        (lambda () (step-note! 'step "x"))
        (lambda () (output-line! out 'x))
        (lambda () (output-summary! out "Installed" "x" -1))
        (lambda () (call-with-step out "Building" "Built" "x" (lambda (step) (step-count! step 1 -1))))))
    (check (not (output? 'out)))))
