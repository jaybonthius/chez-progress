(library (progress)
  (export
    make-output output? output-live?
    output-option output-options
    call-with-progress start-progress! stop-progress!
    call-with-step start-step finish-step! fail-step!
    step-note! step-count! step-log-path!
    output-line! output-summary!
    output-redraw!
    call-with-output-suspended
    output-log-callback)
  (import (chezscheme) (ansi) (log))

  (define-enumeration output-option (quiet plain) output-options)

  (define-record-type (output %make-output output?)
    (nongenerative) (sealed #t)
    (fields port caps width quiet? mutex
      (mutable drawing?)
      (mutable steps)
      (mutable rows)
      (mutable shown?)
      (mutable suspended)
      (mutable queued)
      (mutable frame)
      (mutable ticker)
      (mutable unredirected)))

  (define-record-type (step %make-step step?)
    (nongenerative) (sealed #t)
    (fields output verb done-verb subject start
      (mutable note)
      (mutable notes)
      (mutable done)
      (mutable total)
      (mutable log-path)
      (mutable ended?)))

  (define-record-type ticker
    (nongenerative) (sealed #t)
    (fields wake (mutable thread) (mutable stopped?)))

  (define (check-output who out)
    (unless (output? out) (assertion-violation who "not an output" out)))

  (define (check-step who step)
    (unless (step? step) (assertion-violation who "not a step" step)))

  (define (check-string who x)
    (unless (string? x) (assertion-violation who "not a string" x)))

  (define (check-procedure who x)
    (unless (procedure? x) (assertion-violation who "not a procedure" x)))

  (define (non-empty-environment-value name)
    (let ([value (getenv name)])
      (and value (not (string=? value "")) value)))

  (define make-output
    (case-lambda
      [()
       (make-output (console-error-port) (detect-capabilities 2) (lambda () (terminal-width 2))
         (if (non-empty-environment-value "CI") (output-options plain) (output-options)))]
      [(port caps width options)
       (define who 'make-output)
       (unless (and (output-port? port) (textual-port? port))
         (assertion-violation who "not a textual output port" port))
       (unless (capabilities? caps) (assertion-violation who "not capabilities" caps))
       (check-procedure who width)
       (unless (and (enum-set? options) (enum-set-subset? options (enum-set-universe (output-options))))
         (assertion-violation who "not a set of output options" options))
       (%make-output port caps width (enum-set-member? 'quiet options) (make-mutex)
         (and (capabilities-interactive? caps) (not (enum-set-member? 'plain options)))
         '() 0 #f 0 '() 0 #f #f)]))

  (define (output-live? out)
    (check-output 'output-live? out)
    (output-drawing? out))

  (define active-style (make-style (color-name cyan) #f (text-attributes bold)))
  (define done-style (make-style (color-name green) #f (text-attributes bold)))
  (define failed-style (make-style (color-name red) #f (text-attributes bold)))
  (define warning-style (make-style (color-name yellow) #f (text-attributes bold)))
  (define label-style (make-style #f #f (text-attributes bold)))
  (define note-style (make-style #f #f (text-attributes dim)))

  (define unicode-spinner '#("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"))
  (define ascii-spinner '#("|" "/" "-" "\\"))

  ;; A child's escape sequences or control characters in a live line would
  ;; move the cursor the region's row count does not know of.
  (define (clean text)
    (let ([text (string-copy (strip-sequences text))])
      (do ([i 0 (fx+ i 1)]) ((fx= i (string-length text)) text)
        (when (eq? 'Cc (char-general-category (string-ref text i)))
          (string-set! text i #\space)))))

  (define (pad-left text columns)
    (let ([width (visible-width text)])
      (if (fx< width columns)
          (string-append (make-string (fx- columns width) #\space) text)
          text)))

  (define (format-seconds seconds)
    (let ([tenths (exact (round (* seconds 10)))])
      (if (< tenths 600)
          (format "~d.~d s" (quotient tenths 10) (remainder tenths 10))
          (let ([whole (quotient tenths 10)])
            (format "~d m ~d s" (quotient whole 60) (remainder whole 60))))))

  (define (now) (current-time 'time-monotonic))

  (define (seconds-since start)
    (let ([d (time-difference (now) start)])
      (+ (time-second d) (/ (time-nanosecond d) 1e9))))

  (define (status-line out style verb text)
    (string-append (paint (output-caps out) style (pad-left verb 12)) " " text))

  (define (start-line step)
    (status-line (step-output step) active-style (step-verb step) (step-subject step)))

  (define (done-line step seconds)
    (status-line (step-output step) done-style (step-done-verb step)
      (string-append (step-subject step) "  " (format-seconds seconds))))

  (define (failure-lines step seconds)
    (let ([out (step-output step)])
      (append
        (list (status-line out failed-style "Failed"
                (string-append (step-subject step) "  " (format-seconds seconds))))
        (reverse (step-notes step))
        (if (step-log-path step)
            (list (status-line out label-style "Log" (step-log-path step)))
            '()))))

  (define (region-line out step frame)
    (let ([caps (output-caps out)])
      (string-append
        (let ([frames (if (capabilities-unicode? caps) unicode-spinner ascii-spinner)])
          (vector-ref frames (fxmodulo frame (vector-length frames))))
        " "
        (paint caps active-style (pad-left (step-verb step) 10))
        " "
        (step-subject step)
        (if (step-total step) (format " ~a/~a" (step-done step) (step-total step)) "")
        " "
        (format-seconds (seconds-since (step-start step)))
        (if (step-note step) (string-append " " (paint caps note-style (step-note step))) ""))))

  ;; Every procedure from here to write-lines! runs with the output's
  ;; mutex held.

  ;; A line cut one column short of the width never wraps, so the rows
  ;; drawn are the rows to move back over.
  (define (region-lines out)
    (let ([width ((output-width out))])
      (unless (and (fixnum? width) (fx> width 0))
        (assertion-violation 'output-redraw! "the width procedure returned no width" width))
      (let ([ellipsis (if (capabilities-unicode? (output-caps out)) "…" "...")]
            [frame (output-frame out)])
        (map (lambda (step) (truncate-to-width (region-line out step frame) (fx- width 1) ellipsis))
             (output-steps out)))))

  ;; The cursor rests at the end of the region's last row, so a region
  ;; that ends leaves no blank row.
  (define (erase-sequence out)
    (let ([rows (output-rows out)])
      (if (fx= rows 0)
          ""
          (string-append carriage-return (cursor-up (fx- rows 1)) erase-below))))

  (define (draw! out lines tick?)
    (let ([show? (or tick? (output-shown? out))])
      (when (or show? (pair? lines))
        (let ([port (output-port out)])
          (put-string port
            (call-with-string-output-port
              (lambda (p)
                (put-string p (erase-sequence out))
                (for-each (lambda (line) (put-string p line) (newline p)) lines)
                (output-rows-set! out 0)
                (when show?
                  (let ([region (region-lines out)])
                    (unless (null? region)
                      (put-string p (car region))
                      (for-each (lambda (line) (newline p) (put-string p line)) (cdr region)))
                    (output-rows-set! out (length region)))))))
          (flush-output-port port)
          (when show? (output-shown?-set! out #t))
          (when tick? (output-frame-set! out (fx+ (output-frame out) 1)))))))

  (define (erase-region! out)
    (unless (fx= (output-rows out) 0)
      (put-string (output-port out) (erase-sequence out))
      (flush-output-port (output-port out))
      (output-rows-set! out 0)))

  (define (write-lines! out lines)
    (cond
      [(fx> (output-suspended out) 0)
       (output-queued-set! out (append (reverse lines) (output-queued out)))]
      [(output-drawing? out) (draw! out lines #f)]
      [(pair? lines)
       (let ([port (output-port out)])
         (for-each (lambda (line) (put-string port line) (newline port)) lines)
         (flush-output-port port))]))

  (define (output-redraw! out)
    (check-output 'output-redraw! out)
    (with-mutex (output-mutex out)
      (when (and (output-drawing? out) (fx= (output-suspended out) 0))
        (draw! out '() #t))))

  (define (output-line! out text)
    (check-output 'output-line! out)
    (check-string 'output-line! text)
    (with-mutex (output-mutex out)
      (write-lines! out (list text))))

  (define (output-summary! out verb text seconds)
    (define who 'output-summary!)
    (check-output who out)
    (check-string who verb)
    (check-string who text)
    (unless (and (real? seconds) (>= seconds 0)) (assertion-violation who "not a number of seconds" seconds))
    (with-mutex (output-mutex out)
      (write-lines! out (list (status-line out done-style verb (string-append text "  " (format-seconds seconds)))))))

  (define note-limit 20)

  (define (step-note! step text)
    (check-step 'step-note! step)
    (check-string 'step-note! text)
    (let ([note (clean text)] [out (step-output step)])
      (with-mutex (output-mutex out)
        (step-note-set! step note)
        (step-notes-set! step
          (let ([notes (cons note (step-notes step))])
            (if (fx> (length notes) note-limit) (list-head notes note-limit) notes))))))

  (define (step-count! step done total)
    (define who 'step-count!)
    (check-step who step)
    (unless (and (fixnum? done) (fx>= done 0)) (assertion-violation who "not a count" done))
    (unless (and (fixnum? total) (fx>= total 0)) (assertion-violation who "not a count" total))
    (with-mutex (output-mutex (step-output step))
      (step-done-set! step done)
      (step-total-set! step total)))

  (define (step-log-path! step path)
    (check-step 'step-log-path! step)
    (check-string 'step-log-path! path)
    (with-mutex (output-mutex (step-output step))
      (step-log-path-set! step path)))

  (define (seconds-field seconds) (format "~,3f" seconds))

  ;; Events are sent with the mutex released: a log callback may print
  ;; through this output.
  (define (end-step! step ending raised)
    (let ([out (step-output step)] [seconds (seconds-since (step-start step))])
      (let-values ([(ended? log-path)
                    (with-mutex (output-mutex out)
                      (if (step-ended? step)
                          (values #f #f)
                          (begin
                            (step-ended?-set! step #t)
                            (output-steps-set! out (remq step (output-steps out)))
                            (write-lines! out
                              (case ending
                                [(finish) (if (output-quiet? out) '() (list (done-line step seconds)))]
                                [(fail) (failure-lines step seconds)]
                                [else '()]))
                            (values #t (step-log-path step)))))])
        (when ended?
          (case ending
            [(finish)
             (send-log INFO (string-append (step-done-verb step) " " (step-subject step))
               'STEP "finish" 'SUBJECT (step-subject step) 'SECONDS (seconds-field seconds) 'LOG log-path)]
            [(fail)
             (send-log ERROR (string-append "Failed " (step-subject step))
               'STEP "fail" 'SUBJECT (step-subject step) 'SECONDS (seconds-field seconds) 'LOG log-path
               'CONDITION raised)]))
        ended?)))

  (define (open-step who out verb done-verb subject)
    (check-output who out)
    (check-string who verb)
    (check-string who done-verb)
    (check-string who subject)
    (let ([step (%make-step out (clean verb) (clean done-verb) (clean subject) (now) #f '() #f #f #f #f)])
      (with-mutex (output-mutex out)
        (output-steps-set! out (append (output-steps out) (list step)))
        (unless (or (output-drawing? out) (output-quiet? out))
          (write-lines! out (list (start-line step)))))
      (send-log INFO (string-append (step-verb step) " " (step-subject step))
        'STEP "start" 'SUBJECT (step-subject step))
      step))

  (define (start-step out verb done-verb subject)
    (open-step 'start-step out verb done-verb subject))

  (define (finish-step! step)
    (check-step 'finish-step! step)
    (unless (end-step! step 'finish #f)
      (assertion-violation 'finish-step! "the step has ended" step)))

  (define (fail-step! step raised)
    (check-step 'fail-step! step)
    (unless (end-step! step 'fail raised)
      (assertion-violation 'fail-step! "the step has ended" step)))

  ;; A guard would catch the raise and take the caller's continuation; the
  ;; handler only records it and passes it on, so the caller's own handlers
  ;; see the same condition, and a warning passes untouched. A guard with no
  ;; clause for the condition re-enters the body to raise it again, so the
  ;; winder runs again, after the step has ended.
  (define (call-with-step out verb done-verb subject proc)
    (check-procedure 'call-with-step proc)
    (let ([step (open-step 'call-with-step out verb done-verb subject)] [returned? #f] [failure #f])
      (dynamic-wind
        void
        (lambda ()
          (call-with-values
            (lambda ()
              (with-exception-handler
                (lambda (c)
                  (unless (and (condition? c) (not (serious-condition? c)))
                    (set! failure (list c)))
                  (raise-continuable c))
                (lambda () (proc step))))
            (lambda results
              (set! returned? #t)
              (apply values results))))
        (lambda ()
          (cond
            [returned? (end-step! step 'finish #f)]
            [failure (end-step! step 'fail (car failure))]
            [else (end-step! step 'leave #f)])))))

  (define first-draw (make-time 'time-duration 500000000 0))
  (define tick (make-time 'time-duration 200000000 0))

  (define (later duration) (add-duration (now) duration))

  (define (ticker-failed! out c)
    (with-mutex (output-mutex out)
      (output-drawing?-set! out #f)
      (guard (e [(i/o-error? e) (void)])
        (let ([port (output-port out)])
          (erase-region! out)
          (display-condition c port)
          (newline port)
          (flush-output-port port)))))

  ;; A thread that ends on an error says nothing, and a stopped ticker
  ;; would leave a frozen region; the output turns plain instead.
  (define (run-ticker out ticker)
    (guard (c [#t (ticker-failed! out c)])
      (with-mutex (output-mutex out)
        (let loop ([deadline (later first-draw)])
          (unless (ticker-stopped? ticker)
            (let ([t (now)])
              (cond
                [(time<? t deadline)
                 (condition-wait (ticker-wake ticker) (output-mutex out) (time-difference deadline t))
                 (loop deadline)]
                [else
                 (when (fx= (output-suspended out) 0)
                   (draw! out '() #t))
                 (loop (later tick))])))))))

  ;; Writes from other code would land inside the region; while it is live,
  ;; whole lines written to these ports are printed above it instead. The
  ;; port has no buffer and takes a lock, as the console ports do, since
  ;; every thread forked inside shares it; each thread's unfinished line is
  ;; kept apart, since a write such as fprintf arrives in pieces.
  (define (make-line-port out name)
    (let ([mutex (make-mutex)] [pending (make-eqv-hashtable)])
      (define (thread-pending)
        (let ([id (get-thread-id)])
          (or (hashtable-ref pending id #f)
              (let-values ([(port take) (open-string-output-port)])
                (let ([entry (cons port take)])
                  (hashtable-set! pending id entry)
                  entry)))))
      (define (put! s count)
        (let* ([entry (thread-pending)] [port (car entry)] [take (cdr entry)])
          (let loop ([i 0] [from 0])
            (cond
              [(fx= i count) (put-string port s from (fx- i from))]
              [(char=? (string-ref s i) #\newline)
               (put-string port s from (fx- i from))
               (output-line! out (take))
               (loop (fx+ i 1) (fx+ i 1))]
              [else (loop (fx+ i 1) from)]))))
      (values
        (make-output-port
          (lambda (message . arguments)
            (with-mutex mutex
              (case message
                [(write-char) (put! (string (car arguments)) 1)]
                [(block-write) (put! (cadr arguments) (caddr arguments))]
                [(flush-output-port clear-output-port close-port) (void)]
                [(port-name) name]
                [else (assertion-violation name "operation not supported" message)])))
          "")
        (lambda ()
          (with-mutex mutex
            (let-values ([(ids entries) (hashtable-entries pending)])
              (vector-for-each
                (lambda (entry)
                  (let ([rest ((cdr entry))])
                    (unless (string=? rest "") (output-line! out rest))))
                entries))
            (hashtable-clear! pending))))))

  (define (begin-progress! who out)
    (with-mutex (output-mutex out)
      (when (output-ticker out) (assertion-violation who "already showing progress" out))
      (let ([ticker (make-ticker (make-condition) #f #f)])
        (output-ticker-set! out ticker)
        (ticker-thread-set! ticker (fork-thread (lambda () (run-ticker out ticker)))))))

  (define (start-progress! out)
    (check-output 'start-progress! out)
    (when (output-drawing? out)
      (begin-progress! 'start-progress! out)))

  ;; The region is erased only once the ticker has ended, so no frame is
  ;; drawn after it.
  (define (stop-progress! out)
    (check-output 'stop-progress! out)
    (let ([ticker (with-mutex (output-mutex out)
                    (let ([ticker (output-ticker out)])
                      (when ticker
                        (output-ticker-set! out #f)
                        (ticker-stopped?-set! ticker #t)
                        (condition-signal (ticker-wake ticker)))
                      ticker))])
      (when ticker
        (thread-join (ticker-thread ticker))
        (with-mutex (output-mutex out)
          (erase-region! out)
          (output-shown?-set! out #f)))))

  (define (call-with-progress out thunk)
    (define who 'call-with-progress)
    (check-output who out)
    (check-procedure who thunk)
    (if (not (output-drawing? out))
        (thunk)
        (let ([mutex (output-mutex out)] [finished? #f])
          (begin-progress! who out)
          (with-mutex mutex
            (output-unredirected-set! out (cons (current-error-port) (current-output-port))))
          (let-values ([(stderr-lines flush-stderr) (make-line-port out "progress error")]
                       [(stdout-lines flush-stdout)
                        (if (tty? 1) (make-line-port out "progress output") (values (current-output-port) void))])
            (dynamic-wind
              void
              (lambda ()
                (parameterize ([current-error-port stderr-lines] [current-output-port stdout-lines])
                  (thunk)))
              (lambda ()
                (unless finished?
                  (set! finished? #t)
                  (flush-stderr)
                  (flush-stdout)
                  (with-mutex mutex (output-unredirected-set! out #f))
                  (stop-progress! out))))))))

  (define (call-with-output-suspended out thunk)
    (define who 'call-with-output-suspended)
    (check-output who out)
    (check-procedure who thunk)
    (let ([mutex (output-mutex out)])
      (dynamic-wind
        (lambda ()
          (with-mutex mutex
            (erase-region! out)
            (output-suspended-set! out (fx+ (output-suspended out) 1))))
        (lambda ()
          (let ([ports (with-mutex mutex (output-unredirected out))])
            (if ports
                (parameterize ([current-error-port (car ports)] [current-output-port (cdr ports)])
                  (thunk))
                (thunk))))
        (lambda ()
          (with-mutex mutex
            (output-suspended-set! out (fx- (output-suspended out) 1))
            (when (fx= (output-suspended out) 0)
              (let ([lines (reverse (output-queued out))])
                (output-queued-set! out '())
                (write-lines! out lines))))))))

  ;; Step events are already on the screen as step lines.
  (define (output-log-callback out)
    (check-output 'output-log-callback out)
    (lambda (message)
      (let ([severity (log-message-ref message 'SEVERITY)])
        (when (and (fx<= severity WARNING) (not (log-message-ref message 'STEP)))
          (let ([line (string-append
                        (paint (output-caps out) (if (fx= severity WARNING) warning-style failed-style)
                          (string-append (severity-name severity) ":"))
                        " "
                        (log-message-ref message 'MESSAGE ""))])
            (with-mutex (output-mutex out)
              (write-lines! out (list line)))))))))
