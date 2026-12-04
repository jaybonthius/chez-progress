(import (chezscheme) (test) (ansi) (log) (progress) (progress-test-support))

(current-log-callback (lambda (message) (void)))

(define (contains? part text) (> (count-occurrences part text) 0))

(test "while live, whole lines written to the error port, by any thread, are printed above the region"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (let ([before (current-error-port)] [inside #f] [suspended #f])
      (call-with-progress out
        (lambda ()
          (set! inside (current-error-port))
          (display "hello from display\n" (current-error-port))
          (thread-join (fork-thread (lambda () (fprintf (current-error-port) "from a thread ~a\n" 1))))
          (call-with-output-suspended out (lambda () (set! suspended (current-error-port))))
          (display "partial" (current-error-port))))
      (check (not (eq? before inside)))
      (check (eq? before suspended))
      (check (eq? before (current-error-port)))
      (let ([text (take)])
        (check (contains? "hello from display\n" text))
        (check (contains? "from a thread 1\n" text))
        (check (contains? "partial\n" text))))))

(test "lines written in pieces by eight threads at once arrive whole, each thread's in order"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (call-with-progress out
      (lambda ()
        (for-each thread-join
          (map (lambda (t)
                 (fork-thread
                   (lambda ()
                     (do ([i 0 (+ i 1)]) ((= i 1000))
                       (fprintf (current-error-port) "thread ~a line ~a end\n" t i)))))
               (iota 8)))))
    (let ([next (make-vector 8 0)] [bad 0])
      (let loop ([lines (let split ([text (strip-sequences (take))] [start 0] [i 0] [acc '()])
                          (cond
                            [(= i (string-length text)) (reverse acc)]
                            [(char=? (string-ref text i) #\newline)
                             (split text (+ i 1) (+ i 1) (cons (substring text start i) acc))]
                            [else (split text start (+ i 1) acc)]))])
        (unless (null? lines)
          (let* ([p (open-string-input-port (car lines))]
                 [words (let read-all ([acc '()]) (let ([d (get-datum p)]) (if (eof-object? d) (reverse acc) (read-all (cons d acc)))))])
            (if (and (= (length words) 5) (eq? (car words) 'thread) (eq? (list-ref words 4) 'end)
                     (fixnum? (cadr words)) (< -1 (cadr words) 8)
                     (eqv? (list-ref words 3) (vector-ref next (cadr words))))
                (vector-set! next (cadr words) (+ 1 (vector-ref next (cadr words))))
                (set! bad (+ bad 1))))
          (loop (cdr lines))))
      (check-equal? 0 bad)
      (check-equal? (make-vector 8 1000) next))))

(test "a plain output leaves the ports alone"
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (let ([before (current-error-port)])
      (check-equal? 'result
        (call-with-progress out (lambda () (check (eq? before (current-error-port))) 'result))))))

(test "one output shows one progress at a time"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (let ([c (call-with-progress out (lambda () (guard (c [#t c]) (call-with-progress out void) #f)))])
      (check (assertion-violation? c)))
    (check-equal? 'again (call-with-progress out (lambda () 'again)))))

(test "start-progress! redraws the region from a thread until stop-progress!, a call of its own, erases it"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (start-progress! out)
    (let ([step (start-step out "Building" "Built" "x")] [text ""])
      (let wait ()
        (set! text (string-append text (take)))
        (unless (contains? "Building" text)
          (sleep (make-time 'time-duration 10000000 0))
          (wait)))
      (stop-progress! out)
      (stop-progress! out)
      (set! text (string-append text (take)))
      (check (string=? (string-append "\r" (esc 'e "[J"))
                       (substring text (- (string-length text) 4) (string-length text))))
      (finish-step! step)
      (check-equal? "       Built x  T\n" (normalize-durations (strip-sequences (take)))))))

(test "start-progress! refuses an output already showing progress, and does nothing on a plain one"
  (let-values ([(out take) (string-output ascii-live-caps 80 (output-options))])
    (start-progress! out)
    (check (assertion-violation? (guard (c [#t c]) (start-progress! out) #f)))
    (check (assertion-violation? (guard (c [#t c]) (call-with-progress out void) #f)))
    (stop-progress! out)
    (check-equal? 'again (call-with-progress out (lambda () 'again))))
  (let-values ([(out take) (string-output plain-caps 80 (output-options))])
    (start-progress! out)
    (start-progress! out)
    (stop-progress! out)
    (check-equal? "" (take))))

(test "a ticker that fails turns the output plain and reports the condition once"
  (let-values ([(port take) (open-string-output-port)])
    (let ([out (make-output port ascii-live-caps
                 (lambda () (raise (condition (make-error) (make-who-condition 'width) (make-message-condition "no terminal"))))
                 (output-options))])
      (call-with-progress out
        (lambda ()
          (call-with-step out "Building" "Built" "x"
            (lambda (step)
              (let wait ()
                (when (output-live? out)
                  (sleep (make-time 'time-duration 10000000 0))
                  (wait)))))))
      (let ([text (take)])
        (check-equal? 1 (count-occurrences "Exception in width: no terminal" text))
        (check (contains? "       Built x  " (strip-sequences text)))))))

(test "four threads of 50 steps of 100 notes, drawing as the ticker does: 200 done lines, no condition"
  (let-values ([(out take) (string-output live-caps 60 (output-options))])
    (let ([failures '()] [mutex (make-mutex)])
      (call-with-progress out
        (lambda ()
          (for-each thread-join
            (map (lambda (t)
                   (fork-thread
                     (lambda ()
                       (guard (c [#t (with-mutex mutex (set! failures (cons c failures)))])
                         (do ([s 0 (+ s 1)]) ((= s 50))
                           (call-with-step out "Building" "Built" (format "thread ~a step ~a" t s)
                             (lambda (step)
                               (do ([n 0 (+ n 1)]) ((= n 100))
                                 (step-count! step n 100)
                                 (step-note! step (format "note ~a 編譯 😀" n))
                                 (when (= 0 (mod n 10)) (output-redraw! out))))))))))
                 (iota 4)))))
      (check-equal? '() failures)
      (let ([text (strip-sequences (take))])
        (check-equal? 200 (count-occurrences "       Built thread " text))
        (check (not (contains? "Building" (substring text (- (string-length text) 40) (string-length text)))))))))
