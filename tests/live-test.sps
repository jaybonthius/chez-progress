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
