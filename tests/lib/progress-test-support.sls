(library (progress-test-support)
  (export live-caps plain-caps ascii-live-caps string-output esc normalize-durations count-occurrences)
  (import (chezscheme) (ansi) (progress))

  (define live-caps (make-capabilities (color-depth ansi16) (terminal-features interactive unicode)))
  (define ascii-live-caps (make-capabilities (color-depth none) (terminal-features interactive)))
  (define plain-caps (make-capabilities (color-depth none) (terminal-features)))

  (define (string-output caps width options)
    (let-values ([(port take) (open-string-output-port)])
      (values (make-output port caps (lambda () width) options) take)))

  (define (esc . parts)
    (apply string-append (map (lambda (p) (if (string? p) p (string #\esc))) parts)))

  ;; Elapsed times depend on the clock; tests compare everything else.
  (define (normalize-durations text)
    (let ([n (string-length text)])
      (define (digits-end i)
        (let loop ([i i]) (if (and (< i n) (char-numeric? (string-ref text i))) (loop (+ i 1)) i)))
      (define (at? i s)
        (and (<= (+ i (string-length s)) n) (string=? s (substring text i (+ i (string-length s))))))
      (define (duration-end i)
        (let ([j (digits-end i)])
          (and (> j i)
               (cond
                 [(and (at? j ".") (< (+ j 1) n) (char-numeric? (string-ref text (+ j 1))) (at? (+ j 2) " s"))
                  (+ j 4)]
                 [(at? j " m ")
                  (let ([k (digits-end (+ j 3))])
                    (and (> k (+ j 3)) (at? k " s") (+ k 2)))]
                 [else #f]))))
      (let-values ([(out take) (open-string-output-port)])
        (let loop ([i 0])
          (cond
            [(= i n) (take)]
            [(and (char-numeric? (string-ref text i))
                  (or (= i 0) (not (char-numeric? (string-ref text (- i 1)))))
                  (duration-end i))
             => (lambda (end) (put-string out "T") (loop end))]
            [else (put-char out (string-ref text i)) (loop (+ i 1))])))))

  (define (count-occurrences part text)
    (let ([k (string-length part)] [n (string-length text)])
      (let loop ([i 0] [count 0])
        (cond
          [(> (+ i k) n) count]
          [(string=? part (substring text i (+ i k))) (loop (+ i k) (+ count 1))]
          [else (loop (+ i 1) count)])))))
