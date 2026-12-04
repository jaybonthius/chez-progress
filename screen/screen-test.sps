(import (chezscheme) (test) (ansi) (log) (progress) (progress-test-support)
  (only (ghostty) make-terminal terminal-write! terminal-resize! terminal->string terminal-close!))

(current-log-callback (lambda (message) (void)))

;; A tty's ONLCR turns each newline into a carriage return and a newline
;; before the terminal sees it; the emulator takes the bytes after that.
(define (feed! terminal text)
  (let-values ([(out take) (open-string-output-port)])
    (string-for-each
      (lambda (c) (when (char=? c #\newline) (put-char out #\return)) (put-char out c))
      text)
    (terminal-write! terminal (string->utf8 (take)))))

(define (screen-lines terminal)
  (let ([text (terminal->string terminal)])
    (if (string=? text "")
        '()
        (let loop ([start 0] [i 0] [lines '()])
          (cond
            [(= i (string-length text)) (reverse (cons (substring text start i) lines))]
            [(char=? (string-ref text i) #\newline)
             (loop (+ i 1) (+ i 1) (cons (substring text start i) lines))]
            [else (loop start (+ i 1) lines)])))))

(define (call-with-screen columns rows proc)
  (let ([terminal (make-terminal columns rows)])
    (dynamic-wind void (lambda () (proc terminal)) (lambda () (terminal-close! terminal)))))

(test "after a run the screen holds the permanent lines in order and no region rows"
  (call-with-screen 40 12
    (lambda (terminal)
      (let-values ([(out take) (string-output live-caps 40 (output-options))])
        (call-with-step out "Building" "Built" "a"
          (lambda (a)
            (step-note! a "compiling")
            (output-redraw! out)
            (feed! terminal (take))
            (call-with-step out "Testing" "Tested" "b"
              (lambda (b)
                (output-redraw! out)
                (feed! terminal (take))
                (output-line! out "a line from the program")
                (output-redraw! out)
                (feed! terminal (take))))
            (output-redraw! out)
            (feed! terminal (take))))
        (output-summary! out "Finished" "2 steps" 1.5)
        (feed! terminal (take))
        (check-equal?
          '("a line from the program" "      Tested b  T" "       Built a  T" "    Finished 2 steps  T")
          (map normalize-durations (screen-lines terminal)))))))

(define (wide-note-redraws terminal)
  (let-values ([(out take) (string-output live-caps 30 (output-options))])
    (call-with-step out "Building" "Built" "編譯"
      (lambda (a)
        (step-note! a "編譯中編譯中😀😀編譯中")
        (call-with-step out "Testing" "Tested" "テスト"
          (lambda (b)
            (do ([i 0 (+ i 1)]) ((= i 20))
              (step-note! b (format "⚠\xFE0F;⚠\xFE0F;⚠\xFE0F; ~a 中文字符串 🫠 e\x301;" i))
              (output-redraw! out)
              (feed! terminal (take))
              (check-equal? 2 (length (screen-lines terminal))))))))
    (feed! terminal (take))
    (check-equal? '("      Tested テスト  T" "       Built 編譯  T")
      (map normalize-durations (screen-lines terminal)))))

(test "a note of wide characters never wraps a region row, over 20 redraws"
  (call-with-screen 30 8 wide-note-redraws))

;; Mode 2027 makes the terminal draw a character and its emoji selector as
;; one cluster, two columns wide, as Ghostty does by default.
(test "nor with grapheme clustering on"
  (call-with-screen 30 8
    (lambda (terminal)
      (feed! terminal (esc 'e "[?2027h"))
      (wide-note-redraws terminal))))

(test "a resize to more than half the columns leaves at most one stale row per region row"
  (call-with-screen 40 12
    (lambda (terminal)
      (let* ([columns 40]
             [out-port-and-take (call-with-values open-string-output-port cons)]
             [out (make-output (car out-port-and-take) live-caps (lambda () columns) (output-options))]
             [take (cdr out-port-and-take)])
        (call-with-step out "Building" "Built" "first library"
          (lambda (a)
            (step-note! a "a note that fills the row")
            (call-with-step out "Building" "Built" "second library"
              (lambda (b)
                (step-note! b "another long note here")
                (output-redraw! out)
                (feed! terminal (take))
                (check-equal? 2 (length (screen-lines terminal)))
                (set! columns 24)
                (terminal-resize! terminal 24 12)
                (output-redraw! out)
                (feed! terminal (take))
                (check (<= (length (screen-lines terminal)) (+ 2 2)))))))))))
