# chez-progress

Progress output for command-line programs in threaded Chez Scheme 10.4.1 on Linux and macOS: a line per finished step, with its verb right-aligned as Cargo prints them, and on a terminal a live region of the steps still running, redrawn from a thread; elsewhere, plain lines. Steps are also sent as [SRFI 215](https://srfi.schemers.org/srfi-215/) log messages.

```scheme
(import (chezscheme) (progress))

(define libs '("chez-json" "chez-ansi" "chez-log"))

(define (build lib note)
  (do ([i 1 (+ i 1)]) ((> i 4))
    (note (format "compiling ~a/part~a.sls" lib i))
    (sleep (make-time 'time-duration 300000000 0))))

(define out (make-output))
(define start (current-time 'time-monotonic))
(call-with-progress out
  (lambda ()
    (for-each
      (lambda (lib)
        (call-with-step out "Building" "Built" lib
          (lambda (step)
            (build lib (lambda (line) (step-note! step line))))))
      libs)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (output-summary! out "Installed" (format "~a libraries" (length libs))
        (+ (time-second d) (/ (time-nanosecond d) 1e9))))))
```

```
       Built chez-json  1.2 s
       Built chez-ansi  1.2 s
⠹   Building chez-log 0.5 s compiling chez-log/part2.sls
```

| Form | What it does |
|---|---|
| `(make-output)` | an output on standard error, with `(ansi)`'s `detect-capabilities` and `terminal-width` for descriptor 2, plain when `CI` is set |
| `(make-output port caps width options)` | an output on a textual port, with capabilities from `(ansi)`, a procedure of no arguments giving the width in columns, read at each draw, and `(output-options)`: `quiet` prints only failure reports, summaries and lines the program prints, and on a terminal still draws the region; `plain` never draws a live region. Cargo's and uv's `-q` is `(output-options quiet plain)` |
| `(output-live? out)` | whether the output draws a live region: its capabilities are interactive and it is not `plain`. Decided when it is made, and turned off if its redrawing thread fails, which prints the condition once |
| `(call-with-progress out thunk)` | calls `thunk` while a thread redraws the region, first after 500 ms, then every 200 ms; whole lines written meanwhile to `current-error-port`, and to `current-output-port` when descriptor 1 is a terminal, are printed above the region, in this thread and the threads it forks, each thread's lines kept whole. At the end it prints what is left of a line and erases the region. On a plain output it only calls `thunk` |
| `(start-progress! out)`, `(stop-progress! out)` | the same as `call-with-progress`, for a program whose work leaves and re-enters its dynamic extent, such as one run by green threads or an event loop: the first starts the thread that redraws the region, and the second stops it and erases the region, without redirecting the ports. `start-progress!` on an output already showing progress is an error; `stop-progress!` on one showing none does nothing, so it may also run in an exit handler. Both do nothing on a plain output |
| `(call-with-step out verb done-verb subject proc)` | calls `proc` with a step and returns what it returns. A plain output prints `verb subject` first; the region shows the step while it runs; then `done-verb subject` and the seconds. If `proc` raises, it prints `Failed subject`, the step's last 20 notes and its log path, and the condition goes on to the caller's handlers unchanged; a warning passes through. A step left any other way leaves the region and prints nothing |
| `(start-step out verb done-verb subject)` | starts a step and returns it, as `call-with-step` does before calling `proc`; it shows until it is ended |
| `(finish-step! step)`, `(fail-step! step raised)` | end a started step as `call-with-step` does when `proc` returns or raises `raised`. Ending a step that has ended is an error; `call-with-step` leaves alone a step its `proc` ended |
| `(step-note! step text)` | the step's latest line of output, shown dim in its row; escape sequences are removed and control characters become spaces |
| `(step-count! step done total)` | shows `done/total` in the step's row |
| `(step-log-path! step path)` | the file its full output went to, printed after a failure |
| `(output-line! out text)` | prints a line above the region |
| `(output-summary! out verb text seconds)` | prints a line as a finished step's, also when quiet |
| `(output-redraw! out)` | draws the region now |
| `(call-with-output-suspended out thunk)` | erases the region and calls `thunk`, as for a prompt, with the error and output ports `call-with-progress` replaced; lines printed meanwhile wait until it returns. Steps in other threads go on |
| `(output-log-callback out)` | a SRFI 215 callback that prints messages of severity `WARNING` or worse above the region, as `warning: message`; it skips this library's step messages, which are printed already |

Each step sends `INFO` messages with `STEP` `start` and `finish`, or `ERROR` with `STEP` `fail` and the raised `CONDITION`, and `SUBJECT`, `SECONDS` and `LOG`, through `(log)`'s `current-log-callback`, never while the output is locked, so a callback may print through the same output.

Region rows are cut one column short of the width, so none wraps. A terminal made narrower while the region shows keeps its old rows, rewrapped: a row wrapped into n screen rows leaves n − 1 stale rows above the redrawn region, so one per row while the new width is more than half the old. The region needs as many screen rows as steps run at once.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
make SCHEME=/path/to/chez-10.4.1/scheme screen-deps screen-test
```

It needs [chez-ansi](https://github.com/jaybonthius/chez-ansi) and [chez-log](https://github.com/jaybonthius/chez-log), found beside this library or at `ANSI_DIR` and `LOG_DIR`; building compiles them into their own `build/obj`. The tests need [chez-test](https://github.com/jaybonthius/chez-test) at `TEST_DIR`. `screen-test` replays the bytes written into a terminal emulator, [chez-libghostty](https://github.com/jaybonthius/chez-libghostty) at `GHOSTTY_DIR`, which needs Zig 0.16 to build. Programs import `(progress)` with `--libdirs /path/to/chez-progress/src::/path/to/chez-progress/build/obj/src` and the two libraries' folders. `CAP` prefixes every build and test process.
