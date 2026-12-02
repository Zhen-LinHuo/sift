#!/usr/bin/env -S guile --no-auto-compile -s
!#
;; sift --- record the README's demo GIF
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; assets/sift-lint-format.gif is not drawn by hand: this file records it.  It
;; starts a private X server, runs the two halves of the demo on it -- kgx
;; running `assets/demo/scene-terminal.sh', then Emacs running
;; `assets/demo/scene-emacs.el' -- samples the screen while each one plays, and
;; hands the frames to ffmpeg with a palette of their own.
;;
;; The demo file is `assets/demo/report.scm', copied into a scratch directory
;; before each scene, so the scenes always start from the same text and the GIF
;; says what the checkout can do today: the recording is a consequence of the
;; commands, not a picture of them.
;;
;; What it needs: Xvfb, ImageMagick's `import', ffmpeg, `kgx' (GNOME Console,
;; which draws without a GPU) and Emacs with the checkout's `emacs/sift.el'.
;; `make-demo.scm' says which one is missing rather than recording half a demo.
;;
;; Usage: assets/demo/make-demo.scm [OUTPUT.gif]

;;; Code:

(use-modules (ice-9 format)
             (ice-9 popen)
             (ice-9 rdelim)
             (ice-9 textual-ports)
             (srfi srfi-1)
             (srfi srfi-13))

;; The frame the demo is recorded on, in pixels, and the strip kgx draws its
;; header bar in.  The Emacs scene is placed below that strip, so one crop
;; takes the terminal's chrome off every frame of the recording and leaves the
;; editor's own mode line where a reader expects it.
(define recording-width 1600)
(define recording-height 900)
(define header-height 100)

;; The GIF is smaller than the recording: the frames are taken at twice the
;; size a page shows them at, then scaled down, which is what makes the text
;; crisp rather than merely small.
(define output-width 1000)
(define output-fps 8)
(define recording-timeout 90)

;; ---- Talking to the shell --------------------------------------------------

(define (say template . arguments)
  (format #t "~a~%" (apply format #f template arguments)))

(define (sh command)
  "Run COMMAND, and return its exit status."
  (system command))

(define (capture command)
  "Run COMMAND and return its standard output, without the final newline."
  (let* ((port (open-input-pipe command))
         (out (get-string-all port)))
    (close-pipe port)
    (string-trim-right out #\newline)))

(define (installed? program)
  (zero? (sh (format #f "command -v ~a >/dev/null" program))))

(define (pause seconds)
  "Sleep for SECONDS, which `sleep' only takes whole ones of."
  (usleep (inexact->exact (round (* seconds 1000000)))))

(define (clock)
  "Return the process's own wall clock, in seconds."
  (/ (get-internal-real-time) 1.0 internal-time-units-per-second))

(define (spawn command log)
  "Start COMMAND in the background, its output in LOG, and return its pid.

The child's output goes to a file rather than to the pipe: a pipe held open by
a process that outlives the shell is a `close-pipe' that waits for the demo to
finish before the recording starts."
  (let* ((port (open-input-pipe
                (format #f "~a >~a 2>&1 & echo $!" command log)))
         (pid (string->number (string-trim-both (read-line port)))))
    (close-pipe port)
    pid))

(define (stop pid)
  (when (and pid (integer? pid))
    (sh (format #f "kill -9 ~a 2>/dev/null" pid))))

(define (wait-for-socket display)
  (let loop ((looks 100))
    (cond
      [(file-exists? (format #f "/tmp/.X11-unix/X~a" display)) #t]
      [(zero? looks) (error "the X server did not start")]
      [else (pause 0.1) (loop (- looks 1))])))

(define (free-display)
  "Return a display number nothing is answering on."
  (let loop ((number 90))
    (if (file-exists? (format #f "/tmp/.X11-unix/X~a" number))
      (loop (+ number 1))
      number)))

;; ---- Recording -------------------------------------------------------------

(define (copy-demo-source! demo work)
  (let ((target (format #f "~a/report.scm" work)))
    (when (file-exists? target) (delete-file target))
    (copy-file (format #f "~a/report.scm" demo) target))
  (let ((done (format #f "~a/.scene-done" work)))
    (when (file-exists? done) (delete-file done))))

(define (scene-done? work)
  (file-exists? (format #f "~a/.scene-done" work)))

(define (sample-until-done! directory prefix work)
  "Sample the screen into DIRECTORY until the scene writes its sentinel.

Each frame is remembered with the second it was taken at, because `import' does
not keep time: the sampler takes what it can get and the encoder is what puts
the frames back on the clock."
  (let ((start (clock)))
    (let loop ((index 0) (frames '()))
      (let ((path (format #f "~a/~a-~5,'0d.png" directory prefix index)))
        (sh (format #f "import -window root '~a'" path))
        (let ((sampled (cons (cons (- (clock) start) path) frames)))
          (cond
            [(scene-done? work) (reverse sampled)]
            [(> (- (clock) start) recording-timeout)
             (say "scene ~a: sampled ~a frames before the timeout" prefix
                  (length sampled))
             (reverse sampled)]
            [else (loop (+ index 1) sampled)]))))))

(define (frame-at frames moment)
  "Return the frame that was on screen at MOMENT, in the scene's own seconds."
  (let loop ((rest frames) (answer (caar frames)))
    (if (or (null? rest) (> (caar rest) moment))
      (cdr answer)
      (loop (cdr rest) (car rest)))))

(define (resample frames)
  "Return one frame per output tick, so the GIF keeps the demo's own timing."
  (let* ((begin (caar frames))
         (end (car (last-pair frames)))
         (ticks (inexact->exact
                 (ceiling (* output-fps (- (car end) begin))))))
    (map (lambda (tick)
           (frame-at frames (+ begin (/ tick output-fps))))
         (iota (max ticks 1)))))

(define (link-frames! frames directory)
  "Write the frames out under numbers ffmpeg can read in order, and return them."
  (mkdir directory)
  (let loop ((rest frames) (index 1) (paths '()))
    (if (null? rest)
      (reverse paths)
      (let ((target (format #f "~a/~5,'0d.png" directory index)))
        (when (file-exists? target) (delete-file target))
        (copy-file (car rest) target)
        (loop (cdr rest) (+ index 1) (cons target paths))))))

;; ---- The two scenes --------------------------------------------------------

(define (compile-modules! directory)
  "Compile `src/` into DIRECTORY, and return it.

A checkout's sources are newer than whatever compiled copy a Guile install
keeps, and the interpreter says so -- on stderr, once per module, 259 lines of
it -- every time `bin/sift` runs.  An installed sift ships those `.go` files
and says nothing, so the recording compiles them first and points
`GUILE_LOAD_COMPILED_PATH` at them: what the GIF shows is what a user installs."
  (let ((compiled (string-append directory "/compiled")))
    (mkdir compiled)
    (say "compiling src/ for the recording")
    (sh (format #f
                "for file in $(find src -name '*.scm'); do \
target='~a'/\"${file#src/}\"; target=\"${target%%.scm}.go\"; \
mkdir -p \"$(dirname \"$target\")\"; \
guild compile -L src -o \"$target\" \"$file\" || exit 1; done"
                compiled))
    compiled))

(define (terminal-scene! directory work root)
  "Play the CLI half: lint, fix, and the formatter's diff, in a real terminal."
  (copy-demo-source! (format #f "~a/assets/demo" root) work)
  (let* ((demo (format #f "~a/assets/demo" root))
         (terminal (string-append "GDK_BACKEND=x11 GSK_RENDERER=cairo "
                                  "GDK_SCALE=2 GDK_DPI_SCALE=0.75 kgx -- bash "
                                  (format #f "'~a/scene-terminal.sh'" demo)))
         (pid (spawn terminal (format #f "~a/kgx.log" directory))))
    (pause 2.0) ; the window has to be up to be sampled
    (let ((frames (sample-until-done! directory "terminal" work)))
      (stop pid)
      (sh "pkill -f scene-terminal.sh 2>/dev/null")
      (pause 0.5)
      frames)))

(define (emacs-scene! directory work root)
  "Play the editor half: Flymake's findings, then the two buffer commands."
  (copy-demo-source! (format #f "~a/assets/demo" root) work)
  (let ((pid (spawn (format #f
                            "GDK_BACKEND=x11 emacs -Q -l '~a/assets/demo/scene-emacs.el'"
                            root)
                    (format #f "~a/emacs.log" directory))))
    (pause 3.0)
    (let ((frames (sample-until-done! directory "emacs" work)))
      (stop pid)
      (pause 0.5)
      frames)))

;; ---- Encoding --------------------------------------------------------------

(define (encode! frames output)
  (let* ((directory (string-append (dirname (car frames)) "/ticked")))
    (link-frames! frames directory)
    (say "encoding ~a frames at ~a fps" (length frames) output-fps)
    (sh (format #f
                "ffmpeg -y -loglevel error -framerate ~a -i '~a/%05d.png' \
-vf 'crop=~a:~a:0:~a,scale=~a:-2:flags=lanczos,split[a][b];\
[a]palettegen=max_colors=192:stats_mode=diff[p];\
[b][p]paletteuse=dither=sierra2_4a:diff_mode=rectangle' -loop 0 '~a'"
                output-fps directory
                recording-width recording-height header-height output-width
                output))
    (sh (format #f "gifsicle -O3 --lossy=40 -o '~a' '~a'" output output))))

;; ---- Putting it together ---------------------------------------------------

(define (main arguments)
  (let* ((root (dirname (dirname (dirname (current-filename)))))
         (output (if (null? (cdr arguments))
                   (format #f "~a/assets/sift-lint-format.gif" root)
                   (cadr arguments))))
    (chdir root)
    (for-each (lambda (program)
                (unless (installed? program)
                  (error "make-demo: no ~a on PATH; the recording needs one" program)))
              '("Xvfb" "import" "ffmpeg" "gifsicle" "kgx" "emacs"))
    (let* ((directory (string-trim-both (capture "mktemp -d")))
           (work (string-append directory "/work"))
           (display (free-display))
           (server #f))
      (mkdir work)
      (dynamic-wind
        (lambda () #f)
        (lambda ()
          (setenv "DISPLAY" (format #f ":~a" display))
          (setenv "SIFT_DEMO_ROOT" root)
          (setenv "SIFT_DEMO_WORK" work)
          (setenv "SIFT_DEMO_BIN" (format #f "~a/bin" root))
          (setenv "SIFT_DEMO_TOP" (number->string header-height))
          (setenv "GUILE_LOAD_COMPILED_PATH"
                  (format #f "~a:~a"
                          (compile-modules! directory)
                          (or (getenv "GUILE_LOAD_COMPILED_PATH") "")))
          (set! server (spawn (format #f "Xvfb :~a -screen 0 ~ax~ax24"
                                      display
                                      recording-width
                                      (+ recording-height header-height))
                              (format #f "~a/xvfb.log" directory)))
          (wait-for-socket display)
          (pause 1.0)
          (say "recording the terminal scene")
          (let ((terminal (resample (terminal-scene! directory work root))))
            (say "recording the Emacs scene")
            (let ((emacs (resample (emacs-scene! directory work root))))
              (encode! (append terminal emacs) output)
              (say "wrote ~a (~a KB)"
                   output
                   (quotient (stat:size (stat output)) 1024)))))
        (lambda ()
          (stop server)
          (sh (format #f "pkill -f 'Xvfb :~a' 2>/dev/null" display))
          (unless (getenv "SIFT_DEMO_KEEP")
            (sh (format #f "rm -rf '~a'" directory))))))))

(main (command-line))
