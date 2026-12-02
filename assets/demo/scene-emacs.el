;;; scene-emacs.el --- the Emacs half of assets/sift-lint-format.gif  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Run by make-demo.scm on a fresh copy of assets/demo/report.scm.  Two acts, the
;; two ways Emacs reaches sift:
;;
;;   `sift-mode' alone, where the executable is the whole of the tool: Flymake
;;   shows the findings, the one under point is read out in the echo area, and
;;   `sift-fix-buffer' applies the fixes.
;;
;;   with Eglot, where a language server answers instead: a hover, the inlay
;;   hints that name a call's arguments, a jump to the definition, and the
;;   formatter reached over the wire -- the indentation the fixes leave behind is
;;   what `eglot-format' puts right.
;;
;; Each step is held for as long as it takes to read, since a recording has no
;; keystrokes to show, and the last one leaves a sentinel the recorder waits for.

;;; Code:

(setq make-backup-files nil
      auto-save-default nil
      inhibit-startup-screen t
      use-dialog-box nil
      ring-bell-function 'ignore
      initial-scratch-message nil)

(menu-bar-mode -1)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(blink-cursor-mode -1)
(setq-default line-spacing 2)
(set-face-attribute 'default nil :family "DejaVu Sans Mono" :height 165)
(load-theme 'modus-vivendi t)

;; A server's edit arriving without a question is what a recording needs.  Emacs
;; 32 renames the setting, and setting the old name there is an alias warning in
;; a window over the middle of the frame.
(if (boundp 'refactor-confirmation)
    (setq refactor-confirmation nil)
  (setq eglot-confirm-server-edits nil))
(setq eglot-sync-connect 1
      eglot-connect-timeout 30)

;; Nothing may open a window of its own over the buffer while this runs.
(setq warning-minimum-level :error)

(defvar sift-demo-root (getenv "SIFT_DEMO_ROOT"))
(defvar sift-demo-work (getenv "SIFT_DEMO_WORK"))
(defvar sift-demo-top (string-to-number (getenv "SIFT_DEMO_TOP")))

(setq sift-executable (expand-file-name "bin/sift" sift-demo-root)
      sift-lint-severity "info")

;; Emacs runs no backend in a buffer it does not trust, and the demo file sits in
;; a scratch directory.  It is this repository's own file, and the recording is
;; the reason the backend has to run.
(setq trusted-content :all)

(load (expand-file-name "emacs/sift.el" sift-demo-root) nil t)

(set-frame-position (selected-frame) 0 sift-demo-top)
(find-file (expand-file-name "report.scm" sift-demo-work))
(scheme-mode)
(sift-mode 1)
(sift-flymake-mode 1)

;;; Moving about, and saying what is happening

(defun sift-demo-log (format-string &rest arguments)
  "Write one line about what the scene is doing, for whoever watches it run.

Silenced, because `append-to-file' says what it appended in the echo area, and
the echo area is where the recording shows what sift answered."
  (let ((inhibit-message t))
    (with-temp-buffer
      (insert (apply #'format format-string arguments) "\n")
      (append-to-file (point-min) (point-max)
                      (expand-file-name "scene.log" sift-demo-work)))))

(defun sift-demo-fit-frame ()
  "Size the frame to the part of the screen the recording keeps.

The size is asked for in characters, computed once the frame is on the screen: a
size in pixels is answered with the nearest whole number of columns of whatever
font the frame had when the request was read."
  (let ((columns (max 40 (/ (- (display-pixel-width) 2) (frame-char-width))))
        (rows (max 10 (/ (- (display-pixel-height) sift-demo-top 2)
                         (frame-char-height)))))
    (set-frame-position (selected-frame) 0 sift-demo-top)
    (set-frame-size (selected-frame) columns rows)))

(defun sift-demo-goto (needle &optional skip inside)
  "Put point on the SKIPth occurrence of NEEDLE, INSIDE characters into it.

INSIDE is what a question about a symbol needs: a server is asked about a
position, and a position before a name is a position before the name."
  (goto-char (point-min))
  (let ((found (point)))
    (dotimes (_ (1+ (or skip 0)))
      (setq found (search-forward needle nil t)))
    (when found
      (goto-char (+ (- found (length needle)) (or inside 0)))
      (recenter)))
  (sit-for 0.4))

(defun sift-demo-hover ()
  "Put the server's answer about the symbol at point in the echo area.

This is the function `eldoc' itself calls when the caret rests on a name; a
recording has no keystroke to rest, so it is called here and its answer is shown
where eldoc would have shown it."
  (let ((shown nil))
    (when (fboundp 'eglot-hover-eldoc-function)
      (eglot-hover-eldoc-function
        (lambda (text &rest _)
          (setq shown (cond ((stringp text) text)
                            ((and (consp text) (plist-get text :value))
                             (plist-get text :value)))))))
    (sit-for 0.4)
    (when shown
      (message "%s" (string-trim (replace-regexp-in-string "\\s-*\n\\s-*" " " shown))))
    (sift-demo-log "hover: %s" shown)
    shown))

(defun sift-demo-cond-text ()
  "Return the `cond' form's first three lines, for the log to compare."
  (save-excursion
    (goto-char (point-min))
    (search-forward "(cond ")
    (buffer-substring-no-properties (line-beginning-position)
                                    (min (point-max) (+ (line-beginning-position) 220)))))

(defun sift-demo-announce (text)
  "Say what is about to happen, in the echo area where a keystroke would show."
  (message "%s" text)
  (sit-for 1.0))

;;; The two acts

(defun sift-demo-flymake ()
  "Act one: the executable -- Flymake's findings, and the fixes."
  (sift-demo-log "act one: flymake")
  (sit-for 2.0)                         ; the backend answers asynchronously
  (let ((diagnostic (car (flymake-diagnostics))))
    (if (not diagnostic)
        (message "sift: no findings")
      (goto-char (flymake-diagnostic-beg diagnostic))
      (message "%s" (flymake-diagnostic-text diagnostic))))
  (sit-for 2.4)
  (sift-demo-announce "M-x sift-fix-buffer")
  (sift-fix-buffer)
  (sit-for 2.2)
  (sift-demo-log "after fix: %s" (string-trim (thing-at-point 'line t))))

(defun sift-demo-eglot ()
  "Act two: the server -- a hover, inlay hints, a jump, and the formatter."
  (sift-demo-log "act two: eglot")
  (sift-demo-goto "(cond [")
  (sift-demo-announce "M-x eglot")
  (sift-eglot-setup)
  ;; `eglot-ensure' connects on the next *command*, and a recording types none:
  ;; running the hook it left behind is the keystroke a reader would have made.
  (eglot-ensure)
  (run-hooks 'post-command-hook)
  (sit-for 2.4)
  (sift-demo-log "eglot: managed=%s server=%s" (eglot-managed-p)
                 (and (eglot-current-server) t))
  ;; a hover: what the symbol at point is, answered by the server.  Eldoc shows
  ;; it after a *command*, so the hook a keystroke would have run is run here.
  (sift-demo-goto "(classify host)" nil 2)
  (sift-demo-hover)
  (sit-for 2.6)
  ;; inlay hints: the name of each argument, from the procedure it is passed to
  (sift-demo-announce "M-x eglot-inlay-hints-mode")
  (eglot-inlay-hints-mode 1)
  (sit-for 2.8)
  (sift-demo-log "inlay hints: %s overlays"
                 (length (seq-filter (lambda (overlay)
                                       (overlay-get overlay 'eglot--inlay-hint))
                                     (overlays-in (point-min) (point-max)))))
  ;; where the procedure comes from
  (sift-demo-announce "M-. — go to the definition")
  (condition-case error
      (xref-find-definitions "classify")
    (error (sift-demo-log "xref: %s" error)))
  (sit-for 2.4)
  (sift-demo-log "after xref: %s" (string-trim (thing-at-point 'line t)))
  ;; and the formatter, asked for over the wire: the fixes left the indentation
  ;; of a fixed form behind, and this is the same formatter the command line runs
  (sift-demo-goto "(cond [")
  (sift-demo-log "before format:\n%s" (sift-demo-cond-text))
  (sift-demo-announce "M-x eglot-format — the same formatter, over the wire")
  (condition-case error
      (eglot-format)
    (error (sift-demo-log "eglot-format: %s" error)))
  (sit-for 2.6)
  (sift-demo-log "after format:\n%s" (sift-demo-cond-text))
  (message "sift lsp · Eglot · inlay hints")
  (sit-for 2.0))

(defun sift-demo-run ()
  "Walk through both acts, then leave the sentinel the recorder waits for."
  (sit-for 0.6)
  (sift-demo-fit-frame)
  (sift-demo-log "start")
  (condition-case error
      (progn
        (sift-demo-flymake)
        (sift-demo-eglot))
    (error (message "sift-demo: %s" error)
      (sift-demo-log "error: %s" error)))
  (sit-for 2.0)
  (write-region "" nil (expand-file-name ".scene-done" sift-demo-work))
  (kill-emacs 0))

(run-with-timer 1.2 nil #'sift-demo-run)
