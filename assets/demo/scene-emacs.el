;;; scene-emacs.el --- the Emacs half of assets/sift-lint-format.gif  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Run by make-demo.scm on a fresh copy of assets/demo/report.scm: the file,
;; dark, with Flymake asking sift through `sift-mode', the diagnostic under
;; point read out in the echo area, and then the two buffer commands a user
;; reaches for.  Each step is held for as long as it takes to read, since a
;; recording has no keystrokes to show, and the last one leaves a sentinel the
;; recorder waits for before it stops sampling.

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

(defvar sift-demo-root (getenv "SIFT_DEMO_ROOT"))
(defvar sift-demo-work (getenv "SIFT_DEMO_WORK"))
(defvar sift-demo-top (string-to-number (getenv "SIFT_DEMO_TOP")))

(setq sift-executable (expand-file-name "bin/sift" sift-demo-root)
      sift-lint-severity "info")

;; Emacs runs no backend in a buffer it does not trust, and the demo file sits
;; in a scratch directory.  It is this repository's own file, and the recording
;; is the reason the backend has to run.
(setq trusted-content :all)

(load (expand-file-name "emacs/sift.el" sift-demo-root) nil t)

(set-frame-position (selected-frame) 0 sift-demo-top)
(find-file (expand-file-name "report.scm" sift-demo-work))
(scheme-mode)
(sift-mode 1)
(sift-flymake-mode 1)

(defun sift-demo-fit-frame ()
  "Size the frame to the part of the screen the recording keeps.

The size is asked for in characters, computed once the frame is on the screen:
a size in pixels is answered with the nearest whole number of columns of
whatever font the frame had when the request was read."
  (let ((columns (max 40 (/ (- (display-pixel-width) 2) (frame-char-width))))
        (rows (max 10 (/ (- (display-pixel-height) sift-demo-top 2)
                         (frame-char-height)))))
    (set-frame-position (selected-frame) 0 sift-demo-top)
    (set-frame-size (selected-frame) columns rows)))

(defun sift-demo-show-diagnostic ()
  "Put point on the first finding and read it out in the echo area.

The buffer's underlines say where sift found something; the echo area is the
part of Emacs that says what."
  (let ((diagnostic (car (flymake-diagnostics))))
    (if (not diagnostic)
        (message "sift: no findings")
      (goto-char (flymake-diagnostic-beg diagnostic))
      (message "%s" (flymake-diagnostic-text diagnostic)))))

(defun sift-demo-run ()
  "Walk through the scene, holding each step long enough to be read."
  (sit-for 0.6)
  (sift-demo-fit-frame)
  (sit-for 2.0)                         ; the backend answers asynchronously
  (sift-demo-show-diagnostic)
  (sit-for 2.0)
  (message "M-x sift-fix-buffer")
  (sit-for 1.2)
  (sift-fix-buffer)
  (sit-for 1.6)
  (message "M-x sift-format-buffer")
  (sit-for 1.2)
  (sift-format-buffer)
  (sit-for 1.6)
  (message "sift-mode · Flymake · 0 findings")
  (sit-for 1.6)
  (write-region "" nil (expand-file-name ".scene-done" sift-demo-work))
  (kill-emacs 0))

(run-with-timer 1.2 nil #'sift-demo-run)
