;; sift --- checker: autoload-private
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; An autoload cookie makes a definition part of a package's public surface:
;; the generated autoload file names it, `M-x' can find it, and a reader is
;; entitled to call it.  The `--' in a name is this community's way of saying
;; the opposite -- "private, may change, do not call" -- so a cookie above such
;; a definition publishes what the name says is not published.
;;
;; package-lint warns for the same reason and calls it what it is.

(define-module (tests checkers autoload-private)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: autoload-private"

    (test "reports a cookie above a private command"
      (assert-warnings
       #:source ";;;###autoload\n(defun foo--helper ()\n  \"Do it.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'autoload-private
       #:expect '((2 1))))

    (test "says nothing when a blank line separates the cookie from the definition"
      (assert-warning-count
       #:source ";;;###autoload\n\n(defun foo--helper ()\n  \"Do it.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'autoload-private #:count 0))

    (test "says nothing about a cookie above a public command"
      (assert-warning-count
       #:source ";;;###autoload\n(defun foo-helper ()\n  \"Do it.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'autoload-private #:count 0))

    (test "says nothing about a private definition with no cookie"
      (assert-warning-count
       #:source "(defun foo--helper ()\n  \"Do it.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'autoload-private #:count 0))

    (test "reports a cookie above a private minor mode"
      (assert-warning-count
       #:source ";;;###autoload\n(define-minor-mode foo--mode\n  \"Toggle it.\"\n  :global t)\n"
       #:dialect 'elisp #:checker 'autoload-private #:count 1))))
