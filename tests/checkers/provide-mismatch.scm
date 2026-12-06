;; sift --- checker: provide-mismatch
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `(require 'foo)` looks for the feature `foo', which is the name of the file
;; package.el installed and therefore the name its `provide' has to carry.  A
;; package that provides something else installs, loads nothing, and answers
;; `(require 'foo)' with an error that names neither file.
;;
;; `provide-missing' is the other half of this: it reports a file that provides
;; at all, and this reports the one that provides the wrong name.

(define-module (tests checkers provide-mismatch)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: provide-mismatch"

    (test "reports a feature that is not the file's name"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n\n(provide 'bar)\n"
       #:dialect 'elisp #:checker 'provide-mismatch
       #:expect '((3 1))))

    (test "accepts a feature named after the file"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'provide-mismatch #:count 0))

    (test "reports a feature that only starts with the file's name"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n(provide 'foo-bar)\n"
       #:dialect 'elisp #:checker 'provide-mismatch #:count 1))

    (test "accepts a theme provided by provide-theme"
      (assert-warning-count
       #:source ";;; solarized-theme.el --- A theme\n\n(provide-theme 'solarized)\n"
       #:dialect 'elisp #:checker 'provide-mismatch #:count 0))

    (test "says nothing about a file whose name the summary line does not give"
      (assert-warning-count
       #:source ";; no summary line here\n\n(provide 'bar)\n"
       #:dialect 'elisp #:checker 'provide-mismatch #:count 0))))
