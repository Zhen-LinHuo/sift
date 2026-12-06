;; sift --- checker: package-summary
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The first line of a package file -- `;;; foo.el --- Formats a buffer' -- is
;; the summary a package menu shows in one column, so package.el and package-lint
;; ask it to be short, to open with a capital, to carry no full stop and not to
;; spend its sixty characters saying "Emacs".
;;
;; Every case here is one rule of package-lint's `check-package-summary',
;; because a reader who fixes one finding should be told about the next one
;; rather than discovering it a round trip later.

(define-module (tests checkers package-summary)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-summary"

    (test "reports a file with no summary line"
      (assert-warnings
       #:source ";;; Commentary:\n;;\n;; Nothing.\n\n;;; Code:\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary
       #:expect '((1 1))))

    (test "reports an empty summary"
      (assert-warnings
       #:source ";;; foo.el ---\n\n;;; Code:\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary
       #:expect '((1 15))))

    (test "reports a summary that starts in lower case"
      (assert-warning-count
       #:source ";;; foo.el --- formats a buffer\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 1))

    (test "reports a summary over sixty columns"
      (assert-warning-count
       #:source ";;; foo.el --- Formats every buffer in the frame the way the manual asks for it to be written down\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 1))

    (test "reports a summary that ends with a full stop"
      (assert-warning-count
       #:source ";;; foo.el --- Formats a buffer.\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 1))

    (test "reports a summary that says Emacs"
      (assert-warning-count
       #:source ";;; foo.el --- An Emacs helper for buffers\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 1))

    (test "accepts a summary that says Emacs Lisp"
      (assert-warning-count
       #:source ";;; foo.el --- An Emacs Lisp helper for buffers\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 0))

    (test "accepts a summary that opens with a digit"
      (assert-warning-count
       #:source ";;; foo.el --- 2048 written in Emacs Lisp\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-summary #:count 0))))
