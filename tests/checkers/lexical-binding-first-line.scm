;; sift --- checker: lexical-binding-first-line
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Emacs reads file-local variables from the first line of a file and, from a
;; later line, only after the file has been read, which is why its own reader
;; warns that such a declaration "may not take effect".  A package that declares
;; `lexical-binding' on line 40 is a package whose lexical binding depends on
;; which Emacs read it.
;;
;; `lexical-binding-missing' is the other half: this one is silent when there is
;; no declaration to place badly.

(define-module (tests checkers lexical-binding-first-line)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: lexical-binding-first-line"

    (test "accepts a declaration on the first line"
      (assert-warning-count
       #:source ";;; foo.el --- Summary -*- lexical-binding: t; -*-\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'lexical-binding-first-line #:count 0))

    (test "reports a declaration on the second line"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; -*- lexical-binding: t; -*-\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'lexical-binding-first-line
       #:expect '((2 8))))

    (test "reports a declaration further down a long file"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;;\n;;; Commentary:\n;;\n;; It formats.\n;;\n;;; Code:\n;; -*- lexical-binding: t; -*-\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'lexical-binding-first-line #:count 1))

    (test "says nothing when nothing is declared"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'lexical-binding-first-line #:count 0))

    (test "says nothing about the word in a docstring"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n(defun f ()\n  \"Set lexical-binding: t yourself.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'lexical-binding-first-line #:count 0))))
