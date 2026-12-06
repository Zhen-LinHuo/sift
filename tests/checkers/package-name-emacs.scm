;; sift --- checker: package-name-emacs
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Every package in an Emacs archive is an Emacs package, so the word in its
;; name is a word a reader has to read to learn nothing; MELPA's own convention
;; is the `emacs' keyword instead.  package-lint says the same and this says it
;; with the line that earned it.

(define-module (tests checkers package-name-emacs)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-name-emacs"

    (test "reports a package whose name says Emacs"
      (assert-warnings
       #:source ";;; emacs-foo.el --- Summary\n\n(provide 'emacs-foo)\n"
       #:dialect 'elisp #:checker 'package-name-emacs
       #:expect '((1 1))))

    (test "says nothing about a name that does not"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'package-name-emacs #:count 0))

    (test "says nothing about a file with no summary line"
      (assert-warning-count
       #:source ";; nothing here\n" #:dialect 'elisp
       #:checker 'package-name-emacs #:count 0))))
