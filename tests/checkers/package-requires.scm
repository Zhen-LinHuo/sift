;; sift --- checker: package-requires
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `Package-Requires' is read as Lisp by package.el -- it is a list of
;; `(name "version")' pairs -- so a header that is not that list is a package
;; whose dependencies are silently none: installation succeeds and the file
;; fails at the first `require'.  package-lint reads the header and reports the
;; first entry it cannot understand.

(define-module (tests checkers package-requires)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-requires"

    (test "accepts a list of package and version pairs"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Package-Requires: ((emacs \"24.3\") (cl-lib \"0.5\"))\n"
       #:dialect 'elisp #:checker 'package-requires #:count 0))

    (test "accepts a dependency with no version"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Package-Requires: ((emacs \"24.3\") (dash))\n"
       #:dialect 'elisp #:checker 'package-requires #:count 0))

    (test "accepts a file that names no dependencies"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n"
       #:dialect 'elisp #:checker 'package-requires #:count 0))

    (test "reports a list that is not made of pairs"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; Package-Requires: (emacs \"24.3\")\n"
       #:dialect 'elisp #:checker 'package-requires
       #:expect '((2 22))))

    (test "reports a version that is not a version number"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Package-Requires: ((emacs \"twenty-three\"))\n"
       #:dialect 'elisp #:checker 'package-requires #:count 1))

    (test "reports a header the reader cannot read"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Package-Requires: ((emacs \"24.3\")\n"
       #:dialect 'elisp #:checker 'package-requires #:count 1))))
