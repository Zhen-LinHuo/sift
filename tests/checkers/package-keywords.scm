;; sift --- checker: package-keywords
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; package.el files a package under the keywords of its `Keywords:' header, and
;; `finder-known-keywords' is the list it files them under.  A header of the
;; package's own invention is a header that files it nowhere: the package is not
;; in `M-x finder-list-keywords' and not in any category a reader browses.

(define-module (tests checkers package-keywords)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-keywords"

    (test "reports a file with no Keywords header"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; Version: 1.0\n"
       #:dialect 'elisp #:checker 'package-keywords
       #:expect '((1 1))))

    (test "accepts a standard keyword"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Keywords: convenience\n"
       #:dialect 'elisp #:checker 'package-keywords #:count 0))

    (test "accepts one standard keyword among others"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Keywords: my-own tools\n"
       #:dialect 'elisp #:checker 'package-keywords #:count 0))

    (test "reports a header of keywords finder does not know"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; Keywords: formatting, buffers\n"
       #:dialect 'elisp #:checker 'package-keywords
       #:expect '((2 14))))))
