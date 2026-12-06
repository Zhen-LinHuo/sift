;; sift --- checker: package-version
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A package's `Version:' header is what package.el compares when a reader asks
;; for an upgrade, so a file without one cannot be upgraded by anything but the
;; archive it came from.  MELPA adds the header itself; the other archives read
;; what the file says, and package-lint warns for both reasons.

(define-module (tests checkers package-version)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-version"

    (test "reports a file with no Version header"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; URL: https://example.org/foo\n"
       #:dialect 'elisp #:checker 'package-version
       #:expect '((1 1))))

    (test "accepts a Version header"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Version: 1.4.2\n"
       #:dialect 'elisp #:checker 'package-version #:count 0))

    (test "accepts a Package-Version header"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Package-Version: 2024.1\n"
       #:dialect 'elisp #:checker 'package-version #:count 0))

    (test "reports a value that is not a version number"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; Version: latest\n"
       #:dialect 'elisp #:checker 'package-version
       #:expect '((2 13))))))
