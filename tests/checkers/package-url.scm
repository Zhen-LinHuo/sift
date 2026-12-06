;; sift --- checker: package-url
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `M-x list-packages' shows a package's home page from its `URL:' or
;; `Homepage:' header, and a package without one is a package whose source a
;; reader has to guess at.  package-lint asks for the header and for the value
;; to be one http or https URL, which is what `thing-at-point' can follow.

(define-module (tests checkers package-url)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-url"

    (test "reports a file with no URL or Homepage header"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; Version: 1.0\n\n;;; Code:\n"
       #:dialect 'elisp #:checker 'package-url
       #:expect '((1 1))))

    (test "accepts an https URL"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; URL: https://example.org/foo\n"
       #:dialect 'elisp #:checker 'package-url #:count 0))

    (test "accepts a Homepage header"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; Homepage: http://example.org/foo\n"
       #:dialect 'elisp #:checker 'package-url #:count 0))

    (test "reports a value that is not a URL"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;; URL: example.org/foo\n"
       #:dialect 'elisp #:checker 'package-url
       #:expect '((2 9))))

    (test "reports a value that is two URLs"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;; URL: https://example.org/foo https://example.org/bar\n"
       #:dialect 'elisp #:checker 'package-url #:count 1))))
