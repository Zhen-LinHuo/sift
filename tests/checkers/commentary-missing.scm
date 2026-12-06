;; sift --- checker: commentary-missing
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; package.el shows a package's `;;; Commentary:' section as its documentation
;; and `M-x package-browse-url' opens it, so a package without one has no
;; description a reader can find without opening the source.  package-lint asks
;; for the section and for it to say something; this is the same question asked
;; of the text, since the section is comments and never part of the tree.

(define-module (tests checkers commentary-missing)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: commentary-missing"

    (test "reports a file with no commentary section"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n\n;;; Code:\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'commentary-missing
       #:expect '((1 1))))

    (test "reports a commentary heading with nothing under it"
      (assert-warnings
       #:source ";;; foo.el --- Summary\n;;\n;;; Commentary:\n;;\n;;; Code:\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'commentary-missing
       #:expect '((3 1))))

    (test "accepts a commentary section that says something"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n;;\n;;; Commentary:\n;;\n;; It formats a file.\n;;\n;;; Code:\n\n(provide 'foo)\n"
       #:dialect 'elisp #:checker 'commentary-missing #:count 0))

    (test "accepts a section that ends the file"
      (assert-warning-count
       #:source ";;; foo.el --- Summary\n\n;;; Commentary:\n\n;; It formats a file.\n"
       #:dialect 'elisp #:checker 'commentary-missing #:count 0))))
