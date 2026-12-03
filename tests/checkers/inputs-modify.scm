;; sift --- checker: inputs-modify
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Guix manual says uses of `alist-delete` and friends to manipulate
;; inputs are deprecated in favour of `modify-inputs`, which takes the field
;; and deletes in place.  The old spelling reads a list the build system owns.

(define-module (tests checkers inputs-modify)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: inputs-modify"

    (test "reports assoc-ref on the inputs field"
      (assert-warning-count
       #:source "(package (arguments (list (assoc-ref inputs \"foo\"))))\n"
       #:checker 'inputs-modify #:count 1))

    (test "reports alist-delete on a package-inputs expression"
      (assert-warning-count
       #:source "(package (inputs (alist-delete \"foo\" (package-inputs this-package))))\n"
       #:checker 'inputs-modify #:count 1))

    (test "reports alist-cons on a package-inputs expression"
      (assert-warning-count
       #:source "(package (inputs (alist-cons \"foo\" bar (package-inputs this-package))))\n"
       #:checker 'inputs-modify #:count 1))

    (test "the modern spelling is silent"
      (assert-warnings
       #:source "(package (inputs (modify-inputs (package-inputs this-package) (delete \"foo\"))))\n"
       #:checker 'inputs-modify #:expect '()))

    (test "an alist outside a package is not a package's inputs"
      (assert-warnings
       #:source "(alist-delete \"foo\" (package-inputs this-package))\n"
       #:checker 'inputs-modify #:expect '()))))
