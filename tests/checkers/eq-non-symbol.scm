;; sift --- checker: eq-non-symbol
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `memq' is identity.  Two separately read numbers need not be the same object
;; and two equal strings almost never are, so a comparison against a literal is
;; decidable from the text: the predicate the literal's type asks for is the
;; one to write, and the fix is that predicate.  `eq' and `eq?' are
;; `eq-on-literal`'s, so this rule does not say the same thing twice.

(define-module (tests checkers eq-non-symbol)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: eq-non-symbol"

    (test "reports `memq` against a number"
      (assert-warnings #:source "(memq x 1)\n"
                       #:checker 'eq-non-symbol
                       #:expect '((1 2))))

    (test "the fix writes `member`"
      (assert-fix #:source "(memq x 1)\n"
                  #:checker 'eq-non-symbol
                  #:expected "(member x 1)\n")
      (assert-fixes-to-nothing #:source "(memq x 1)\n"
                               #:checker 'eq-non-symbol))

    (test "a string asks for `member` too"
      (assert-fix #:source "(memq x \"a\")\n"
                  #:checker 'eq-non-symbol
                  #:expected "(member x \"a\")\n"))

    (test "`eq` on a literal is left to eq-on-literal"
      (assert-warnings #:source "(eq x 1.0)\n"
                       #:checker 'eq-non-symbol
                       #:dialect 'cl
                       #:expect '())
      (assert-warnings #:source "(eq? x 1)\n"
                       #:checker 'eq-non-symbol
                       #:expect '()))

    (test "accepts a symbol, which identity does decide"
      (assert-warnings #:source "(memq x 'ready)\n"
                       #:checker 'eq-non-symbol
                       #:expect '()))

    (test "accepts two variables"
      (assert-warnings #:source "(memq x y)\n"
                       #:checker 'eq-non-symbol
                       #:expect '()))))
