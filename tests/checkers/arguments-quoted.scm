;; sift --- checker: arguments-quoted
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `guix style -S arguments` rewrites a quoted `arguments` field into gexps.
;; A quoted list is the form, not the value; the fix writes `(list ...)` and
;; turns each quoted value into a gexp, the way the manual's example does.

(define-module (tests checkers arguments-quoted)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: arguments-quoted"

    (test "reports a quoted arguments field"
      (assert-warning-count
       #:source "(package (arguments '(#:phases %standard-phases)))\n"
       #:checker 'arguments-quoted #:count 1))

    (test "the fix writes a list of keyword and gexp"
      (assert-fix
       #:source "(package (arguments '(#:phases %standard-phases)))\n"
       #:checker 'arguments-quoted
       #:expected "(package (arguments (list #:phases #~%standard-phases)))\n")
      (assert-fixes-to-nothing
       #:source "(package (arguments '(#:phases %standard-phases)))\n"
       #:checker 'arguments-quoted))

    (test "a quoted value keeps its quote inside the gexp"
      (assert-fix
       #:source "(package (arguments '(#:make-flags '(\"V=1\"))))\n"
       #:checker 'arguments-quoted
       #:expected "(package (arguments (list #:make-flags #~'(\"V=1\"))))\n"))

    (test "a list of arguments is already right"
      (assert-warnings
       #:source "(package (arguments (list #:phases #~%standard-phases)))\n"
       #:checker 'arguments-quoted #:expect '()))

    (test "a quoted field that is not pairs is reported without a fix"
      (let ((source "(package (arguments '(\"not-a-settings-list\")))\n"))
        (assert-warning-count #:source source #:checker 'arguments-quoted
                              #:count 1)
        (assert-fix #:source source #:checker 'arguments-quoted
                    #:expected source)))

    (test "a comment in the field withholds the fix"
      (let ((source "(package (arguments '(#:phases ; keep me\n %standard-phases)))\n"))
        (assert-warning-count #:source source #:checker 'arguments-quoted
                              #:count 1)
        (assert-fix #:source source #:checker 'arguments-quoted
                    #:expected source)))))
