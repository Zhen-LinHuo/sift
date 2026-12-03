;; sift --- checker: inputs-label-alist
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `(inputs `(("gawk" ,gawk)))' names every package twice: once by the label a
;; build phase has to look up, and once by the variable it already has.  An
;; input list is a list of packages, and gexps made the labels unnecessary.

(define-module (tests checkers inputs-label-alist)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: inputs-label-alist"

    (test "reports a labelled input list"
      (assert-warnings #:source "(package (inputs `((\"gawk\" ,gawk))))\n"
                       #:checker 'inputs-label-alist
                       #:expect '((1 10))))

    (test "the fix writes the list of packages"
      (assert-fix #:source "(package (inputs `((\"gawk\" ,gawk))))\n"
                  #:checker 'inputs-label-alist
                  #:expected "(package (inputs (list gawk)))\n")
      (assert-fixes-to-nothing #:source "(package (inputs `((\"gawk\" ,gawk))))\n"
                               #:checker 'inputs-label-alist))

    (test "reports the other two input lists as well"
      (assert-warnings #:source "(package (native-inputs `((\"pkg-config\" ,pkg-config))))\n"
                       #:checker 'inputs-label-alist
                       #:expect '((1 10)))
      (assert-warnings #:source "(package (propagated-inputs `((\"gnutls\" ,gnutls))))\n"
                       #:checker 'inputs-label-alist
                       #:expect '((1 10))))

    (test "accepts a list of packages"
      (assert-warnings #:source "(package (inputs (list gawk)))\n"
                       #:checker 'inputs-label-alist
                       #:expect '()))

    (test "leaves an alist outside a package alone"
      (assert-warnings #:source "(inputs `((\"gawk\" ,gawk)))\n"
                       #:checker 'inputs-label-alist
                       #:expect '()))

    ;; guix style -S inputs has three policies for a label that is not the
    ;; package's own name; the default drops only the ones that cannot change
    ;; the derivation.
    (test "the silent policy keeps a label that differs from the package name"
      (let ((source "(package (inputs `((\"openssl\" ,libressl))))\n"))
        (assert-warnings #:source source #:checker 'inputs-label-alist
                         #:expect '((1 10)))
        (assert-fix #:source source #:checker 'inputs-label-alist
                    #:expected source
                    #:options '((inputs-simplification . silent)))))

    (test "the always policy drops every label"
      (assert-fix #:source "(package (inputs `((\"openssl\" ,libressl))))\n"
                  #:checker 'inputs-label-alist
                  #:expected "(package (inputs (list libressl)))\n"
                  #:options '((inputs-simplification . always))))

    (test "the safe policy drops a label nothing else mentions"
      (assert-fix #:source "(package (inputs `((\"openssl\" ,libressl))))\n"
                  #:checker 'inputs-label-alist
                  #:expected "(package (inputs (list libressl)))\n"
                  #:options '((inputs-simplification . safe))))

    (test "the safe policy keeps a label the build refers to"
      (let ((source
             "(package\n  (arguments (list #:configure-flags (list (string-append \"--with-ssl=\" #$(this-package-input \"openssl\")))))\n  (inputs `((\"openssl\" ,libressl))))\n"))
        (assert-fix #:source source #:checker 'inputs-label-alist
                    #:expected source
                    #:options '((inputs-simplification . safe)))))

    (test "a comment in the list withholds the fix"
      (let ((source "(package (inputs `((\"gawk\" ,gawk) ; keep me\n))))\n"))
        (assert-warnings #:source source #:checker 'inputs-label-alist
                         #:expect '((1 10)))
        (assert-fix #:source source #:checker 'inputs-label-alist
                    #:expected source
                    #:options '((inputs-simplification . always)))))))
