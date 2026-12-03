;; sift --- checker: package-prefix
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Google's Common Lisp style guide asks production code to name the package a
;; symbol comes from rather than relying on the reader's current one.  The
;; export list of the project's `defpackage` is what makes the check possible,
;; and that package is usually in another file.
;;
;; Every checker has a passing fixture and a failing one, and a fix test when
;; it has a fix: the fixed text is asserted, and so is the fact that the fix
;; leaves nothing behind for the next run.

(define-module (tests checkers package-prefix)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: package-prefix"

    (test "reports an exported symbol used without a prefix"
      (assert-warnings
       #:source "(defpackage :app (:export #:run))\n(defun run () \"Run.\" nil)\n(run)\n"
       #:dialect 'cl #:checker 'package-prefix #:expect '((3 2))))

    (test "accepts a prefixed use"
      (assert-warnings
       #:source "(defpackage :app (:export #:run))\n(app:run)\n"
       #:dialect 'cl #:checker 'package-prefix #:expect '()))

    (test "accepts a file with no export list"
      (assert-warnings #:source "(defun run () \"Run.\" nil)\n(run)\n"
                       #:dialect 'cl #:checker 'package-prefix #:expect '()))

    ;; The package is defined in package.lisp and used in impl.lisp, which is
    ;; the layout every Common Lisp project has: reading only the file being
    ;; linted never saw the export list that makes the rule possible.
    (test "reads the exports of the project, not only of the file"
      (with-temp-directory
        (lambda (directory)
          (spit (string-append directory "/package.lisp")
                "(defpackage #:app\n  (:use #:cl)\n  (:export #:run #:stop))\n")
          (let ((impl (string-append directory "/impl.lisp")))
            (spit impl
                  "(in-package #:app)\n\n(defun run (x)\n  (stop x))\n\n(defun stop (x)\n  (list x))\n")
            (assert-equal #:expect 1
              #:got (length (lint-file impl #:dialect 'cl
                                       #:checkers '(package-prefix)))
              #:name "`stop` is exported and used without a prefix")))))

    (test "a lone file with no package beside it sees no exports"
      (with-temp-directory
        (lambda (directory)
          (let ((impl (string-append directory "/impl.lisp")))
            (spit impl
                  "(in-package #:app)\n\n(defun run (x)\n  (stop x))\n\n(defun stop (x)\n  (list x))\n")
            (assert-equal #:expect 0
              #:got (length (lint-file impl #:dialect 'cl
                                       #:checkers '(package-prefix)))
              #:name "there is no package file to say `stop` is exported")))))))
