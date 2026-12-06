;; sift --- checker: eval-after-load
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `eval-after-load' is how a *user's* init file arranges work for a library it
;; has not loaded yet.  A package that ships one either wants a hook on
;; `after-load-functions' or wants its work done when its own file is loaded
;; anyway, and the form is a warning in package-lint for that reason: it is the
;; shape of a configuration file that ended up in a package.

(define-module (tests checkers eval-after-load)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: eval-after-load"

    (test "reports eval-after-load"
      (assert-warnings
       #:source "(eval-after-load 'foo '(setq foo-enabled t))\n"
       #:dialect 'elisp #:checker 'eval-after-load
       #:expect '((1 1))))

    (test "reports with-eval-after-load"
      (assert-warnings
       #:source "(with-eval-after-load 'foo (setq foo-enabled t))\n"
       #:dialect 'elisp #:checker 'eval-after-load
       #:expect '((1 1))))

    (test "reports one nested inside a function"
      (assert-warning-count
       #:source "(defun foo-setup ()\n  \"Set FOO up.\"\n  (eval-after-load 'foo '(setq foo-enabled t)))\n"
       #:dialect 'elisp #:checker 'eval-after-load #:count 1))

    (test "says nothing about a hook on the library's own hook"
      (assert-warning-count
       #:source "(add-hook 'foo-mode-hook #'bar)\n" #:dialect 'elisp
       #:checker 'eval-after-load #:count 0))

    (test "says nothing about a quoted symbol that only looks like one"
      (assert-warning-count
       #:source "(setq note 'eval-after-load)\n"
       #:dialect 'elisp #:checker 'eval-after-load #:count 0))))
