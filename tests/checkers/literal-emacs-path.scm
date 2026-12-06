;; sift --- checker: literal-emacs-path
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A package that writes `~/.emacs.d/foo' into its own code has decided where
;; the user's configuration lives, and it is wrong on every machine that moved
;; it, on Windows, and on the one Emacs that reads `XDG_CONFIG_HOME'.
;; `user-emacs-directory' and `locate-user-emacs-file' are the two answers the
;; manual gives, and package-lint asks for them by name.
;;
;; The path is looked for outside comments, because a comment that mentions a
;; path is a comment; a string is where a literal path actually lives.

(define-module (tests checkers literal-emacs-path)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: literal-emacs-path"

    (test "reports a literal path in a string"
      (assert-warnings
       #:source "(setq foo-file \"~/.emacs.d/foo\")\n"
       #:dialect 'elisp #:checker 'literal-emacs-path
       #:expect '((1 1))))

    (test "reports a path built with a slash in front"
      (assert-warnings
       #:source "(setq foo-file \"/home/you/.emacs.d/foo\")\n"
       #:dialect 'elisp #:checker 'literal-emacs-path
       #:expect '((1 1))))

    (test "says nothing about the function that answers it"
      (assert-warning-count
       #:source "(setq foo-file (locate-user-emacs-file \"foo\"))\n"
       #:dialect 'elisp #:checker 'literal-emacs-path #:count 0))

    (test "says nothing about a path in a comment"
      (assert-warning-count
       #:source ";; It used to live in ~/.emacs.d/foo.\n(setq foo-file \"foo\")\n"
       #:dialect 'elisp #:checker 'literal-emacs-path #:count 0))

    (test "says nothing about a path in a docstring that is never read as one"
      (assert-warning-count
       #:source "(defun foo-file-name ()\n  \"Return the file name under ~/.emacs.d.\"\n  nil)\n"
       #:dialect 'elisp #:checker 'literal-emacs-path #:count 0))))
