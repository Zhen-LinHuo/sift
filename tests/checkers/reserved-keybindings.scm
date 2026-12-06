;; sift --- checker: reserved-keybindings
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Emacs Lisp manual reserves part of the key space for the user and part
;; for Emacs itself: `C-c' followed by a letter is the user's own prefix, `C-h'
;; and `C-g' are how a user asks a question or stops one, and `ESC' alone is
;; Emacs's.  A package that binds any of them takes a key its reader was
;; promised, and package-lint reports it as an error rather than a style.
;;
;; The question is asked of the key sequence rather than of the form, because
;; `define-key', `global-set-key', `local-set-key' and a bare `(kbd ...)' all
;; lead to the same table.

(define-module (tests checkers reserved-keybindings)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: reserved-keybindings"

    (test "reports a definition on the user's C-c prefix"
      (assert-warnings
       #:source "(define-key map (kbd \"C-c a\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings
       #:expect '((1 1))))

    (test "reports a global binding on the user's C-c prefix"
      (assert-warning-count
       #:source "(global-set-key (kbd \"C-c z\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "reports a shifted letter under the user's prefix"
      (assert-warning-count
       #:source "(local-set-key (kbd \"C-c A\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "accepts a control key under the user's prefix"
      (assert-warning-count
       #:source "(define-key map (kbd \"C-c C-a\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 0))

    (test "reports a letter under the user's prefix even when the sequence goes on"
      (assert-warning-count
       #:source "(define-key map (kbd \"C-c f a\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "reports a sequence ending in C-g"
      (assert-warning-count
       #:source "(define-key map (kbd \"C-c C-g\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "reports a sequence ending in C-h"
      (assert-warning-count
       #:source "(define-key map (kbd \"C-c C-h\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "reports a function key the manual reserves"
      (assert-warning-count
       #:source "(global-set-key (kbd \"<f5>\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 1))

    (test "accepts a function key the manual does not reserve"
      (assert-warning-count
       #:source "(global-set-key (kbd \"<f10>\") #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 0))

    (test "accepts a plain key sequence written as a string"
      (assert-warning-count
       #:source "(define-key map \"C-c C-a\" #'foo)\n"
       #:dialect 'elisp #:checker 'reserved-keybindings #:count 0))))
