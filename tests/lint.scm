;; sift --- the lint driver
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; The driver reads a source, runs the rules that apply to its dialect and
;;; sorts what they said.  A caller that has already read the source -- the
;;; browser formats and lints one buffer -- hands the tree over instead, with
;;; `lint-ast'.  These tests are the claim that the two answers are one answer:
;;; the same findings, in the same order, about the same places, with the
;;; reader's own findings travelling along, because what the reader found is
;;; part of a run and not a second question.

(define-module (tests lint)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:use-module (veritas veritas)
  #:use-module (sift records)
  #:use-module (sift reader)
  #:use-module (sift lint)
  #:use-module (tests helpers)
  #:export (spec))

(define (summary warnings)
  "Return what a run reported, as data a test can compare."
  (map (lambda (warning)
         (let ((location (lint-warning-location warning)))
           (list (lint-warning-checker warning)
                 (lint-warning-severity warning)
                 (source-location-file location)
                 (source-location-line location)
                 (source-location-column location)
                 (lint-warning-message warning))))
       warnings))

(define (lint-both source)
  "Return the findings of @var{source}, read once and read twice, as two lists."
  (call-with-values
    (lambda () (read-source #:source source #:dialect 'scheme))
    (lambda (ast errors)
      (list (summary (lint-ast ast source 'scheme #:parse-errors errors))
            (summary (lint-source source))))))

(define (spec)
  (suite "the lint driver"

    (test "a tree that is already read lints as the source does"
      (let ((both (lint-both "(define (f x)\n  (if a b))\n")))
        (assert-true (pair? (car both))
          #:name "the source has findings to compare")
        (assert-equal #:expect (cadr both) #:got (car both))))

    (test "a file the reader could not finish says so once either way"
      ;; an unterminated string is the reader's own finding: it is not one of
      ;; the four `unmatched-parens` reports, so it survives into the run
      (let ((both (lint-both "(define (f) \"abc\n")))
        (assert-equal #:expect (cadr both) #:got (car both))
        (assert-equal #:expect 'reader
          #:got (car (memq 'reader (map car (car both))))
          #:name "the reader's finding is among them")))

    (test "a dialect is the dialect of the tree it is given"
      (call-with-values
        (lambda () (read-source #:source "(defun f ()\n  \"Do it.\"\n  nil)\n"
                                #:dialect 'elisp))
        (lambda (ast errors)
          (assert-equal
            #:expect (summary (lint-source "(defun f ()\n  \"Do it.\"\n  nil)\n"
                                           #:dialect 'elisp))
            #:got (summary (lint-ast ast "(defun f ()\n  \"Do it.\"\n  nil)\n"
                                     'elisp #:parse-errors errors))))))

    (test "a file name reaches the findings of a tree that was read elsewhere"
      (call-with-values
        (lambda () (read-source #:source "(define (f x) 1)\n"))
        (lambda (ast errors)
          (let ((files (delete-duplicates
                        (map (lambda (warning)
                               (source-location-file
                                (lint-warning-location warning)))
                             (lint-ast ast "(define (f x) 1)\n" 'scheme
                                       #:file "buffer.scm"
                                       #:parse-errors errors)))))
            (assert-equal #:expect '("buffer.scm") #:got files)))))

    (test "the rules a caller names are the rules that run"
      (call-with-values
        (lambda () (read-source #:source "(define (f x)\n  (if a b))\n"))
        (lambda (ast errors)
          (let ((warnings (lint-ast ast "(define (f x)\n  (if a b))\n" 'scheme
                                    #:parse-errors errors
                                    #:checkers '(if-without-else))))
            (assert-equal #:expect '(if-without-else)
              #:got (delete-duplicates (map lint-warning-checker warnings)))))))

    (test "a severity smaller than the run asks for is left out"
      (call-with-values
        (lambda () (read-source #:source "(define (f x)\n  (if a b))\n"))
        (lambda (ast errors)
          (let ((warnings (lint-ast ast "(define (f x)\n  (if a b))\n" 'scheme
                                    #:parse-errors errors
                                    #:severity 'error)))
            (assert-equal #:expect '()
              #:got (filter (lambda (warning)
                              (eq? (lint-warning-severity warning) 'info))
                            warnings))))))))
