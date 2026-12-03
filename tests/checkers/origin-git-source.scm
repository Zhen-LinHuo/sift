;; sift --- checker: origin-git-source
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `guix style -S git-source` changes an origin from `url-fetch` to
;; `git-fetch` when the home page is a Git repository tagged with the version.
;; sift cannot know that the tag exists, so the rule points at the rewrite and
;; asks the author to check the tag.

(define-module (tests checkers origin-git-source)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift records)
  #:use-module (tests helpers)
  #:export (spec))

(define (spec)
  (suite "checker: origin-git-source"

    (test "reports a url-fetch origin whose home page is a Git host"
      (assert-warning-count
       #:source "(package\n  (version \"1.2\")\n  (home-page \"https://github.com/a/b\")\n  (origin (method url-fetch)))\n"
       #:checker 'origin-git-source #:count 1))

    (test "the message asks about the tag"
      (let* ((warnings
              (warnings-of
               "(package\n  (version \"1.2\")\n  (home-page \"https://github.com/a/b\")\n  (origin (method url-fetch)))\n"
               #:checker 'origin-git-source))
             (message (lint-warning-message (car warnings))))
        (assert-true (and (string-contains message "v1.2") #t)
          #:name "the message names the tag to check")))

    (test "a git-fetch origin is already right"
      (assert-warnings
       #:source "(package\n  (version \"1.2\")\n  (home-page \"https://github.com/a/b\")\n  (origin (method git-fetch)))\n"
       #:checker 'origin-git-source #:expect '()))

    (test "a home page that is not a Git host is silent"
      (assert-warnings
       #:source "(package\n  (version \"1.2\")\n  (home-page \"https://example.org/a\")\n  (origin (method url-fetch)))\n"
       #:checker 'origin-git-source #:expect '()))

    (test "a package with no version is silent"
      (assert-warnings
       #:source "(package\n  (home-page \"https://github.com/a/b\")\n  (origin (method url-fetch)))\n"
       #:checker 'origin-git-source #:expect '()))))
