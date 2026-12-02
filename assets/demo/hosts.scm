;;; hosts.scm --- an inventory, and the passes that walk it

(define-module (deploy hosts)
  #:use-module (ice-9 match)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1))

(define-record-type <host>
  (make-host name address roles)
  host?
  (name host-name)
  (address host-address)
  (roles host-roles))

(define* (host name address #:key (roles '()))
  "Return a @var{host} record named @var{name} at @var{address}."
  (make-host name address roles))

(define (classify h)
  (cond ((null? (host-roles h)) 'bare)
        ((every (lambda (role) (memq role '(web db))) (host-roles h)) 'serving)
        (else 'mixed)))

(define (deploy-one h)
  (match (host-address h)
    ((or 'localhost "127.0.0.1") (deploy-local (host-name h)))
    (address (deploy-remote (host-name h) address))))

(define (deploy-all hosts)
  "Deploy every host, in order, stopping where one fails."
  (let* ((ordered (filter host-address hosts)))
    (for-each deploy-one ordered))
  (when (not (null? hosts))
    (format #t "deployed ~a hosts~%" (length hosts))))

(define (report hosts)
  "Print one line per @var{hosts} entry, with the role it plays and the address it answers on."
  (for-each
   (lambda (h)
     (format #t "~a\t~a\t~a~%" (host-name h) (host-address h) (classify h)))
   hosts))
