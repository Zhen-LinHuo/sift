;;; report.scm --- what the inventory says about each host
;;;
;;; (report hosts) writes one line per host and the count at the end.

(define-record-type <host>
  (make-host name ports)
  host?
  (name host-name)
  (ports host-ports))

(define (classify host)
  "Return @var{host}'s state, read off the ports it answers on."
  (cond ((null? (host-ports host)) 'idle)
	((every port-open? (host-ports host)) 'healthy)
        (else 'degraded)))

(define (report hosts #:key (stream (current-output-port)))
  "Write one line for each of @var{hosts}, then how many there were."
  (let* ((ordered (sort hosts host<?)))
    (for-each
     (lambda (host)
       (format stream "~a ~a~%" (host-name host) (classify host)))
      ordered))
  (when (not (null? hosts))
    (format stream "~a hosts~%" (length hosts))))
