(in-package #:ui-wire.ws)

(define-condition wire-dial-error (wire:wire-error)
  ((url :initarg :url :reader wire-dial-error-url)
   (cause :initarg :cause :reader wire-dial-error-cause))
  (:default-initargs :reason :unreachable)
  (:documentation "WIRE-DIAL opened no wire to URL. CAUSE is the ws-protocol condition that says why.")
  (:report (lambda (condition stream)
             (format stream "ui-wire: no wire at ~A: ~A"
                     (wire-dial-error-url condition) (wire-dial-error-cause condition)))))

(define-condition wire-listener-open (wire:wire-error)
  ((hosts :initarg :hosts :reader wire-listener-open-hosts
          :documentation "The hosts off loopback, a list of strings, or :ANY."))
  (:default-initargs :reason :open)
  (:documentation "A listener bound to or known by a host other machines can reach, in front of an
endpoint that takes each hello's own claim. Restart CONTINUE makes the listener anyway.")
  (:report (lambda (condition stream)
             (let ((hosts (wire-listener-open-hosts condition)))
               (format stream "ui-wire: a listener on ~A can be reached from the network, and its ~
                               endpoint has no :AUTHENTICATE: whoever dials is believed."
                       (if (eq hosts :any) "any host" (format nil "~{~A~^, ~}" hosts)))))))
