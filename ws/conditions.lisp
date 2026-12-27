(in-package #:ui-wire.ws)

(define-condition wire-dial-error (wire:wire-error)
  ((url :initarg :url :reader wire-dial-error-url)
   (cause :initarg :cause :reader wire-dial-error-cause))
  (:default-initargs :reason :unreachable)
  (:documentation "WIRE-DIAL opened no wire to URL. CAUSE is the ws-protocol condition that says why.
WIRE-DIAL-ERROR-STATUS and WIRE-DIAL-ERROR-ANSWER say what a server that refused has answered.")
  (:report (lambda (condition stream)
             (let ((status (wire-dial-error-status condition)))
               (format stream "ui-wire: no wire at ~A: ~:[~A~;~:*the server answered ~D~@[: ~A~]~]"
                       (wire-dial-error-url condition) status
                       (if status
                           (wire-dial-error-answer condition)
                           (wire-dial-error-cause condition)))))))

(defun wire-dial-error-status (condition)
  "The HTTP status with which the server refused the handshake, or NIL when it gave none."
  (let ((cause (wire-dial-error-cause condition)))
    (and (typep cause 'ws-protocol:ws-handshake-error)
         (ws-protocol:ws-handshake-error-status cause))))

(defconstant +max-answer-length+ 200
  "The characters of a server's answer that WIRE-DIAL-ERROR-ANSWER shows.")

(defun unprintable-p (character)
  "True for a control character and for one that only steers how others are shown."
  (let ((code (char-code character)))
    (or (<= code #x20) (<= #x7F code #xA0) (= code #xAD) (= code #x61C)
        (<= #x200B code #x200F) (<= #x2028 code #x202E) (<= #x2060 code #x206F)
        (= code #xFEFF) (<= #xFFF9 code #xFFFB))))

(defun plain-line (text)
  "TEXT as one line of printable characters, or NIL when it has none."
  (let ((line (format nil "~{~A~^ ~}"
                      (remove "" (uiop:split-string (substitute-if #\Space #'unprintable-p text)
                                                    :separator " ")
                              :test #'string=))))
    (cond ((string= line "") nil)
          ((<= (length line) +max-answer-length+) line)
          (t (concatenate 'string (subseq line 0 +max-answer-length+) "...")))))

(defun wire-dial-error-answer (condition)
  "The text with which the server refused the handshake, or NIL. It is the server's word, whoever
that is: one line, 200 characters at most, without control characters. The whole of it is in
the cause, WS-HANDSHAKE-ERROR-ANSWER."
  (let* ((cause (wire-dial-error-cause condition))
         (answer (and (typep cause 'ws-protocol:ws-handshake-error)
                      (ws-protocol:ws-handshake-error-answer cause))))
    (and answer (plain-line answer))))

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

(define-condition wire-listener-cleartext (wire:wire-error)
  ((hosts :initarg :hosts :reader wire-listener-cleartext-hosts
          :documentation "The hosts off loopback, a list of strings, or :ANY."))
  (:default-initargs :reason :cleartext)
  (:documentation "A listener that speaks cleartext is about to listen on, or is known by, a host
other machines can reach, in front of an endpoint with a credential store. A token in a hello,
and the new one a pairing tells, can be read on the way. Restart CONTINUE listens anyway:
that is for a listener behind a proxy that ends TLS.")
  (:report (lambda (condition stream)
             (let ((hosts (wire-listener-cleartext-hosts condition)))
               (format stream "ui-wire: a listener on ~A speaks cleartext, and its endpoint has ~
                               credentials: who can read the network reads its tokens. Use TLS."
                       (if (eq hosts :any) "any host" (format nil "~{~S~^, ~}" hosts)))))))
