(in-package #:ui-wire)

;;; The conditions of the wire. A peer's bad message is never one of these on
;;; the run end: there it is answered as data (UW contract, admission).

(define-condition wire-error (error)
  ((reason :initarg :reason :initform nil :reader wire-error-reason)
   (text :initarg :text :initform nil :reader wire-error-text))
  (:documentation "Base of the wire's errors. REASON is a keyword, TEXT a sentence or NIL.")
  (:report (lambda (condition stream)
             (format stream "ui-wire: ~(~A~)~@[: ~A~]"
                     (wire-error-reason condition) (wire-error-text condition)))))

(define-condition wire-encode-error (wire-error)
  ((datum :initarg :datum :initform nil :reader wire-error-datum))
  (:documentation "DATUM has no wire form. Restart USE-VALUE: encode another datum in its place."))

(define-condition wire-decode-error (wire-error)
  ((source :initarg :source :initform nil :reader wire-error-source))
  (:documentation "SOURCE (a text or a JSON tree) is no message or no wire value. Reason
:MALFORMED, or :UNKNOWN-SYMBOL with the restart USE-VALUE (the datum to take instead)."))

(define-condition wire-channel-closed (wire-error)
  ((channel :initarg :channel :initform nil :reader wire-error-channel))
  (:documentation "CHANNEL-SEND on a channel that is closed."))

(define-condition wire-credential-error (wire-error) ()
  (:documentation "The credential store, PAIRING-URL or MAKE-WIRE-VIEW cannot do what it was
asked. Reasons: :UNKNOWN (restart CONTINUE: nothing is revoked), :NOT-A-CODE (restart
USE-VALUE: a code in its place), :NOT-A-STRING (a view's token or pairing code; restart
USE-VALUE: a string), :URL (the URL has a fragment already), :RANDOM (the random source did
not give the octets). It does not hold what the function was handed, which may be a secret."))

(define-condition wire-asset-error (wire-error)
  ((name :initarg :name :reader wire-error-asset :documentation "The name of the asset."))
  (:documentation "MAKE-WIRE-ENDPOINT does not tell views of the asset NAME. Reasons: :NAME (no
string, or an empty one), :URL (not an address a view may be told: see MAKE-WIRE-ENDPOINT).
Restarts: USE-VALUE, another URL (reason :URL); CONTINUE, leave the asset out. The URL is not
in the report: it may hold a secret."))

(define-condition wire-refused (wire-error)
  ((versions :initarg :versions :initform nil :reader wire-error-versions))
  (:documentation "The run end refused the view's hello. Signalled from WIRE-VIEW-PUMP with
the restarts CONTINUE and USE-VALUE (a list of major versions)."))

(loop for (reader text)
        in '((wire-error-reason "The reason of a WIRE-ERROR, a keyword.")
             (wire-error-text "The sentence that explains a WIRE-ERROR, or NIL.")
             (wire-error-datum "The datum of a WIRE-ENCODE-ERROR: it has no wire form.")
             (wire-error-source "The text or the JSON tree a WIRE-DECODE-ERROR is about.")
             (wire-error-channel "The closed channel of a WIRE-CHANNEL-CLOSED.")
             (wire-error-versions "The majors the run of a WIRE-REFUSED speaks, or NIL."))
      do (setf (documentation reader 'function) text))
