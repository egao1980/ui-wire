(defpackage #:ui-wire.sessions
  (:use #:cl)
  (:documentation "Sessions of the galleries of ui-protocol and ui-layout as scripts of the conformance suite.")
  (:export #:gallery-session-names #:record-gallery-session #:gallery-session-text
           #:gallery-sessions-directory #:gallery-session-pathname #:write-gallery-sessions
           #:gallery-session-unknown #:gallery-session-unknown-name))

(in-package #:ui-wire.sessions)

(define-condition gallery-session-unknown (ui-wire:wire-error)
  ((name :initarg :name :reader gallery-session-unknown-name
         :documentation "The name that is no session."))
  (:default-initargs :reason :unknown)
  (:documentation "A name that is no gallery session. Restart USE-VALUE: another name."))
