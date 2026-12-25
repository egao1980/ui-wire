(in-package #:ui-wire)

;;; The channel seam: whole messages, each one JSON document as a string, in
;;; order. A socket, a WebSocket or an SSE stream is a subclass in the system
;;; that owns that transport.

(defclass wire-channel () ()
  (:documentation "One end of a channel that carries whole messages as strings."))

(defgeneric channel-send (channel text)
  (:documentation "Send TEXT, one message. Any thread. A closed channel: WIRE-CHANNEL-CLOSED."))

(defgeneric channel-receive (channel &key timeout)
  (:documentation "The next message as a string; NIL when none came within TIMEOUT seconds
(default 0); :EOF when the channel is closed and what was sent has been read."))

(defgeneric channel-close (channel)
  (:documentation "Close CHANNEL. Idempotent. The peer reads :EOF after what was sent."))

(defgeneric channel-open-p (channel)
  (:documentation "True until CHANNEL is closed by either end."))
