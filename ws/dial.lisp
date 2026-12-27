(in-package #:ui-wire.ws)

(defun ws-backend (backend &optional limit)
  "BACKEND, or the ws-protocol default, or a new websocket-driver backend. LIMIT: the characters
a message to the new one may have; a character is four octets at most."
  (or backend ws-protocol:*ws-backend*
      (if limit
          (let ((octets (* 4 limit)))
            (ws-backend-websocket-driver:make-websocket-driver-backend
             :max-message-size octets :max-frame-size octets))
          (ws-backend-websocket-driver:make-websocket-driver-backend))))

(defun wire-dial (url &key backend headers (verify t) ca-path
                        (max-inbox-size +default-max-inbox-size+)
                        (max-outbox-size +default-max-outbox-size+))
  "A WS-CHANNEL to the listener at URL, ws:// or wss://, for WIRE-VIEW-CONNECT.

BACKEND: a ws-protocol backend. HEADERS: an alist added to the handshake. VERIFY, CA-PATH:
how a wss:// server's certificate is checked, as in WS:CONNECT. MAX-INBOX-SIZE,
MAX-OUTBOX-SIZE: as in MAKE-WS-CHANNEL. No answer, a refusal or a server that does not select
+WIRE-SUBPROTOCOL+ signals WIRE-DIAL-ERROR; WIRE-DIAL-ERROR-STATUS and WIRE-DIAL-ERROR-ANSWER
are what a refusal said. It dials once: to connect again, dial again and give the view the
new channel. CHANNEL-CLOSE waits up to a second for the last texts to be written."
  (check-type url string)
  (check-type max-inbox-size queue-limit)
  (check-type max-outbox-size queue-limit)
  (flet ((fail (cause) (error 'wire-dial-error :url url :cause cause)))
    (let ((connection (handler-case
                          (ws:connect url :backend (ws-backend backend) :headers headers
                                          :protocols (list +wire-subprotocol+)
                                          :verify verify :ca-path ca-path)
                        (ws-protocol:ws-error (condition) (fail condition)))))
      (unless (equal (ws:connection-protocol connection) +wire-subprotocol+)
        (hang-up (open-channel connection))
        (fail (make-condition 'ws-protocol:ws-handshake-error
                              :message (format nil "the server did not select the subprotocol ~A"
                                               +wire-subprotocol+))))
      (open-channel connection :lingers t :max-inbox-size max-inbox-size
                               :max-outbox-size max-outbox-size))))
