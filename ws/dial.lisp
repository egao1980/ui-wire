(in-package #:ui-wire.ws)

(defun ws-backend (backend)
  "BACKEND, or the ws-protocol default, or a new websocket-driver backend."
  (or backend ws-protocol:*ws-backend*
      (ws-backend-websocket-driver:make-websocket-driver-backend)))

(defun wire-dial (url &key backend headers (verify t) ca-path)
  "A WS-CHANNEL to the listener at URL, ws:// or wss://, for WIRE-VIEW-CONNECT.

BACKEND: a ws-protocol backend. HEADERS: an alist added to the handshake. VERIFY, CA-PATH:
how a wss:// server's certificate is checked, as in WS:CONNECT. No answer, a refusal or a
server that does not select +WIRE-SUBPROTOCOL+ signals WIRE-DIAL-ERROR. It dials once: to
connect again, dial again and give the view the new channel."
  (flet ((fail (cause) (error 'wire-dial-error :url url :cause cause)))
    (let ((connection (handler-case
                          (ws:connect url :backend (ws-backend backend) :headers headers
                                          :protocols (list +wire-subprotocol+)
                                          :verify verify :ca-path ca-path)
                        (ws-protocol:ws-error (condition) (fail condition)))))
      (unless (equal (ws:connection-protocol connection) +wire-subprotocol+)
        (hang-up (make-ws-channel connection))
        (fail (make-condition 'ws-protocol:ws-handshake-error
                              :message (format nil "the server did not select the subprotocol ~A"
                                               +wire-subprotocol+))))
      (make-ws-channel connection))))
