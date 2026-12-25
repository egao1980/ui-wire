(defpackage #:ui-wire.ws
  (:use #:cl)
  (:nicknames #:stack-ui-wire-ws)
  (:documentation "The wire over a WebSocket: a channel on a ws-protocol connection, a dial for
the view end and a listener for an endpoint.
Contract: cl-stack docs/capabilities/ui.md, section \"ui-wire/ws contract\".")
  (:export
   ;; the subprotocol
   #:+wire-subprotocol+
   ;; the channel
   #:ws-channel #:make-ws-channel #:ws-channel-connection
   ;; the view end
   #:wire-dial #:wire-dial-error #:wire-dial-error-url #:wire-dial-error-cause
   ;; the run end
   #:wire-listener #:make-wire-listener #:start-wire-listener #:stop-wire-listener
   #:with-wire-listener
   #:wire-listener-port #:wire-listener-url #:wire-listener-running-p
   #:wire-listener-endpoint #:wire-listener-on-accept #:wire-listener-app
   #:wire-listener-open))
