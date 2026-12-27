(defpackage #:ui-wire.ws
  (:use #:cl)
  (:local-nicknames (#:wire #:ui-wire) (#:server #:http-server-protocol)
                    (#:policy #:policy-protocol))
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
   #:wire-listener-endpoint #:wire-listener-hosts #:wire-listener-on-accept
   #:wire-listener-app
   #:wire-listener-open #:wire-listener-open-hosts #:wire-listener-cleartext #:wire-listener-cleartext-hosts #:wire-dial-error-status #:wire-dial-error-answer #:resume-wire-listener #:wire-listener-accepting-p))
