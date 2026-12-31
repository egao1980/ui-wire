(defpackage #:ui-wire
  (:use #:cl)
  (:nicknames #:stack-ui-wire)
  (:documentation "The wire between a ui-protocol run and a view outside its image (slice UW).
Contract: cl-stack docs/capabilities/ui.md, section UW contract.")
  (:export
   ;; values and names
   #:wire-value #:wire-datum #:wire-name #:wire-keyword
   #:wire-op #:wire-op-datum
   ;; messages, versions
   #:encode-message #:decode-message
   #:wire-message-types #:wire-reserved-types #:wire-versions
   ;; admission
   #:wire-admission-rules #:wire-admission-table
   ;; channels
   #:wire-channel #:channel-send #:channel-receive #:channel-close #:channel-open-p
   #:make-memory-channel-pair #:make-stream-channel
   ;; the run end
   #:wire-endpoint #:make-wire-endpoint #:wire-endpoint-run #:wire-endpoint-run-id
   #:wire-endpoint-connections #:wire-view-acked
   #:wire-connection #:wire-accept #:wire-pump #:wire-serve
   #:wire-connection-state #:wire-connection-view #:wire-connection-capabilities
   #:wire-transport
   ;; the view end
   #:wire-view #:make-wire-view #:wire-view-connect #:wire-view-pump
   #:wire-view-id #:wire-view-link #:wire-view-commit #:wire-view-run-id #:wire-view-version
   #:wire-view-tree #:wire-view-frames #:wire-view-rules
   #:wire-view-fire #:wire-view-outbox #:wire-view-results #:wire-view-resend
   #:wire-view-note #:wire-view-restoration #:wire-view-set-fact
   #:wire-view-close #:wire-view-refusal
   ;; conditions
   #:wire-error #:wire-error-reason #:wire-error-text
   #:wire-encode-error #:wire-error-datum
   #:wire-decode-error #:wire-error-source
   #:wire-channel-closed #:wire-error-channel
   #:wire-refused #:wire-error-versions #:wire-endpoint-authenticated-p
   ;; pairing and credentials (0.3.0, wire 1.1; cl-stack ui.md, "ui-wire pairing and
   ;; credentials contract")
   #:credential-store #:make-credential-store
   #:credential #:issue-credential #:list-credentials #:revoke-credential
   #:credential-id #:credential-name #:credential-principal
   #:credential-issued #:credential-expires #:credential-revoked-p #:credential-state
   #:issue-pairing-code #:pairing-code-live-p #:revoke-pairing-code #:pairing-url
   #:wire-credential-error
   #:wire-attach-policy #:wire-endpoint-credentials #:wire-connection-credential #:wire-view-token #:wire-view-credential-life #:wire-view-detach-reason #:wire-asset-error #:wire-error-asset #:wire-view-assets #:wire-view-asset-url #:wire-view-class-ancestors #:wire-view-drop #:wire-connection-close #:wire-endpoint-max-message-size #:wire-endpoint-assets #:wire-view-rectangle #:wire-send-layout #:post-channel #:make-post-channel #:post-channel-deliver))
