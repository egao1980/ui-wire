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
   #:wire-refused #:wire-error-versions #:wire-endpoint-authenticated-p))
