(defsystem "ui-wire"
  :version "0.16.0"
  :description "The versioned wire between a ui-protocol run and a view that is not Lisp or not in the same image: messages, their JSON encoding, at-most-once events with acknowledgements, resync, credentials and pairing, and a conformance suite for both ends (slice UW)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (
               ;; 0.12.0: a view is sent no value of a secret node
               (:version "ui-protocol" "0.14.0")
               (:version "json-protocol" "0.17.0")
               (:version "logic-protocol" "0.8.1")
               (:version "logic-backend-datalog" "0.8.1")
               ;; 0.3.0: the attach rules, the random source and the constant-time
               ;; comparison, the digest, hex and UTF-8.
               (:version "policy-protocol" "0.8.1")
               (:version "secrets-protocol" "0.4.0")
               (:version "crypto-protocol" "0.11.0")
               (:version "encoding-protocol" "0.22.2")
               ;; 0.15.0: the host of an asset's URL.
               (:version "quri" "0.8.0")
               (:version "ip-protocol" "0.4.0")
               "bordeaux-threads"
               "closer-mop")
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "channel")
               (:file "names")
               (:file "values")
               (:file "fields")
               (:file "messages")
               (:file "admission")
               (:file "memory-channel")
               (:file "stream-channel")
               (:file "post-channel")
               (:file "credentials")
               (:file "assets")
               (:file "attach-policy")
               (:file "endpoint")
               (:file "view-tree")
               (:file "view"))
  :in-order-to ((test-op (test-op "ui-wire/tests"))))

(defsystem "ui-wire/conformance"
  :description "The conformance suite of ui-wire: the conformance program on a headless run, the script runner for both ends, the scripts and protocol.json as static files"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-wire"
               (:version "ui-protocol" "0.7.0")
               "ui-protocol/headless"
               (:version "json-protocol" "0.17.0"))
  :serial t
  ;; A skeleton: the solver adds files to the module "conformance".
  :components ((:module "conformance"
                :serial t
                :components ((:file "package")
                             (:file "harness")
                             (:file "program")
                             (:file "reference")
                             (:file "runner")))
               (:module "data"
                :pathname "tests/conformance"
                :components
                        ((:static-file "protocol.json")
                         (:static-file "values.json")
                         (:module "gallery"
                          :components ((:static-file "counter.json") (:static-file "form.json")
                                       (:static-file "todo.json") (:static-file "browser.json")
                                       (:static-file "windows.json") (:static-file "clock.json")
                                       (:static-file "unlabelled.json") (:static-file "catalog.json")
                                       (:static-file "vocabulary.json") (:static-file "selection.json")
                                       ;; of ui-layout's gallery
                                       (:static-file "workbench.json") (:static-file "dialog.json")))
                         (:module "1.2"
                          :components
                                  ((:module "run"
                                    :components ((:static-file "assets.json") (:static-file "assets-older.json")
                                                 (:static-file "classes.json") (:static-file "classes-no-catalog.json")
                                                 (:static-file "source-older.json") (:static-file "source-unknown.json")))
                                   (:module "view"
                                    :components ((:static-file "assets.json") (:static-file "assets-older.json")
                                                 (:static-file "classes.json") (:static-file "drop-source.json")
                                                 (:static-file "drop-source-new-run.json")
                                                 (:static-file "drop-source-older.json")))))
                         (:module "1.3"
                          :components ((:module "run"
                                        :components ((:static-file "layout.json") (:static-file "layout-older.json")
                                                     (:static-file "layout-resync.json") (:static-file "layout-return.json")
                                                     (:static-file "layout-slow.json")))
                                       (:module "view"
                                        :components ((:static-file "layout.json") (:static-file "layout-frames.json")
                                                     (:static-file "layout-malformed.json") (:static-file "layout-older.json")
                                                     (:static-file "layout-unknown.json")))))
                         (:module "run"
                          :components
                                  ((:static-file "ack-watermark.json") (:static-file "at-most-once.json")
                                   (:static-file "attach-tree.json") (:static-file "away-timeout.json")
                                   (:static-file "break-return.json") (:static-file "bye.json")
                                   (:static-file "denied-attach.json") (:static-file "denied.json")
                                   (:static-file "empty-frame.json") (:static-file "end-frame.json")
                                   (:static-file "events-results.json") (:static-file "facts.json")
                                   (:static-file "malformed.json") (:static-file "not-attached.json")
                                   (:static-file "ops-frames.json") (:static-file "other-run.json")
                                   (:static-file "queued-stale.json") (:static-file "restoration.json")
                                   (:static-file "resync.json") (:static-file "return-principal.json")
                                   (:static-file "return-unread.json")
                                   (:static-file "second-hello.json") (:static-file "take-over.json")
                                   (:static-file "token.json") (:static-file "unknown-message.json")
                                   (:static-file "version-refused.json")))
                         (:module "view"
                          :components
                                  ((:static-file "away-outbox.json") (:static-file "connecting-drop.json")
                                   (:static-file "end.json") (:static-file "fire-ack.json")
                                   (:static-file "gap-resync.json") (:static-file "held-set.json")
                                   (:static-file "hello.json") (:static-file "link-detached.json")
                                   (:static-file "new-run.json") (:static-file "no-echo.json")
                                   (:static-file "refused-version.json") (:static-file "reports.json")
                                   (:static-file "return-replay.json") (:static-file "return-report.json") (:static-file "tree-then-ops.json")
                                   (:static-file "unknown-message.json")
                                   ;; wire 1.1
                                   (:static-file "credential-unasked.json")
                                   (:static-file "hello-minor.json")
                                   (:static-file "pairing.json")
                                   (:static-file "pairing-no-credential.json")
                                   (:static-file "pairing-once.json")
                                   (:static-file "pairing-refused.json")
                                   (:static-file "return-expired.json")
                                   (:static-file "return-revoked.json")
                                   (:static-file "session-expired.json")
                                   (:static-file "session-revoked.json")))))))

(defsystem "ui-wire/sessions"
  :description "Records the galleries of ui-protocol and ui-layout as scripts of ui-wire's conformance suite for a view end"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-wire" (:version "ui-protocol" "0.14.0") "ui-protocol/headless" "ui-protocol/gallery"
               ;; 0.5.0: its two programs, :workbench and :dialog
               (:version "ui-layout" "0.5.0") "ui-layout/gallery"
               (:version "json-protocol" "0.17.0"))
  :pathname "sessions"
  :serial t
  :components ((:file "package")
               (:file "sessions")))

(defsystem "ui-wire/tests"
  :depends-on ("ui-wire" "ui-wire/conformance"
               "ui-wire/sessions"
               (:version "ui-protocol" "0.26.0") "ui-protocol/headless" "ui-protocol/gallery"
               (:version "ui-layout" "0.7.0") "ui-layout/gallery"
               (:version "json-protocol" "0.17.0")
               (:version "logic-protocol" "0.8.1")
               (:version "policy-protocol" "0.8.1")
               (:version "secrets-protocol" "0.4.0")
               (:version "crypto-protocol" "0.11.0")
               (:version "encoding-protocol" "0.22.2")
               "log-protocol"
               "bordeaux-threads"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  ;; The contract: this list is final, but for the tests a review adds.
  :components ((:file "package")
               (:file "value-test")
               (:file "message-test")
               (:file "admission-test")
               (:file "channel-test")
               (:file "endpoint-test")
               (:file "view-test")
               (:file "session-test")
               (:file "conformance-test")
               (:file "condition-test")
               (:file "review-test")
               ;; 0.3.0, wire 1.1: pairing and credentials.
               (:file "credential-test")
               (:file "pairing-test")
               (:file "attach-policy-test")
               (:file "pairing-review-test")
               (:file "secret-wire-test")
               ;; 0.7.0: the view end of wire 1.1.
               (:file "view-pairing-test")
               (:file "suite-data-test")
               ;; 0.9.0, wire 1.2.
               (:file "older-ends-test")
               (:file "wire-1-2-test")
               (:file "limits-test")
               (:file "return-test")
               (:file "notes-test")
               (:file "fact-limits-test")
               (:file "layout-test")
               (:file "note-limits-test")
               (:file "gone-views-test")
               ;; 0.16.0: a channel with no socket and no thread (ui-wire#47).
               (:file "post-channel-test")
               (:static-file "older-ends.txt"))
  :perform (test-op (o c)
                    ;; RUN-SUITE, not RUN: ROVE:RUN calls LOAD-SYSTEM, a recursive OPERATE
                    ;; inside this perform. TEST-OP already loaded the system.
                    (unless (symbol-call :rove :run-suite :ui-wire/tests)
                      (error "tests failed for ~A" (component-name c)))))

;;; The wire over a WebSocket (ui-wire#3; cl-stack ui.md, "ui-wire/ws contract").
;;; The component list is a skeleton: add files after the package.
(defsystem "ui-wire/ws"
  :version "0.10.0"
  :description "ui-wire over a WebSocket: a wire-channel on a ws-protocol connection, a dial for a view, a listener for an endpoint"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-wire"
               (:version "ws-protocol" "0.10.0")
               (:version "ws-backend-websocket-driver" "0.14.0")
               "ws-backend-websocket-driver/server"
               (:version "http-server-protocol" "0.9.0")
               "http-server-backend-hunchentoot"
               "policy-protocol"
               "bordeaux-threads")
  :pathname "ws"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "channel")
               (:file "dial")
               (:file "names")
               (:file "origin")
               (:file "listener"))
  :in-order-to ((test-op (test-op "ui-wire/ws/tests"))))

(defsystem "ui-wire/ws/tests"
  :depends-on ("ui-wire/ws" "ui-wire/conformance"
               (:version "ui-protocol" "0.7.0") "ui-protocol/headless"
               "bordeaux-threads"
               "usocket"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests/ws"
  :serial t
  :components ((:file "package")
               (:file "ws-channel-test")
               (:file "ws-listener-test")
               (:file "ws-cleartext-test")
               (:file "ws-review-test")
               (:file "ws-session-test")
               (:file "ws-limits-test")
               (:file "ws-return-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run-suite :ui-wire/ws/tests)
                      (error "tests failed for ~A" (component-name c)))))
