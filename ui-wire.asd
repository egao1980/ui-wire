(defsystem "ui-wire"
  :version "0.0.1"
  :description "The versioned wire between a ui-protocol run and a view that is not Lisp or not in the same image: messages, their JSON encoding, at-most-once events with acknowledgements, resync, and a conformance suite for both ends (slice UW)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.7.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")))
