(defpackage #:ui-wire.conformance
  (:use #:cl)
  (:documentation "The conformance suite of the wire: the conformance program, the script
runner for both ends and the harness protocol an implementation under test answers.")
  (:export
   ;; the program and the reference run end
   #:conformance-program #:make-conformance-run
   ;; scripts and reports
   #:conformance-scripts #:run-conformance-script
   #:conformance-gallery-sessions #:conformance-value-vectors
   #:conformance-report-passed-p #:conformance-report-failures #:conformance-report-script
   ;; the harness protocol
   #:conformance-connect #:conformance-break #:conformance-do
   #:conformance-state #:conformance-settle #:conformance-close))
