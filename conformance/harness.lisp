(in-package #:ui-wire.conformance)

;;; The harness protocol: what the script runner asks of the end under test.
;;; The reference harnesses (the Lisp run end, the Lisp view end) are methods
;;; on classes of this system; a test may pass its own harness.

(defgeneric conformance-connect (harness)
  (:documentation "Open a new channel to the end under test and return the suite's end of it
(a UI-WIRE:WIRE-CHANNEL). A view end says hello on it."))

(defgeneric conformance-break (harness)
  (:documentation "Drop the current channel, as a network would: no bye."))

(defgeneric conformance-do (harness op step)
  (:documentation "Perform the do step OP (a string) outside the wire. STEP is the step's
JSON object as json-protocol decodes it."))

(defgeneric conformance-state (harness)
  (:documentation "The state of a view end as a JSON tree: an object with the keys link,
commit, run, view, outbox, results, rules and tree."))

(defgeneric conformance-settle (harness)
  (:documentation "Let the end under test handle what it was sent and write what it owes."))

(defgeneric conformance-close (harness)
  (:documentation "Release what HARNESS holds (stop its run). Called once after the script.")
  (:method (harness) (declare (ignore harness)) nil))
