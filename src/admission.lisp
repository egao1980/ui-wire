(in-package #:ui-wire)

;;; Admission: what an end does with an inbound message, by its state and the
;;; message's type. The table is a rule set of logic-protocol, evaluated for every
;;; message on logic-protocol:*logic-backend*.
;;;
;;; Facts: (:end END) (:state STATE) (:message TYPE) (:known TYPE) (:malformed).
;;; Verdicts: (:verdict RANK ACTION REASON); the lowest rank wins.

(defparameter *states*
  '((:run :handshake :attached :closed)
    (:view :connecting :connected :away :detached))
  "The states of each end.")

(defun wire-admission-rules ()
  "The default admission rules, a fresh list of logic-protocol RULE forms. They conclude
(:verdict RANK ACTION REASON) with ranks 10 to 50; a program's own rule with a lower
rank overrides them."
  (copy-tree
   '(;; run end, before an accepted hello
     (logic-protocol:rule (:verdict 10 :handle :none)
      :- (:end :run) (:state :handshake) (:message :hello))
     (logic-protocol:rule (:verdict 20 :refuse :malformed)
      :- (:end :run) (:state :handshake) (:malformed))
     (logic-protocol:rule (:verdict 50 :refuse :not-attached)
      :- (:end :run) (:state :handshake))
     ;; run end, attached
     (logic-protocol:rule (:verdict 10 :notice :malformed)
      :- (:end :run) (:state :attached) (:message :hello))
     (logic-protocol:rule (:verdict 20 :handle :none)
      :- (:end :run) (:state :attached) (:message ?type) (:known ?type))
     (logic-protocol:rule (:verdict 30 :notice :malformed)
      :- (:end :run) (:state :attached) (:malformed))
     (logic-protocol:rule (:verdict 50 :notice :unknown-message)
      :- (:end :run) (:state :attached))
     (logic-protocol:rule (:verdict 50 :drop :none)
      :- (:end :run) (:state :closed))
     ;; view end, hello sent
     (logic-protocol:rule (:verdict 10 :handle :none)
      :- (:end :view) (:state :connecting) (:message :welcome))
     (logic-protocol:rule (:verdict 10 :handle :none)
      :- (:end :view) (:state :connecting) (:message :refused))
     (logic-protocol:rule (:verdict 50 :drop :none)
      :- (:end :view) (:state :connecting))
     ;; view end, connected
     (logic-protocol:rule (:verdict 10 :notice :malformed)
      :- (:end :view) (:state :connected) (:message :welcome))
     (logic-protocol:rule (:verdict 10 :notice :malformed)
      :- (:end :view) (:state :connected) (:message :refused))
     (logic-protocol:rule (:verdict 20 :handle :none)
      :- (:end :view) (:state :connected) (:message ?type) (:known ?type))
     (logic-protocol:rule (:verdict 30 :notice :malformed)
      :- (:end :view) (:state :connected) (:malformed))
     (logic-protocol:rule (:verdict 50 :notice :unknown-message)
      :- (:end :view) (:state :connected))
     (logic-protocol:rule (:verdict 50 :drop :none)
      :- (:end :view) (:state :away))
     (logic-protocol:rule (:verdict 50 :drop :none)
      :- (:end :view) (:state :detached)))))

(defun admission-program (end rules)
  "The logic program END judges its messages with. It is only read afterwards."
  (logic-protocol:make-program
   :rules rules
   :facts (cons (list :end end)
                (mapcar (lambda (type) (list :known type)) (types-towards end)))))

(defun verdict (program state what)
  "What to do in STATE with WHAT, a type of the table, :UNKNOWN or :MALFORMED: the action
and its reason, as two values. No rule concludes anything: :DROP."
  (let ((best (first (logic-protocol:query
                      program '(:verdict ?rank ?action ?reason)
                      :limit 1
                      :assume (list* (list :state state)
                                     (case what
                                       (:unknown '())
                                       (:malformed '((:malformed)))
                                       (t (list (list :message what)))))))))
    (if best
        (values (cdr (assoc '?action best)) (cdr (assoc '?reason best)))
        (values :drop :none))))

(defun wire-admission-table (&optional (rules (wire-admission-rules)))
  "RULES resolved: ((end state what action reason) ...) for each end, each of its states,
each type of the message table, :UNKNOWN and :MALFORMED. REASON is NIL for :NONE."
  (loop with whats = (append (mapcar #'first *messages*) '(:unknown :malformed))
        for (end . states) in *states*
        for program = (admission-program end rules)
        append (loop for state in states
                     append (loop for what in whats
                                  collect (multiple-value-bind (action reason)
                                              (verdict program state what)
                                            (list end state what action
                                                  (if (eq reason :none) nil reason)))))))

;;; ---- Judging a text ----

(defparameter *max-message-size* 1048576
  "The characters one message, or one line of a stream channel, may have by default.")

(deftype size-limit ()
  "A bound in characters, or NIL for none."
  '(or null (integer 1)))

(defun read-message (text limit)
  "TEXT decoded, and what it is to the admission rules: a type, :UNKNOWN or :MALFORMED. A
TEXT of more than LIMIT characters is :MALFORMED and is not decoded."
  (if (and limit (> (length text) limit))
      (values nil :malformed)
      (handler-case (let* ((message (decode-message text))
                           (type (getf message :type)))
                      (values message (if (keywordp type) type :unknown)))
        (wire-decode-error () (values nil :malformed)))))

(defun notice (reason message)
  "The ERROR message that answers MESSAGE, NIL for one that did not decode."
  (let ((type (getf message :type)))
    (list :type :error :reason reason
                       :of (if (symbolp type) (and type (wire-name type)) type)
                       :text (wire-name reason))))

(defgeneric end-program (end)
  (:documentation "The admission program of END, a WIRE-CONNECTION or a WIRE-VIEW."))

(defgeneric end-state (end)
  (:documentation "The state of END, as the admission rules name it."))

(defgeneric end-limit (end)
  (:documentation "The characters a message to END may have, or NIL for any number."))

(defgeneric say (end message)
  (:documentation "Send MESSAGE, a plist, to the peer of END."))

(defgeneric turn-away (end reason message)
  (:documentation "The verdict :REFUSE: tell the peer REASON and end the channel."))

(defgeneric handle-message (end type message)
  (:documentation "The verdict :HANDLE: END does what MESSAGE of TYPE asks for.")
  ;; Only a program's own rules admit what an end has no method for.
  (:method (end type message)
    (declare (ignore type))
    (say end (notice :unknown-message message))))

(defun handle-text (end text)
  "Judge the inbound TEXT and carry the verdict out."
  (multiple-value-bind (message what) (read-message text (end-limit end))
    (multiple-value-bind (action reason) (verdict (end-program end) (end-state end) what)
      (ecase action
        (:handle (handle-message end what message))
        (:notice (say end (notice reason message)))
        (:refuse (turn-away end reason message))
        (:drop nil)))))
