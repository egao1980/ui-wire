(in-package #:ui-wire)

;;; Who may attach, as policy-protocol rules (cl-stack ui.md, "The attach decision"). The
;;; endpoint finds the facts of a hello, these rules decide, and the endpoint carries the
;;; decision out. The rules stay in the subset policy-protocol:POLICY-TO-LISP compiles.

(defparameter *attach-policy*
  (policy-protocol:parse-policy
   '(policy-protocol:defpolicy wire-attach (:combining :forbid-overrides)
     (:default (:forbid :id "denied" :feedback "the run does not admit this view"))
     (:forbid :id "version" :when (:version :none) :feedback "no version in common")
     (:forbid :id "pairing" :when (:credential :bad-code)
      :feedback "the code is not accepted")
     (:forbid :id "expired" :when (:and (:credential :expired) (:minor 1))
      :feedback "the credential has expired")
     (:forbid :id "revoked" :when (:and (:credential :revoked) (:minor 1))
      :feedback "the credential is revoked")
     (:forbid :id "token"
      :when (:or (:credential :refused) (:credential :expired) (:credential :revoked))
      :feedback "not accepted")
     (:forbid :id "ended" :when (:run :ended) :feedback "the run has ended")
     ;; The run names its own display so, though UI-VIEWS does not list it. A peer with that
     ;; id would read and write the display's restoration record.
     (:forbid :id "display" :when (:view :display)
      :feedback "the view is not one of this wire")
     ;; A view is bound to the credential that attached it: another one of the same principal
     ;; does not take it over.
     (:forbid :id "foreign-view" :when (:or (:view :foreign) (:view :anothers))
      :feedback "the view is not one of this wire")
     (:forbid :id "other-principal" :when (:and (:view :own) (:principal :other))
      :feedback "the view belongs to another principal")
     (:permit :id "return" :when (:and (:view :own) (:principal :same)))
     (:permit :id "new-view" :when (:view :new))))
  "The built-in attach rules. Among the forbids that hold the first decides. No rule names the
action: POLICY-TO-LISP compiles no rule on one, and \"attach\" is the only one asked.")

(defun wire-attach-policy ()
  "The rules an endpoint decides by whether a hello attaches, a policy-protocol POLICY. The
action is \"attach\"; the facts are in the context:

  (:version V)     :common or :none
  (:minor N)       0, or a fact for each minor of the channel from 1 on: (:minor 1) and
                   (:minor 2) on one of 1.2
  (:credential C)  :open, :accepted, :refused, :expired, :revoked or :bad-code
  (:run R)         :live or :ended
  (:view W)        :display, :own, :anothers, :foreign or :new
  (:principal P)   :same or :other, for an :own view

A view of the endpoint is :ANOTHERS when a credential of the store attached it and the hello
did not present that one, else :OWN. The id of a rule that forbids is the reason of the
refusal when the wire has such a reason, else the reason is DENIED; its feedback is the text.
On a channel of minor 0 the ids PAIRING, EXPIRED and REVOKED, reasons of 1.1, are told as
TOKEN. :ATTACH-RULES of MAKE-WIRE-ENDPOINT are laid on these and can only forbid more."
  *attach-policy*)

(defun attach-policy-with (rules)
  "The built-in rules with RULES, a policy of the program's or NIL, as an inner layer."
  (if rules
      (policy-protocol:make-layered-policy (wire-attach-policy) rules)
      (wire-attach-policy)))

(defparameter *refusal-reasons*
  '(:version :pairing :expired :revoked :token :ended :denied :malformed :not-attached)
  "The reasons of a REFUSED.")

(defparameter *reasons-in-1.0*
  '((:pairing . :token) (:expired . :token) (:revoked . :token))
  "The reasons 1.1 added, each with the one an end of 1.0 is told in its place. The built-in
rules see to that themselves; a program's rule may have the id of any reason.")

(defparameter *refusals*
  '((:malformed . "no message")
    (:not-attached . "say hello first"))
  "The texts of the reasons that no attach rule has. None repeats what the peer sent.")

(defun refusal-text (reason)
  "The text of REASON: the feedback of the built-in rule of that name, if there is one."
  (let* ((policy (wire-attach-policy))
         (rule (find (wire-name reason)
                     (cons (policy-protocol:policy-default-rule policy)
                           (policy-protocol:policy-rules policy))
                     :key #'policy-protocol:policy-rule-id :test #'equal)))
    (or (and rule (policy-protocol:policy-rule-feedback rule))
        (cdr (assoc reason *refusals*))
        "refused")))

(defun attach-verdict (policy facts)
  "What POLICY decides on FACTS: :RETURN or :NEW-VIEW, the permit that holds; or :REFUSE, the
reason, one that the minor of the channel has, and the text."
  (let* ((decision (policy-protocol:evaluate-policy
                    policy
                    (policy-protocol:make-policy-request :action "attach" :context facts)))
         (rule (policy-protocol:decision-rule decision))
         (id (and rule (policy-protocol:policy-rule-id rule))))
    (flet ((named (keywords) (find id keywords :key #'wire-name :test #'equal)))
      (or (and (eq (policy-protocol:decision-effect decision) :permit)
               (named '(:return :new-view)))
          (let* ((named (or (named *refusal-reasons*) :denied))
                 (reason (or (and (eql (second (assoc :minor facts)) 0)
                                  (cdr (assoc named *reasons-in-1.0*)))
                             named)))
            (values :refuse reason (or (policy-protocol:decision-feedback decision)
                                       (refusal-text reason))))))))
