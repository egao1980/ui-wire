(in-package #:ui-wire/tests)

;;; Admission: what an end does with an inbound message, by its state and the
;;; message's type. The rules are logic-protocol data; the table below is the
;;; contract's own statement of their outcome, written without them.

(defparameter *states*
  '((:run :handshake :attached :closed)
    (:view :connecting :connected :away :detached)))

(defun travels-to (end type)
  "True when TYPE of the message table travels towards END."
  (member (getf (rest (assoc type (wire:wire-message-types))) :direction)
          (list :both (ecase end (:run :to-run) (:view :to-view)))))

(defun expected-verdict (end state what)
  "(action reason) for WHAT (a type, :unknown or :malformed) arriving at END in STATE."
  (ecase end
    (:run
     (ecase state
       (:handshake (case what
                     (:hello '(:handle nil))
                     (:malformed '(:refuse :malformed))
                     (t '(:refuse :not-attached))))
       (:attached (cond ((eq what :malformed) '(:notice :malformed))
                        ((eq what :hello) '(:notice :malformed))
                        ((eq what :unknown) '(:notice :unknown-message))
                        ((travels-to :run what) '(:handle nil))
                        (t '(:notice :unknown-message))))
       (:closed '(:drop nil))))
    (:view
     (ecase state
       (:connecting (if (member what '(:welcome :refused)) '(:handle nil) '(:drop nil)))
       (:connected (cond ((eq what :malformed) '(:notice :malformed))
                         ((member what '(:welcome :refused)) '(:notice :malformed))
                         ((eq what :unknown) '(:notice :unknown-message))
                         ((travels-to :view what) '(:handle nil))
                         (t '(:notice :unknown-message))))
       ((:away :detached) '(:drop nil))))))

(defun expected-table ()
  (loop for (end . states) in *states*
        append (loop for state in states
                     append (loop for what in (append (mapcar #'first (wire:wire-message-types))
                                                      '(:unknown :malformed))
                                  collect (list* end state what (expected-verdict end state what))))))

(deftest the-rules-are-data
  (let ((rules (wire:wire-admission-rules)))
    (ok (consp rules))
    (ok (every (lambda (rule) (and (consp rule) (eq (first rule) 'logic:rule) (member :- rule)))
               rules)
        "each is a (rule HEAD :- BODY ...) form of logic-protocol")
    (ok (every (lambda (rule) (eq (first (second rule)) :verdict)) rules)
        "each derives (:verdict RANK ACTION REASON)")
    (ok (not (eq rules (wire:wire-admission-rules))) "a fresh list each call")
    (ok (logic:make-program :rules rules) "logic-protocol takes them as a program")))

(deftest the-resolved-table-is-the-contracts
  (let ((table (wire:wire-admission-table))
        (expected (expected-table)))
    (ok (= (length table) 119) "2 ends, 7 states, 15 types and :unknown and :malformed")
    (ok (equal table expected))
    (loop for row in table
          for want in expected
          unless (equal row want)
            do (fail (format nil "~S, the contract says ~S" row want)))))

(deftest some-rows-by-hand
  (flet ((verdict (end state what)
           (cdddr (find (list end state what) (wire:wire-admission-table)
                        :test (lambda (key row) (equal key (subseq row 0 3)))))))
    (ok (equal (verdict :run :handshake :hello) '(:handle nil)))
    (ok (equal (verdict :run :handshake :ping) '(:refuse :not-attached)))
    (ok (equal (verdict :run :handshake :unknown) '(:refuse :not-attached)))
    (ok (equal (verdict :run :handshake :malformed) '(:refuse :malformed)))
    (ok (equal (verdict :run :attached :hello) '(:notice :malformed)))
    (ok (equal (verdict :run :attached :events) '(:handle nil)))
    (ok (equal (verdict :run :attached :restoration) '(:handle nil)))
    (ok (equal (verdict :run :attached :frame) '(:notice :unknown-message))
        "a type that travels the other way is not known to this end")
    (ok (equal (verdict :run :closed :events) '(:drop nil)))
    (ok (equal (verdict :view :connecting :welcome) '(:handle nil)))
    (ok (equal (verdict :view :connecting :frame) '(:drop nil)))
    (ok (equal (verdict :view :connected :frame) '(:handle nil)))
    (ok (equal (verdict :view :connected :welcome) '(:notice :malformed)))
    (ok (equal (verdict :view :connected :events) '(:notice :unknown-message)))
    (ok (equal (verdict :view :away :frame) '(:drop nil)))
    (ok (equal (verdict :view :detached :malformed) '(:drop nil)))))

(defparameter *pings-are-dropped*
  '(logic:rule (:verdict 5 :drop :none) :- (:end :run) (:state :attached) (:message :ping))
  "A program's own rule: rank 5 is below every rank of the default rules, so it wins.")

(deftest a-programs-own-rule-changes-a-verdict
  (let ((table (wire:wire-admission-table (cons *pings-are-dropped* (wire:wire-admission-rules)))))
    (ok (find '(:run :attached :ping :drop nil) table :test #'equal))
    (ok (find '(:run :attached :pong :handle nil) table :test #'equal) "the other rows stay")
    (ok (= (length table) 119))))

(deftest an-endpoint-follows-the-rules-it-was-given
  (with-run (run endpoint :admission-rules (cons *pings-are-dropped* (wire:wire-admission-rules)))
    (multiple-value-bind (connection peer) (attach run endpoint)
      (say peer '(:type :ping :n 1))
      (turn run connection)
      (ok (null (hear peer)) "no pong: the rule dropped the ping")
      (say peer '(:type :resync))
      (turn run connection)
      (ok (eq (getf (hear peer) :kind) :tree) "the connection goes on"))))

(deftest a-view-follows-the-rules-it-was-given
  (multiple-value-bind (view peer)
      (connected-view :admission-rules
                      (cons '(logic:rule (:verdict 5 :drop :none)
                              :- (:end :view) (:state :connected) (:message :ping))
                            (wire:wire-admission-rules)))
    (ok (null (tell view peer '(:type :ping :n 1))) "no pong")))
