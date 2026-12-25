(in-package #:ui-wire/tests)

;;; What the independent security review of 0.3.0 found and the sealed tests did not check
;;; (the finding is named at each test).

;;; ---- F1: a program's rule and an end of 1.0 ----

(defun refusing-new-views (id)
  "A program's policy whose rule ID forbids a new view."
  (policy:parse-policy
   `(policy:defpolicy house ()
      (:forbid :id ,id :when (:view :new) :feedback "house rule"))))

(deftest-parametrize a-programs-rule-tells-an-end-of-1.0-no-reason-of-1.1
    ((id reason-1.0 reason-1.1) :ids ("pairing" "expired" "revoked" "a-reason-of-1.0" "no-reason")
     ("pairing" :token :pairing)
     ("expired" :token :expired)
     ("revoked" :token :revoked)
     ("ended" :ended :ended)
     ("full-house" :denied :denied))
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop")))
    (with-store-run (run endpoint store :attach-rules (refusing-new-views id))
      (flet ((refusal (reason)
               (list (list :type :refused :reason reason
                           :text (format nil "~(~A~): house rule" reason)))))
        (ok (equal (answers run endpoint :token token) (refusal reason-1.0)) "no minor")
        (ok (equal (answers run endpoint :token token :minor 0) (refusal reason-1.0)) "minor 0")
        (ok (equal (answers run endpoint :token token :minor 1) (refusal reason-1.1)) "minor 1")))))

;;; ---- F2: a served session that is silent ----

(deftest-parametrize a-silent-served-session-ends-with-its-credential
    ((minor how reason) :ids ("revoked" "expired" "revoked-1.0" "expired-1.0")
     (1 :revoke :revoked)
     (1 :expire :expired)
     (0 :revoke :closed)
     (0 :expire :closed))
  ;; Nothing is said by the peer and nothing is committed by the run after the attach.
  (multiple-value-bind (store advance) (clocked-store)
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop" :life 60)
      (let ((before (reader-threads)))
        (with-store-run (run endpoint store)
          (multiple-value-bind (connection peer) (dial endpoint)
            (flet ((state () (wire:wire-connection-state connection)))
              (wire:wire-serve connection)
              (say peer (list :type :hello :versions '(1) :minor minor :token token))
              (ok (wait-until (lambda () (eq (state) :attached)) :run run))
              (wait-until (constantly nil) :run run :seconds 1)
              (ok (eq (state) :attached) "a live credential's session goes on")
              (hear-all peer)
              (bt:make-thread (lambda ()
                                (ecase how
                                  (:revoke (wire:revoke-credential store credential))
                                  (:expire (funcall advance 60))))
                              :name "ui-wire test: another thread")
              (ok (wait-until (lambda () (eq (state) :closed)) :run run :seconds 5) "closed")
              (ok (equal (hear-all peer) (list (list :type :link :link :detached :reason reason))))
              (ok (eq (hear peer) :eof))
              (ok (wait-until (lambda () (null (ui:ui-views run))) :run run :seconds 5)
                  "the run gave the view up")
              (ok (wait-until (lambda () (null (set-difference (reader-threads) before)))
                              :run run :seconds 5)
                  "the reader is gone"))))))))
