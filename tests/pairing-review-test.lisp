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
