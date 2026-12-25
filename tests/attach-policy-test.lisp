(in-package #:ui-wire/tests)

;;; The attach decision as rules (ui-wire#2 item 7; cl-stack docs/capabilities/ui.md,
;;; "ui-wire pairing and credentials contract", The attach decision). The rules are a
;;; policy-protocol policy; the tests read it with policy-protocol's own readers.

(defparameter *attach-rules*
  '(("version" :forbid "no version in common")
    ("pairing" :forbid "the code is not accepted")
    ("expired" :forbid "the credential has expired")
    ("revoked" :forbid "the credential is revoked")
    ("token" :forbid "not accepted")
    ("ended" :forbid "the run has ended")
    ("display" :forbid "the view is not one of this wire")
    ("foreign-view" :forbid "the view is not one of this wire")
    ("other-principal" :forbid "the view belongs to another principal")
    ("return" :permit nil)
    ("new-view" :permit nil))
  "The rules in their order, which is their precedence: (id effect feedback).")

(defparameter *attach-table*
  '(;; no version in common: nothing else matters
    (((:version :none)) :forbid "version")
    (((:version :none) (:minor 1) (:credential :bad-code) (:run :ended) (:view :display))
     :forbid "version")
    ;; the credential
    (((:version :common) (:minor 1) (:credential :bad-code) (:run :live) (:view :new))
     :forbid "pairing")
    (((:version :common) (:minor 1) (:credential :bad-code) (:run :ended) (:view :display))
     :forbid "pairing")
    (((:version :common) (:minor 1) (:credential :expired) (:run :live) (:view :new))
     :forbid "expired")
    (((:version :common) (:minor 0) (:credential :expired) (:run :live) (:view :new))
     :forbid "token")
    (((:version :common) (:minor 1) (:credential :revoked) (:run :live) (:view :new))
     :forbid "revoked")
    (((:version :common) (:minor 0) (:credential :revoked) (:run :live) (:view :new))
     :forbid "token")
    (((:version :common) (:minor 1) (:credential :revoked) (:run :ended) (:view :display))
     :forbid "revoked")
    (((:version :common) (:minor 0) (:credential :refused) (:run :live) (:view :new))
     :forbid "token")
    (((:version :common) (:minor 1) (:credential :refused) (:run :ended) (:view :display))
     :forbid "token")
    (((:version :common) (:minor 0) (:credential :refused) (:run :live) (:view :own)
      (:principal :same))
     :forbid "token")
    ;; the run has ended
    (((:version :common) (:minor 0) (:credential :accepted) (:run :ended) (:view :new))
     :forbid "ended")
    (((:version :common) (:minor 0) (:credential :open) (:run :ended) (:view :display))
     :forbid "ended")
    (((:version :common) (:minor 1) (:credential :accepted) (:run :ended) (:view :own)
      (:principal :same))
     :forbid "ended")
    ;; the view
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :display))
     :forbid "display")
    (((:version :common) (:minor 0) (:credential :open) (:run :live) (:view :display))
     :forbid "display")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :foreign))
     :forbid "foreign-view")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :own)
      (:principal :other))
     :forbid "other-principal")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :own)
      (:principal :same))
     :permit "return")
    (((:version :common) (:minor 1) (:credential :open) (:run :live) (:view :own)
      (:principal :same))
     :permit "return")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :new))
     :permit "new-view")
    (((:version :common) (:minor 1) (:credential :accepted) (:run :live) (:view :new))
     :permit "new-view")
    (((:version :common) (:minor 0) (:credential :open) (:run :live) (:view :new))
     :permit "new-view")
    ;; what no rule speaks of is not admitted
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live)) :forbid "denied")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :own))
     :forbid "denied")
    (() :forbid "denied"))
  "(facts effect rule-id): what the rules decide.")

(defun attach-decision (policy facts)
  "What POLICY decides on FACTS: (effect rule-id feedback)."
  (let* ((decision (policy:evaluate-policy
                    policy (policy:make-policy-request :action "attach" :context facts)))
         (rule (policy:decision-rule decision)))
    (list (policy:decision-effect decision)
          (and rule (policy:policy-rule-id rule))
          (policy:decision-feedback decision))))

(deftest the-attach-rules-are-data
  (let* ((attach (wire:wire-attach-policy))
         (rules (policy:policy-rules attach)))
    (ok (typep attach 'policy:policy))
    (ok (eq (policy:policy-combining attach) :forbid-overrides))
    (ok (equal (mapcar #'policy:policy-rule-id rules) (mapcar #'first *attach-rules*))
        "the rules, in the order of their precedence")
    (ok (equal (mapcar #'policy:policy-rule-effect rules) (mapcar #'second *attach-rules*)))
    (ok (equal (mapcar #'policy:policy-rule-feedback rules) (mapcar #'third *attach-rules*))
        "the feedback of a rule is the text of its refusal")
    (let ((default (policy:policy-default-rule attach)))
      (ok (equal (policy:policy-rule-id default) "denied"))
      (ok (eq (policy:policy-rule-effect default) :forbid))
      (ok (equal (policy:policy-rule-feedback default) "the run does not admit this view")))
    (ok (equal (policy:policy-relations attach)
               '("credential" "minor" "principal" "run" "version" "view"))
        "the facts the rules read")
    (ok (equal (mapcar #'policy:policy-rule-id (policy:policy-rules (wire:wire-attach-policy)))
               (mapcar #'first *attach-rules*))
        "each call gives the same rules")))

(deftest what-the-attach-rules-decide
  (let ((attach (wire:wire-attach-policy)))
    (dolist (row *attach-table*)
      (destructuring-bind (facts effect id) row
        (ok (equal (subseq (attach-decision attach facts) 0 2) (list effect id))
            (format nil "~S" facts))))
    (testing "a refusal has its rule's text"
      (ok (equal (attach-decision attach '((:version :common) (:minor 1) (:credential :expired)
                                           (:run :live) (:view :new)))
                 '(:forbid "expired" "the credential has expired")))
      (ok (equal (attach-decision attach '((:version :common) (:minor 0) (:credential :accepted)
                                           (:run :live)))
                 '(:forbid "denied" "the run does not admit this view"))))))

(deftest the-attach-rules-compile-to-plain-lisp
  ;; The hot path may run the code POLICY-TO-LISP writes; the rules stay in its subset.
  (let* ((form (policy:policy-to-lisp (wire:wire-attach-policy) :function-name 'attach-by-code))
         (decide (compile nil (list* 'lambda (cddr form)))))
    (dolist (row *attach-table*)
      (destructuring-bind (facts effect id) row
        (ok (equal (multiple-value-list (funcall decide facts)) (list effect id))
            (format nil "~S" facts))))))

;;; ---- The endpoint decides by them ----

(defun outcome (messages)
  "The reason of a refusal, or the type of the first message."
  (let ((first (first messages)))
    (if (eq (getf first :type) :refused)
        (getf first :reason)
        (getf first :type))))

(deftest the-attach-outcomes-of-0.2-stand
  ;; token, ended, :display, return, new: the chain of 0.2.0, case by case, at an endpoint
  ;; with a store and at one with a function.
  (flet ((check (make-endpoint good other)
           (multiple-value-bind (run unused) (conf:make-conformance-run :run-id "run-1")
             (declare (ignore unused))
             (unwind-protect
                  (let ((endpoint (funcall make-endpoint run)))
                    (flet ((try (&rest hello) (outcome (apply #'answers run endpoint hello))))
                      (testing "no version in common, whatever else"
                        (multiple-value-bind (connection peer) (dial endpoint)
                          (say peer (list :type :hello :versions '(2) :token "guess" :view :display))
                          (turn run connection)
                          (ok (eq (outcome (hear-all peer)) :version))))
                      (testing "a token that is none, whatever the view"
                        (ok (eq (try :token "guess") :token))
                        (ok (eq (try :token "guess" :view :display) :token))
                        (ok (eq (try :view 1 :run "run-1") :token)))
                      (testing "the display is no peer's view"
                        (ok (eq (try :token good :view :display) :denied)))
                      (testing "a new view"
                        (multiple-value-bind (connection peer messages)
                            (attach run endpoint :token good)
                          (ok (eq (outcome messages) :welcome))
                          (ok (eql (wire:wire-connection-view connection) 1))
                          (wire:channel-close peer)
                          (turn run connection)))
                      (testing "a return is for the view's principal"
                        (ok (eq (try :token other :view 1 :run "run-1") :denied))
                        (ok (eq (ui:ui-view-link run 1) :away))
                        (ok (eq (try :token good :view 1 :run "run-1") :welcome))
                        (ok (eq (ui:ui-view-link run 1) :connected)))
                      (testing "a view of the run that the wire did not attach"
                        (hl:headless-view-drop
                         (hl:make-headless-view run :id "desk" :principal '(:person "Ada")))
                        (ok (eq (try :token good :view "desk" :run "run-1") :denied)))
                      (testing "the id of a view of another run: a new view"
                        (multiple-value-bind (connection peer messages)
                            (attach run endpoint :token good :view 1 :run "run-0")
                          (declare (ignore peer))
                          (ok (eq (outcome messages) :welcome))
                          (ok (not (eql (wire:wire-connection-view connection) 1)))))
                      (testing "the run has ended"
                        (send-program run :quit)
                        (ok (eq (try :token good) :ended))
                        (ok (eq (try :token good :view :display) :ended))
                        (ok (eq (try :token "guess") :token) "the token comes first"))))
               (stop run)))))
    (testing "an endpoint with a store"
      (let* ((store (clocked-store))
             (ada (wire:issue-credential store "ada" :principal "Ada"))
             (bo (wire:issue-credential store "bo" :principal "Bo")))
        (check (lambda (run) (wire:make-wire-endpoint run :run-id "run-1" :credentials store))
               ada bo)))
    (testing "an endpoint with a function"
      (check (lambda (run)
               (wire:make-wire-endpoint
                run :run-id "run-1"
                    :authenticate (lambda (hello)
                                    (cdr (assoc (getf hello :token)
                                                '(("a-token" . "Ada") ("b-token" . "Bo"))
                                                :test #'equal)))))
             "a-token" "b-token"))))

(deftest a-programs-attach-rules-only-tighten
  (let ((house (policy:parse-policy
                '(policy:defpolicy house ()
                  (:forbid :id "full-house" :when (:view :new) :feedback "no new views today")
                  (:permit :id "anyone" :when (:credential :refused))
                  (:permit :id "ghosts" :when (:run :ended)))))
        (night (policy:parse-policy
                '(policy:defpolicy night ()
                  (:forbid :id "ended" :when (:view :new) :feedback "closed for the night")))))
    (let* ((store (clocked-store))
           (token (wire:issue-credential store "laptop")))
      (testing "a forbid of the program's refuses: denied, with the rule's feedback"
        (with-store-run (run endpoint store :attach-rules house)
          (ok (equal (answers run endpoint :token token)
                     '((:type :refused :reason :denied :text "denied: no new views today"))))
          (testing "a permit of the program's opens nothing"
            (ok (equal (answers run endpoint :token "guess") (list *token-refused*)))
            (send-program run :quit)
            (ok (eq (outcome (answers run endpoint :token token)) :ended)))))
      (testing "a rule named as a reason of the wire refuses with that reason"
        (with-store-run (run endpoint store :attach-rules night)
          (ok (equal (answers run endpoint :token token)
                     '((:type :refused :reason :ended :text "ended: closed for the night"))))))
      (testing "at an endpoint that trusts every hello too"
        (multiple-value-bind (run unused) (conf:make-conformance-run :run-id "run-1")
          (declare (ignore unused))
          (unwind-protect
               (let ((endpoint (wire:make-wire-endpoint run :run-id "run-1" :attach-rules house)))
                 (ok (equal (answers run endpoint :principal "Ada")
                            '((:type :refused :reason :denied :text "denied: no new views today"))))
                 (ok (null (ui:ui-views run))))
            (stop run))))
      (testing "without rules of the program the endpoint admits as the built-in rules say"
        (with-store-run (run endpoint store)
          (ok (eq (outcome (answers run endpoint :token token)) :welcome)))))))
