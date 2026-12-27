(in-package #:ui-wire/tests)

;;; 0.12.0 (#34): the facts one view may have at the run end.

(defun some-facts (n &key (start 0) (value 1))
  (loop for i from start repeat n collect (list (format nil "f~D" i) value)))

(defun say-facts (run connection peer facts)
  "The peer says FACTS in one message. Returns the reason and the text of each answer."
  (say peer (list :type :facts :facts facts))
  (turn run connection)
  (loop for message in (hear-all peer)
        collect (list (getf message :type) (getf message :reason) (getf message :of)
                      (getf message :text))))

(defmacro with-limited-view ((run connection peer &rest options) &body body)
  "BODY with a view attached to an endpoint made with OPTIONS."
  (let ((endpoint (gensym)) (unlimited (gensym)))
    `(with-run (,run ,unlimited)
       (let ((,endpoint (wire:make-wire-endpoint ,run :run-id "run-1" ,@options)))
         (multiple-value-bind (,connection ,peer) (attach ,run ,endpoint)
           (hear-all ,peer)
           ,@body)))))

(deftest a-view-has-a-bounded-number-of-facts
  (with-limited-view (run connection peer :max-facts 3)
    (flet ((facts () (length (ui:ui-view-facts run)))
           (say-them (facts) (say-facts run connection peer facts)))
      (ok (equal (say-them (some-facts 5))
                 '((:error :malformed "facts" "a view may have 3 facts")))
          "one answer to the message")
      (ok (= (facts) 3) "those before the limit are taken")
      (ok (null (say-them '(("f1" 2)))) "one it has may change")
      (ok (null (say-them '(("f1" nil) ("new" 1)))) "or go, and another comes")
      (ok (= (facts) 3))
      (ok (eq (wire:wire-connection-state connection) :attached) "the session goes on"))
    (testing "another view has its own"
      (multiple-value-bind (other peer) (attach run (wire:make-wire-endpoint run :max-facts 3))
        (hear-all peer)
        (ok (null (say-facts run other peer (some-facts 3))))
        (ok (= (length (ui:ui-view-facts run)) 6))))))

(deftest a-fact-has-a-bounded-size
  (with-limited-view (run connection peer :max-fact-size 40)
    (ok (null (say-facts run connection peer '(("note" "short")))))
    (dolist (fact (list (list "note" (make-string 60 :initial-element #\x))
                        (list (make-string 60 :initial-element #\n) 1)
                        (list "note" (loop repeat 40 collect 1))))
      (ok (equal (say-facts run connection peer (list fact '(:width 800)))
                 '((:error :malformed "facts" "a fact may have 40 characters")))))
    (ok (equal (mapcar #'cddr (ui:ui-view-facts run)) '(("note" "short") (:width 800)))
        "the old value stays, and what else the message says is taken")))

(deftest the-default-is-what-a-view-keeps
  (with-limited-view (run connection peer)
    (ok (null (say-facts run connection peer (some-facts 1024))))
    (ok (equal (say-facts run connection peer (some-facts 1 :start 1024))
               '((:error :malformed "facts" "a view may have 1024 facts")))))
  (with-limited-view (run connection peer :max-facts nil :max-fact-size nil)
    (ok (null (say-facts run connection peer
                         (list* (list "long" (make-string 5000 :initial-element #\x))
                                (some-facts 1100))))))
  (with-run (run endpoint)
    (ok (signals (wire:make-wire-endpoint run :max-facts 0) 'type-error))
    (ok (signals (wire:make-wire-endpoint run :max-fact-size "4096") 'type-error))))

(deftest a-return-with-every-fact-costs-the-run-nothing
  (with-run (run endpoint)
    (let* ((view (wire:make-wire-view :principal "Ada"))
           (connection (link-up run endpoint view)))
      (dotimes (i 1024) (wire:wire-view-set-fact view (format nil "f~D" i) i))
      (settle run connection view)
      (ok (= (length (ui:ui-view-facts run)) 1024))
      ;; What somebody else said of the view since: a repeated fact is no news.
      (ui:ui-set-view-fact run (wire:wire-view-id view) "f7" :other)
      (wire:wire-view-set-fact view "f8" :news)
      (break-unread run connection view)
      (let ((start (get-internal-real-time)))
        (link-up run endpoint view)
        (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 1)
            "saying them one by one takes seconds"))
      (ok (eq (fact-of run (wire:wire-view-id view) "f7") :other))
      (ok (eq (fact-of run (wire:wire-view-id view) "f8") :news)))))
