(in-package #:ui-wire/tests)

;;; What was sent on a channel that then broke may never have been read, and only the view knows
;;; (ui-wire#29).

(defun drop-unread (run connection peer)
  "The channel of PEER breaks with what waits on it unread."
  (wire:channel-close peer)
  (turn run connection))

(defun tree-frame-p (message)
  (and (eq (getf message :type) :frame) (eq (getf message :kind) :tree)))

(deftest a-view-that-read-nothing-gets-the-tree
  (testing "its first channel broke before it read the tree"
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (dial endpoint)
        (say peer '(:type :hello :versions (1) :principal "Ada"))
        (turn run connection)
        (drop-unread run connection peer))
      (multiple-value-bind (connection peer messages)
          (attach run endpoint :principal "Ada" :view 1)
        (ok (equal (types messages) '(:welcome :frame)))
        (ok (tree-frame-p (second messages)))
        (ok (null (getf (second messages) :from)))
        (say peer '(:type :ack :commit 1 :results 0))
        (send-program run '(:bump) connection)
        (ok (equal (hear peer) '(:type :frame :kind :ops :commit 2 :ops ((:set 4 :string "1"))
                                 :seen 0 :from 1))
            "the next frame follows the tree")
        (ok (eql (wire:wire-view-acked endpoint 1) 1)))))
  (testing "frames after the tree were sent too"
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (send-program run '(:bump) connection)
        (send-program run '(:bump) connection)
        (drop-unread run connection peer))
      (ok (tree-frame-p (second (nth-value 2 (attach run endpoint :principal "Ada" :view 1)))))))
  (testing "another channel takes the connected view over"
    (with-run (run endpoint)
      (attach run endpoint :principal "Ada")
      (ok (tree-frame-p (second (nth-value 2 (attach run endpoint :principal "Ada" :view 1))))))))

(deftest a-view-that-did-not-read-the-tree-of-a-new-run
  (with-run (run endpoint :run-id "run-2")
    (multiple-value-bind (connection peer) (dial endpoint)
      (say peer '(:type :hello :versions (1) :principal "Ada" :view 1 :run "run-1" :commit 7))
      (turn run connection)
      (ok (equal (types (list (hear peer))) '(:welcome)))
      (drop-unread run connection peer))
    (multiple-value-bind (connection peer messages)
        (attach run endpoint :principal "Ada" :view 1 :run "run-2")
      (declare (ignore connection peer))
      (ok (tree-frame-p (second messages))))))

(deftest a-view-that-acknowledged-counts-from-there
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
      (say peer '(:type :ack :commit 1 :results 0))
      (turn run connection)
      (send-program run '(:bump) connection)
      (drop-unread run connection peer))
    (let ((frame (second (nth-value 2 (attach run endpoint :principal "Ada" :view 1)))))
      (ok (eq (getf frame :kind) :ops))
      (ok (eql (getf frame :from) 1) "not from the frame that was lost"))))

;;; ---- The offline table ----

(defun alert-rule-p (message)
  "True when MESSAGE has an offline table with the close of the alert, node 6."
  (find '(6 :close) (getf message :rules) :key (lambda (row) (list (first row) (second row)))
                                          :test #'equal))

(deftest a-table-the-view-may-have-missed-is-sent-again
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
      (send-program run '(:ask) connection)
      (drop-unread run connection peer))
    (testing "the view returns with a commit from before the table"
      (multiple-value-bind (connection peer messages)
          (attach run endpoint :principal "Ada" :view 1 :commit 1)
        (let ((frame (second messages)))
          (ok (eq (getf frame :kind) :ops))
          (ok (eql (getf frame :from) 1))
          (ok (alert-rule-p frame)))
        (testing "or asks for the ops since then"
          (say peer '(:type :resync :commit 1))
          (turn run connection)
          (ok (alert-rule-p (hear peer))))
        (testing "with the table's commit it has the table"
          (say peer '(:type :resync :commit 2))
          (turn run connection)
          (ok (eq (getf (hear peer) :rules :none) :none)))
        (drop-unread run connection peer)))
    (testing "a return with the table's commit"
      (let ((frame (second (nth-value 2 (attach run endpoint :principal "Ada" :view 1 :commit 2)))))
        (ok (eq (getf frame :kind) :ops))
        (ok (eq (getf frame :rules :none) :none))))))

;;; ---- What the view noted while it was away ----

(deftest what-was-noted-away-waits-for-a-channel-that-takes-it
  (multiple-value-bind (view peer) (connected-view)
    (wire:channel-close peer)
    (wire:wire-view-pump view)
    (wire:wire-view-set-fact view :width 640)
    (wire:wire-view-note view '("w" "name") '(:caret 2))
    (flet ((return-to-run (breaks)
             (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
               (wire:wire-view-connect view ours)
               (hear-all theirs)
               (say theirs '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full
                             :commit 1))
               (say theirs '(:type :frame :kind :ops :commit 1 :ops () :seen 0 :from 1))
               (when breaks (wire:channel-close theirs))
               (wire:wire-view-pump view)
               (unless breaks (hear-all theirs)))))
      (return-to-run t)
      (ok (eq (wire:wire-view-link view) :away))
      (let ((messages (return-to-run nil)))
        (ok (equal (getf (first (of-type :facts messages)) :facts) '((:width 640))))
        (ok (equal (getf (first (of-type :restoration messages)) :entries)
                   '((("w" "name") :caret 2))))))))
