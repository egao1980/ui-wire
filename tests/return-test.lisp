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

;;; ---- What the view reported before the link broke (#30) ----

(defun fact-of (run view name)
  "The value of the fact NAME of VIEW in RUN, or NIL."
  (fourth (find name (ui:ui-view-facts run view) :key #'third :test #'equal)))

(defvar *cut* nil "True while the links of FRAIL channels lose what is on its way.")

(defclass frail (wire:wire-channel)
  ((end :initarg :end :reader frail-end))
  (:documentation "A channel END that loses what is on its way while *CUT*."))

(defmethod wire:channel-send ((channel frail) text)
  (wire:channel-send (frail-end channel) text))

(defmethod wire:channel-receive ((channel frail) &key (timeout 0))
  (if *cut* :eof (wire:channel-receive (frail-end channel) :timeout timeout)))

(defmethod wire:channel-close ((channel frail))
  (wire:channel-close (frail-end channel)))

(defmethod wire:channel-open-p ((channel frail))
  (wire:channel-open-p (frail-end channel)))

(defun dial-frail (endpoint view)
  "VIEW on a new channel to ENDPOINT, both ends FRAIL. Returns the connection."
  (multiple-value-bind (run-end view-end) (wire:make-memory-channel-pair)
    (prog1 (wire:wire-accept endpoint (make-instance 'frail :end run-end))
      (wire:wire-view-connect view (make-instance 'frail :end view-end)))))

(defun link-up (run endpoint view)
  "DIAL-FRAIL, settled."
  (let ((connection (dial-frail endpoint view)))
    (settle run connection view)
    connection))

(defun break-unread (run connection view)
  "The link of LINK-UP breaks before either end reads what the other said last."
  (let ((*cut* t))
    (wire:wire-connection-close connection)
    (settle run connection view)))

(deftest a-fact-the-run-did-not-read-is-said-again
  (with-run (run endpoint)
    (let ((ada (wire:make-wire-view :principal "Ada"))
          (bo (wire:make-wire-view :principal "Bo")))
      (link-up run endpoint bo)
      (let* ((connection (link-up run endpoint ada))
             (id (wire:wire-view-id ada)))
        (wire:wire-view-set-fact ada :width 800)
        (settle run connection ada)
        (ok (eql (fact-of run id :width) 800))
        (wire:wire-view-set-fact ada :width 640)
        (break-unread run connection ada)
        (ok (eq (wire:wire-view-link ada) :away))
        (ok (eql (fact-of run id :width) 800) "the report was lost")
        (setf connection (link-up run endpoint ada))
        (ok (eql (fact-of run id :width) 640))
        (ok (null (fact-of run (wire:wire-view-id bo) :width)) "a fact is of one view")
        (testing "a withdrawn fact stays withdrawn"
          (wire:wire-view-set-fact ada :width nil)
          (break-unread run connection ada)
          (ok (eql (fact-of run id :width) 640) "that was lost too")
          (setf connection (link-up run endpoint ada))
          (ok (null (fact-of run id :width)))
          (break-unread run connection ada)
          (link-up run endpoint ada)
          (ok (null (fact-of run id :width))))))))

(deftest a-run-that-started-again-is-told-facts-and-notes
  (let ((view (wire:make-wire-view :principal "Ada")))
    (with-run (run endpoint :run-id "run-a")
      (let ((connection (link-up run endpoint view)))
        (wire:wire-view-set-fact view :width 640)
        (wire:wire-view-note view '("w" "name") '(:caret 2))
        (settle run connection view)
        (break-unread run connection view)))
    (with-run (run endpoint :run-id "run-b")
      (link-up run endpoint view)
      (ok (equal (wire:wire-view-run-id view) "run-b"))
      (ok (eql (fact-of run (wire:wire-view-id view) :width) 640))
      (ok (equal (ui:ui-restoration run (wire:wire-view-id view))
                 '((("w" "name") :caret 2)))))))

(defun said-on-return (view type key &key before-the-welcome before-the-frame)
  "What KEY holds in each message of TYPE that VIEW sends on a new channel, to a run the test
plays. The functions are called at these points of the return."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (wire:wire-view-connect view ours)
    (when before-the-welcome (funcall before-the-welcome))
    (say theirs '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1))
    (wire:wire-view-pump view)
    (when before-the-frame (funcall before-the-frame))
    (say theirs '(:type :frame :kind :ops :commit 1 :ops () :seen 0 :from 1))
    (wire:wire-view-pump view)
    (mapcar (lambda (message) (getf message key)) (of-type type (hear-all theirs)))))

(deftest a-return-says-each-fact-and-note-once
  (let ((view (connected-view)))
    (wire:wire-view-set-fact view :width 800)
    (wire:wire-view-set-fact view :pointer :fine)
    (let ((facts '(((:width 640) (:pointer :fine) (:height 480)))))
      (ok (equal (said-on-return
                  view :facts :facts
                  :before-the-welcome (lambda () (wire:wire-view-set-fact view :width 640))
                  :before-the-frame (lambda () (wire:wire-view-set-fact view :height 480)))
                 facts)
          "one message, one entry a name, after the frame")
      (ok (equal (said-on-return view :facts :facts) facts) "and the same on the next return")))
  (let ((view (connected-view)))
    (wire:wire-view-note view '("w" "name") '(:caret 1))
    (wire:wire-view-note view '("w") '(:width 640))
    (let ((entries '(((("w" "name") :caret 2) (("w") :width 640)))))
      (ok (equal (said-on-return
                  view :restoration :entries
                  :before-the-frame (lambda () (wire:wire-view-note view '("w" "name") '(:caret 2))))
                 entries))
      (ok (equal (said-on-return view :restoration :entries) entries)))))

(deftest a-view-keeps-a-bounded-number-of-reports
  (let ((view (connected-view :max-facts 2 :max-notes 2)))
    (wire:wire-view-set-fact view "a" 1)
    (wire:wire-view-set-fact view "b" 1)
    (wire:wire-view-set-fact view "a" 2)
    (wire:wire-view-set-fact view "c" 1)
    (ok (equal (said-on-return view :facts :facts) '((("a" 2) ("c" 1))))
        "b was reported longest ago, a was seen first")
    (dolist (name '("a" "b" "a" "c"))
      (wire:wire-view-note view (list name) '(:caret 1)))
    (ok (equal (said-on-return view :restoration :entries)
               '(((("a") :caret 1) (("c") :caret 1))))))
  (ok (signals (wire:make-wire-view :max-facts 0) 'type-error))
  (ok (signals (wire:make-wire-view :max-notes 0) 'type-error)))
