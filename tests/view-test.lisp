(in-package #:ui-wire/tests)

;;; The view end: WIRE-VIEW, the reference for what a view that is not Lisp
;;; implements, under a scripted run.

(defun ops-frame (commit from seen &rest ops)
  (list :type :frame :kind :ops :commit commit :ops ops :seen seen :from from))

(deftest a-new-view
  (let ((view (wire:make-wire-view)))
    (ok (typep view 'wire:wire-view))
    (ok (eq (wire:wire-view-link view) :away) "away until it connects")
    (ok (null (wire:wire-view-id view)))
    (ok (null (wire:wire-view-commit view)))
    (ok (null (wire:wire-view-run-id view)))
    (ok (null (wire:wire-view-version view)))
    (ok (null (wire:wire-view-tree view)))
    (ok (null (wire:wire-view-frames view)))
    (ok (null (wire:wire-view-rules view)))
    (ok (null (wire:wire-view-outbox view)))
    (ok (null (wire:wire-view-results view)))
    (ok (null (wire:wire-view-restoration view)))
    (ok (null (wire:wire-view-refusal view)))))

(deftest hello-is-the-first-message
  (testing "a view that was never attached names no view, commit or run"
    (multiple-value-bind (view peer) (view-with-peer)
      (ok (eq (wire:wire-view-link view) :connecting))
      (ok (equal (hear-all peer) '((:type :hello :versions (1) :class :full))))))
  (testing "what it was made with travels in the hello"
    (multiple-value-bind (view peer)
        (view-with-peer :id "tablet" :class :compact :root '("w" "count") :principal '(:agent "Robo")
                        :token "s3cret" :versions '(1 2) :capabilities '(:services (:clipboard)))
      (declare (ignore view))
      (let ((hello (hear peer)))
        (ok (equal (subseq hello 0 14)
                   '(:type :hello :versions (1 2) :view "tablet" :class :compact
                     :root ("w" "count") :principal (:agent "Robo") :token "s3cret")))
        (ok (equal (getf (getf hello :capabilities) :services) '(:clipboard)))))))

(deftest welcome-and-the-tree
  (multiple-value-bind (view peer) (view-with-peer)
    (hear-all peer)
    (say peer '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1))
    (ok (= (wire:wire-view-pump view) 1) "the pump says how many messages it handled")
    (ok (eq (wire:wire-view-link view) :connected))
    (ok (eql (wire:wire-view-id view) 1) "the id is the run's to give")
    (ok (equal (wire:wire-view-run-id view) "run-1"))
    (ok (equal (wire:wire-view-version view) '(1 0)))
    (ok (null (wire:wire-view-commit view)) "no commit before a frame")
    (ok (null (hear peer)) "a welcome alone is not acknowledged")
    (say peer (list :type :frame :kind :tree :commit 1 :ops *small-tree* :seen 0
                    :keys *small-keys* :rules *small-rules*))
    (wire:wire-view-pump view)
    (ok (equal (hear-all peer) '((:type :ack :commit 1 :results 0))) "one ack for the frame")
    (ok (eql (wire:wire-view-commit view) 1))
    (ok (equal (wire:wire-view-tree view)
               '((ui:window "w" ((:title . "T"))
                  ((ui:text-input "name" ((:value . "") (:on-change . (:name)) (:enabled . t)) ())
                   (ui:button "save" ((:label . "Save") (:on-click . :save) (:enabled . t)) ())
                   (ui:text "count" ((:string . "0")) ())))))
        "the tree in the shape of a headless snapshot: (class key props children)")
    (ok (equal (wire:wire-view-frames view) (list (list :tree *small-tree* 1)))
        "the frames applied, as (kind ops commit)")
    (ok (equal (wire:wire-view-rules view) *small-rules*))))

(deftest frames-clear
  (multiple-value-bind (view peer) (connected-view)
    (declare (ignore peer))
    (ok (= (length (wire:wire-view-frames view :clear t)) 1))
    (ok (null (wire:wire-view-frames view)))))

(deftest an-ops-frame-that-fits-is-applied
  (multiple-value-bind (view peer) (connected-view)
    (ok (equal (tell view peer (ops-frame 2 1 0 '(:set 4 :string "1")
                                          '(:set 3 :enabled nil)))
               '((:type :ack :commit 2 :results 0))))
    (ok (eql (wire:wire-view-commit view) 2))
    (ok (equal (prop (wire:wire-view-tree view) '("w" "count") :string) "1"))
    (ok (null (prop (wire:wire-view-tree view) '("w" "save") :enabled)))
    (testing "create with its key, insert at an index, remove and destroy"
      (tell view peer (list :type :frame :kind :ops :commit 3 :from 2 :seen 0
                            :ops '((:create 5 ui:button ((:label . "Ask")))
                                   (:insert 1 5 0)
                                   (:remove 1 3)
                                   (:destroy 3))
                            :keys '((5 "ask"))))
      (ok (equal (mapcar #'second (fourth (first (wire:wire-view-tree view))))
                 '("ask" "name" "count")))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "ask") :label) "Ask")))
    (testing "a frame without ops still moves the commit"
      (ok (equal (tell view peer (ops-frame 4 3 0)) '((:type :ack :commit 4 :results 0))))
      (ok (eql (wire:wire-view-commit view) 4)))
    (testing "the table stays until a frame brings another"
      (ok (equal (wire:wire-view-rules view) *small-rules*))
      (tell view peer (list :type :frame :kind :ops :commit 5 :from 4 :seen 0 :ops ()
                            :rules '((2 :change :drop))))
      (ok (equal (wire:wire-view-rules view) '((2 :change :drop)))))))

(deftest a-frame-that-does-not-fit-is-not-applied
  (multiple-value-bind (view peer) (connected-view)
    (testing "a gap: one resync with the view's commit"
      (ok (equal (tell view peer (ops-frame 3 2 0 '(:set 4 :string "2")))
                 '((:type :resync :commit 1))))
      (ok (eql (wire:wire-view-commit view) 1))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "count") :string) "0"))
      (ok (null (tell view peer (ops-frame 4 3 0 '(:set 4 :string "3"))))
          "while it waits for the answer it does not ask again"))
    (testing "the answer fits"
      (ok (equal (tell view peer (ops-frame 4 1 0 '(:set 4 :string "3")))
                 '((:type :ack :commit 4 :results 0))))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "count") :string) "3")))
    (testing "a frame that is not ahead is dropped without a word"
      (ok (null (tell view peer (ops-frame 3 2 0 '(:set 4 :string "2")))))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "count") :string) "3")))
    (testing "a tree frame always fits"
      (tell view peer (ops-frame 9 8 0 '(:set 4 :string "8")))
      (ok (equal (tell view peer
                       (list :type :frame :kind :tree :commit 9 :seen 0
                             :ops '((:create 7 ui:text ((:string . "alone"))) (:insert 0 7 0))
                             :keys '((7 "only")) :rules ()))
                 '((:type :ack :commit 9 :results 0))))
      (ok (equal (wire:wire-view-tree view) '((ui:text "only" ((:string . "alone")) ())))
          "it replaces the tree whole")
      (ok (null (wire:wire-view-rules view))))))

(deftest applying-an-op-makes-no-event
  (multiple-value-bind (view peer) (connected-view :reports '((:change . :value)))
    (ok (equal (tell view peer (ops-frame 2 1 0 '(:set 2 :value "Bo")))
               '((:type :ack :commit 2 :results 0)))
        "the ack and nothing else")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Bo"))
    (ok (null (wire:wire-view-outbox view)))))

(deftest fire-while-connected
  (multiple-value-bind (view peer) (connected-view :reports '((:change . :value)))
    (ok (equal (wire:wire-view-fire view '("w" "name") :change "Ada") '(:id 1 :status :sent)))
    (ok (equal (hear-all peer)
               '((:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada"))))))
        "sent at once, with the next id and the commit the view has")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Ada")
        "the view's tree takes the value it reported")
    (ok (equal (wire:wire-view-fire view '("w" "save") :click) '(:id 2 :status :sent)))
    (ok (equal (hear-all peer)
               '((:type :events :events ((:id 2 :commit 1 :handle 3 :event :click))))))
    (ok (null (wire:wire-view-results view)) "results come with a later pump")
    (testing "a key path with no node is the caller's error"
      (ok (signals (setf *sink* (wire:wire-view-fire view '("w" "nowhere") :click)) 'wire:wire-error))
      (ok (null (hear peer))))))

(deftest a-view-that-reports-nothing-keeps-its-tree
  (multiple-value-bind (view peer) (connected-view)
    (declare (ignorable peer))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "")
        "without :reports the view does not know which prop an event reports")))

(deftest results-and-acks
  (multiple-value-bind (view peer) (connected-view :reports '((:change . :value)))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (wire:wire-view-fire view '("w" "save") :click)
    (wire:wire-view-fire view '("w" "save") :click)
    (hear-all peer)
    (testing "the ack names the highest id up to which every event has its result"
      (ok (equal (tell view peer '(:type :results :results ((:id 2 :status :applied))))
                 '((:type :ack :commit 1 :results 0)))
          "1 has no result yet")
      (ok (equal (tell view peer '(:type :results :results ((:id 1 :status :applied))))
                 '((:type :ack :commit 1 :results 2))))
      (ok (equal (tell view peer '(:type :results
                                   :results ((:id 3 :status :refused :reason :disabled
                                              :text "disabled: w/save is disabled"))))
                 '((:type :ack :commit 1 :results 3)))))
    (testing "each result is kept once, in the order it came"
      (ok (null (tell view peer '(:type :results :results ((:id 1 :status :applied)))))
          "a result it already has is not news: no ack")
      (ok (equal (wire:wire-view-results view)
                 '((:id 2 :status :applied) (:id 1 :status :applied)
                   (:id 3 :status :refused :reason :disabled :text "disabled: w/save is disabled")))))
    (testing "clear"
      (ok (= (length (wire:wire-view-results view :clear t)) 3))
      (ok (null (wire:wire-view-results view))))
    (testing "one ack for a pump that took a frame and results"
      (wire:wire-view-fire view '("w" "save") :click)
      (hear-all peer)
      (say peer '(:type :results :results ((:id 4 :status :applied))))
      (say peer (ops-frame 2 1 4 '(:set 4 :string "1")))
      (say peer (ops-frame 3 2 4 '(:set 4 :string "2")))
      (ok (= (wire:wire-view-pump view) 3))
      (ok (equal (hear-all peer) '((:type :ack :commit 3 :results 4)))))))

(deftest resend-keeps-the-id
  (multiple-value-bind (view peer) (connected-view)
    (wire:wire-view-fire view '("w" "save") :click)
    (hear-all peer)
    (tell view peer (ops-frame 2 1 0))
    (ok (equal (wire:wire-view-resend view 1) '(:id 1 :status :sent)))
    (ok (equal (hear-all peer)
               '((:type :events :events ((:id 1 :commit 1 :handle 3 :event :click)))))
        "the event as it was sent first: its id and its commit")
    (ok (signals (setf *sink* (wire:wire-view-resend view 77)) 'wire:wire-error))))

(deftest ops-wait-behind-unacknowledged-input
  (multiple-value-bind (view peer) (connected-view :reports '((:change . :value)))
    (flet ((value () (prop (wire:wire-view-tree view) '("w" "name") :value)))
      (testing "a set from before the run judged the event is recorded, not shown"
        (wire:wire-view-fire view '("w" "name") :change "Ada")
        (tell view peer (ops-frame 2 1 0 '(:set 2 :value "X") '(:set 2 :enabled nil)))
        (ok (equal (value) "Ada"))
        (ok (null (prop (wire:wire-view-tree view) '("w" "name") :enabled))
            "another prop of the node is not held")
        (ok (eql (wire:wire-view-commit view) 2) "the frame counts as applied"))
      (testing "applied: what was recorded is dropped"
        (tell view peer '(:type :results :results ((:id 1 :status :applied))))
        (ok (equal (value) "Ada")))
      (testing "refused: the newest recorded value is shown"
        (wire:wire-view-fire view '("w" "name") :change "Bo")
        (tell view peer (ops-frame 3 2 1 '(:set 2 :value "Y")))
        (tell view peer (ops-frame 4 3 1 '(:set 2 :value "Y2")))
        (ok (equal (value) "Bo"))
        (tell view peer '(:type :results :results ((:id 2 :status :refused :reason :stale :current "Y2"))))
        (ok (equal (value) "Y2")))
      (testing "a set from a frame that has seen the event is shown at once"
        (wire:wire-view-fire view '("w" "name") :change "Cy")
        (tell view peer (ops-frame 5 4 3 '(:set 2 :value "Z")))
        (ok (equal (value) "Z")))
      (testing "with nothing in flight a set is shown"
        (tell view peer '(:type :results :results ((:id 3 :status :applied))))
        (tell view peer (ops-frame 6 5 3 '(:set 2 :value "W")))
        (ok (equal (value) "W"))))))

(deftest away-follows-the-offline-table
  (multiple-value-bind (view peer)
      (connected-view :reports '((:change . :value)))
    (tell view peer (list :type :frame :kind :ops :commit 2 :from 1 :seen 0 :ops ()
                          :rules '((1 :resize :drop) (2 :change :queue) (3 :click :block))))
    (hear-all peer)
    (wire:channel-close peer)
    (ok (eql (wire:wire-view-pump view) 0))
    (ok (eq (wire:wire-view-link view) :away) "the channel read :eof")
    (ok (wire:wire-view-tree view) "the tree stays")
    (ok (equal (wire:wire-view-fire view '("w" "name") :change "Bo") '(:id 1 :status :queued)))
    (ok (equal (wire:wire-view-fire view '("w" "save") :click) '(:status :blocked)))
    (ok (equal (wire:wire-view-fire view '("w") :resize 800 600) '(:status :dropped)))
    (ok (equal (wire:wire-view-fire view '("w" "count") :click) '(:id 2 :status :queued))
        "no entry in the table: queued")
    (ok (equal (wire:wire-view-outbox view)
               '((:id 1 :commit 2 :handle 2 :event :change :payload ("Bo"))
                 (:id 2 :commit 2 :handle 4 :event :click)))
        "blocked and dropped events take no id")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Bo"))
    (ok (null (wire:wire-view-results view)))))

(deftest a-view-that-finds-its-channel-closed-is-away
  (multiple-value-bind (view peer) (connected-view)
    (wire:channel-close peer)
    (ok (equal (wire:wire-view-fire view '("w" "save") :click) '(:status :blocked))
        "it has not pumped, but it sees the channel closed: the offline table decides")
    (ok (eq (wire:wire-view-link view) :away))
    (ok (equal (wire:wire-view-fire view '("w" "count") :click) '(:id 1 :status :queued)))
    (ok (equal (mapcar (lambda (event) (getf event :id)) (wire:wire-view-outbox view)) '(1)))))

(defun reconnect (view)
  "VIEW on a new channel. Returns the peer's end."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (wire:wire-view-connect view ours)
    theirs))

(deftest the-return-replays-what-waited
  (multiple-value-bind (view peer) (connected-view :principal "Ada" :reports '((:change . :value)))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (hear-all peer)
    (wire:channel-close peer)
    (wire:wire-view-pump view)
    (wire:wire-view-fire view '("w" "name") :change "Ada L.")
    (wire:wire-view-fire view '("w" "count") :click)
    (wire:wire-view-set-fact view :width 800)
    (wire:wire-view-set-fact view :pointer :fine)
    (wire:wire-view-set-fact view :width 640)
    (wire:wire-view-note view '("w" "name") '(:caret 2))
    (wire:wire-view-note view '("w") '(:width 640))
    (wire:wire-view-note view '("w" "name") '(:caret 6))
    (let ((peer (reconnect view)))
      (ok (eq (wire:wire-view-link view) :connecting))
      (ok (equal (hear-all peer)
                 '((:type :hello :versions (1) :view 1 :class :full :principal "Ada"
                    :commit 1 :run "run-1")))
          "the hello names the view, its commit and the run")
      (say peer '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 2))
      (wire:wire-view-pump view)
      (ok (null (hear peer)) "nothing is replayed before the frame")
      (ok (equal (tell view peer (ops-frame 2 1 0 '(:set 4 :string "1")))
                 '((:type :facts :facts ((:width 640) (:pointer :fine)))
                   (:type :restoration :entries ((("w" "name") :caret 6) (("w") :width 640)))
                   (:type :events
                    :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada"))
                             (:id 2 :commit 1 :handle 2 :event :change :payload ("Ada L.") :queued t)
                             (:id 3 :commit 1 :handle 4 :event :click :queued t)))
                   (:type :ack :commit 2 :results 0)))
          "facts, restoration, then one events message: the unanswered as sent, the outbox queued")
      (ok (eq (wire:wire-view-link view) :connected))
      (ok (null (wire:wire-view-outbox view)))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Ada L.")))))

(deftest a-new-run-re-addresses-the-outbox
  (multiple-value-bind (view peer)
      (view-with-peer :reports '((:change . :value)))
    (welcome-view view peer
                  :ops '((:create 1 ui:window ((:title . "T")))
                         (:create 2 ui:text-input ((:value . "") (:on-change . (:name))))
                         (:insert 1 2 0)
                         (:create 3 ui:button ((:label . "Extra") (:on-click . :extra)))
                         (:insert 1 3 1)
                         (:create 4 ui:button ((:label . "Count") (:on-click . :count)))
                         (:insert 1 4 2)
                         (:insert 0 1 0))
                  :keys '((1 "w") (2 "name") (3 "extra") (4 "count")) :rules ())
    (wire:wire-view-fire view '("w" "extra") :click)
    (hear-all peer)
    (wire:channel-close peer)
    (wire:wire-view-pump view)
    (wire:wire-view-fire view '("w" "name") :change "Bo")
    (wire:wire-view-fire view '("w" "extra") :click)
    (wire:wire-view-fire view '("w" "count") :click)
    (let ((peer (reconnect view)))
      (hear-all peer)
      (say peer '(:type :welcome :version (1 0) :run "run-2" :view 5 :class :full :commit 7))
      (ok (equal (tell view peer
                       (list :type :frame :kind :tree :commit 7 :seen 0
                             :ops '((:create 11 ui:window ((:title . "T")))
                                    (:create 12 ui:text-input ((:value . "") (:on-change . (:name))))
                                    (:insert 11 12 0)
                                    (:create 14 ui:text ((:string . "0")))
                                    (:insert 11 14 1)
                                    (:insert 0 11 0))
                             :keys '((11 "w") (12 "name") (14 "count")) :rules ()))
                 '((:type :events
                    :events ((:id 2 :handle 12 :event :change :payload ("Bo") :queued t)))
                   (:type :ack :commit 7 :results 1)))
          "the event whose node is there again goes out under the new handle, with no commit")
      (ok (eql (wire:wire-view-id view) 5) "the view takes the id of the new run")
      (ok (equal (wire:wire-view-run-id view) "run-2"))
      (ok (eql (wire:wire-view-commit view) 7))
      (ok (equal (wire:wire-view-results view)
                 '((:id 1 :status :refused :reason :gone)
                   (:id 3 :status :refused :reason :gone)
                   (:id 4 :status :refused :reason :gone)))
          "sent and unanswered; a node that is gone; a node of another class: each has a local result")
      (ok (null (wire:wire-view-outbox view)))
      (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Bo")
          "the view's value for the node that is there again stays")
      (ok (equal (wire:wire-view-fire view '("w" "name") :change "Bo B.") '(:id 5 :status :sent))
          "ids go on: they are the view's, not the run's"))))

(deftest an-end-frame-detaches
  (multiple-value-bind (view peer) (connected-view)
    (ok (null (tell view peer '(:type :frame :kind :end :commit 1 :from 1 :seen 0
                                :ops ((:remove 0 1) (:destroy 1)))))
        "nothing is sent after the end")
    (ok (eq (wire:wire-view-link view) :detached))
    (ok (null (wire:wire-view-tree view)) "the frame emptied the tree")
    (ok (null (tell view peer '(:type :link :link :detached :reason :ended))))
    (ok (signals (setf *sink* (wire:wire-view-fire view '("w" "count") :click)) 'wire:wire-error)
        "a detached view fires nothing")))

(deftest link-detached-is-final
  (multiple-value-bind (view peer) (connected-view)
    (tell view peer '(:type :link :link :detached :reason :closed))
    (ok (eq (wire:wire-view-link view) :detached))
    (ok (wire:wire-view-tree view) "the tree stays")
    (ok (null (tell view peer (ops-frame 2 1 0 '(:set 4 :string "1")))) "a detached view drops what comes")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "count") :string) "0"))))

(deftest a-refusal-is-a-condition-with-restarts
  (testing "continue: the view stays detached and keeps the refusal"
    (multiple-value-bind (view peer) (view-with-peer)
      (hear-all peer)
      (say peer '(:type :refused :reason :version :versions (2) :text "version: this run speaks 2"))
      (let ((seen nil))
        (handler-bind ((wire:wire-refused
                         (lambda (condition)
                           (setf seen (list (wire:wire-error-reason condition)
                                            (wire:wire-error-text condition)
                                            (wire:wire-error-versions condition)
                                            (and (find-restart 'continue condition) t)
                                            (and (find-restart 'use-value condition) t)))
                           (continue condition))))
          (wire:wire-view-pump view))
        (ok (equal seen '(:version "version: this run speaks 2" (2) t t))))
      (ok (eq (wire:wire-view-link view) :detached))
      (ok (equal (wire:wire-view-refusal view)
                 '(:type :refused :reason :version :versions (2) :text "version: this run speaks 2")))
      (ok (null (hear peer)))))
  (testing "unhandled it is an error out of the pump"
    (multiple-value-bind (view peer) (view-with-peer)
      (say peer '(:type :refused :reason :denied))
      (ok (signals (setf *sink* (wire:wire-view-pump view)) 'wire:wire-refused))
      (ok (eq (wire:wire-view-link view) :detached))))
  (testing "use-value: other versions, and hello again on the channel while it is open"
    (multiple-value-bind (view peer) (view-with-peer)
      (hear-all peer)
      (say peer '(:type :refused :reason :version :versions (2)))
      (handler-bind ((wire:wire-refused (lambda (condition) (use-value '(2) condition))))
        (wire:wire-view-pump view))
      (ok (equal (hear-all peer) '((:type :hello :versions (2) :class :full))))
      (ok (eq (wire:wire-view-link view) :connecting)))))

(deftest admission-at-the-view
  (testing "until the hello is answered everything but welcome and refused is dropped"
    (multiple-value-bind (view peer) (view-with-peer)
      (hear-all peer)
      (say peer '(:type :ping :n 1))
      (say peer (list :type :frame :kind :tree :commit 1 :ops *small-tree* :seen 0
                      :keys *small-keys* :rules ()))
      (say-text peer "this is not JSON")
      (say-text peer "{\"type\":\"flurb\"}")
      (wire:wire-view-pump view)
      (ok (null (hear peer)))
      (ok (null (wire:wire-view-tree view)))
      (ok (eq (wire:wire-view-link view) :connecting))))
  (testing "connected: a notice for what it does not know, and it goes on"
    (multiple-value-bind (view peer) (connected-view)
      (flet ((answer (text)
               (say-text peer text)
               (wire:wire-view-pump view)
               (mapcar (lambda (m) (list (getf m :type) (getf m :reason) (getf m :of)))
                       (hear-all peer))))
        (ok (equal (answer "{\"type\":\"module\",\"wasm\":\"AGFzbQ==\"}")
                   '((:error :unknown-message "module"))))
        (ok (equal (answer "{\"type\":\"flurb\"}") '((:error :unknown-message "flurb"))))
        (ok (equal (answer "{\"type\":\"events\",\"events\":[]}") '((:error :unknown-message "events"))))
        (ok (equal (answer "this is not JSON") '((:error :malformed nil))))
        (ok (equal (answer "{\"type\":\"frame\",\"kind\":\"ops\"}") '((:error :malformed nil))))
        (ok (equal (answer "{\"type\":\"welcome\",\"version\":[1,0],\"run\":\"run-1\",\"view\":1,\"class\":\"full\",\"commit\":1}")
                   '((:error :malformed "welcome"))))
        (ok (equal (answer "{\"type\":\"ping\",\"n\":3}") '((:pong nil nil))))
        (ok (equal (answer "{\"type\":\"error\",\"reason\":\"malformed\"}") '())
            "a notice is not answered")
        (ok (eq (wire:wire-view-link view) :connected))))))

(deftest notes-and-facts
  (multiple-value-bind (view peer) (connected-view)
    (testing "connected: each goes at once"
      (wire:wire-view-note view '("w" "name") '(:caret 4 :selection (1 2)))
      (ok (equal (hear-all peer)
                 '((:type :restoration :entries ((("w" "name") :caret 4 :selection (1 2)))))))
      (wire:wire-view-set-fact view :width 800)
      (wire:wire-view-set-fact view :width nil)
      (ok (equal (hear-all peer)
                 '((:type :facts :facts ((:width 800))) (:type :facts :facts ((:width nil)))))))
    (testing "the record the run sends is kept, not answered"
      (ok (null (tell view peer '(:type :restoration :entries ((("w") :width 800))))))
      (ok (equal (wire:wire-view-restoration view) '((("w") :width 800)))))))

(deftest close-says-bye
  (multiple-value-bind (view peer) (connected-view)
    (wire:wire-view-close view)
    (ok (equal (hear-all peer) '((:type :bye))))
    (ok (eq (hear peer) :eof) "and closes the channel")
    (ok (eq (wire:wire-view-link view) :detached)))
  (testing "a view that is away is detached without a word"
    (multiple-value-bind (view peer) (connected-view)
      (wire:channel-close peer)
      (wire:wire-view-pump view)
      (wire:wire-view-close view)
      (ok (eq (wire:wire-view-link view) :detached)))))

(deftest a-1-0-view-never-sends-saw
  (multiple-value-bind (view peer) (connected-view :reports '((:change . :value)))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (ok (not (member :saw (first (getf (hear peer) :events)))))))
