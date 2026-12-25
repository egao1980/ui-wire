(in-package #:ui-wire/tests)

;;; The run end: an endpoint in front of a ui-protocol run, under a scripted view.

(deftest an-endpoint-knows-its-run
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (ok (typep endpoint 'wire:wire-endpoint))
      (ok (eq (wire:wire-endpoint-run endpoint) run))
      (ok (equal (wire:wire-endpoint-run-id endpoint) "run-1"))
      (ok (null (wire:wire-endpoint-connections endpoint))))))

(deftest the-default-run-id-differs-between-runs
  (let ((ids '()))
    (dotimes (i 3)
      (multiple-value-bind (run endpoint) (conf:make-conformance-run :name "same-name")
        (unwind-protect (push (wire:wire-endpoint-run-id endpoint) ids)
          (stop run))))
    (ok (every #'stringp ids))
    (ok (= (length (remove-duplicates ids :test #'equal)) 3)
        "three runs of one name, one after the other: three run ids")))

(deftest a-hello-attaches-a-view
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (dial endpoint)
        (ok (typep connection 'wire:wire-connection))
        (ok (eq (wire:wire-connection-state connection) :handshake))
        (ok (null (wire:wire-connection-view connection)))
        (ok (equal (wire:wire-endpoint-connections endpoint) (list connection)))
        (ok (null (ui:ui-views run)) "nothing is attached before the hello")
        (say peer '(:type :hello :versions (1) :principal "Ada"
                    :capabilities (:services (:clipboard))))
        (ok (= (wire:wire-pump connection) 1) "the pump says how many messages it handled")
        (ok (eq (wire:wire-connection-state connection) :attached))
        (ok (eql (wire:wire-connection-view connection) 1))
        (ok (equal (getf (wire:wire-connection-capabilities connection) :services) '(:clipboard)))
        (ok (eq (ui:ui-view-link run 1) :connected))
        (ok (equal (ui:ui-view-principal run 1) '(:person "Ada"))
            "a name alone is a person")
        (ok (typep (ui:ui-view-transport run 1) 'wire:wire-transport))
        (ok (typep (ui:ui-view-transport run 1) 'ui:ui-transport))
        (let ((messages (hear-all peer)))
          (ok (equal (types messages) '(:welcome :frame)) "welcome first, then the tree")
          (ok (equal (first messages)
                     '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1)))
          (let ((frame (second messages)))
            (ok (eq (getf frame :kind) :tree))
            (ok (eql (getf frame :commit) 1))
            (ok (eql (getf frame :seen) 0))
            (ok (null (getf frame :from)))
            (ok (equal (getf frame :keys) '((1 "w") (2 "name") (3 "save") (4 "count") (5 "ask"))))
            (ok (equal (getf frame :rules) (ui:ui-view-offline-rules run 1))
                "the offline table of the run, as it is")
            (ok (equal (getf frame :rules) '((2 :change :queue) (3 :click :block) (5 :click :queue))))
            (ok (equal (getf frame :ops) (second (first (hl:headless-view-frames
                                                         (hl:make-headless-view run)))))
                "the ops a headless view of the same class gets")))))))

(deftest a-hello-chooses-id-class-and-root
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer messages)
          (attach run endpoint :view "tablet" :class :compact :root '("w" "count")
                               :principal '(:agent "Robo"))
        (declare (ignore peer))
        (ok (equal (wire:wire-connection-view connection) "tablet"))
        (ok (equal (first messages)
                   '(:type :welcome :version (1 0) :run "run-1" :view "tablet" :class :compact
                     :commit 1 :root ("w" "count"))))
        (ok (equal (ui:ui-view-principal run "tablet") '(:agent "Robo")))
        (ok (equal (ui:ui-view-root run "tablet") '("w" "count")))
        (ok (equal (getf (second messages) :keys) '((4 "count"))))))))

(deftest frames-carry-from-and-seen
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (send-program run '(:bump) connection)
        (let ((frame (hear peer)))
          (ok (equal frame '(:type :frame :kind :ops :commit 2 :ops ((:set 4 :string "1"))
                             :seen 0 :from 1))))
        (say peer '(:type :events :events ((:id 1 :commit 2 :handle 2 :event :change :payload ("Ada")))))
        (turn run connection)
        (let ((messages (hear-all peer)))
          (ok (equal (types messages) '(:results :frame))
              "the results of an events message come before the frame it caused")
          (ok (equal (first messages) '(:type :results :results ((:id 1 :status :applied)))))
          (ok (equal (second messages)
                     '(:type :frame :kind :ops :commit 3 :ops ((:set 3 :enabled t))
                       :seen 1 :from 2))))
        (send-program run '(:ask) connection)
        (let ((frame (hear peer)))
          (ok (eql (getf frame :from) 3))
          (ok (eql (getf frame :seen) 1) "seen stays the highest id judged")
          (ok (equal (getf frame :keys) '((6 "alert"))) "a created node comes with its key")
          (ok (equal (getf frame :rules)
                     '((2 :change :queue) (3 :click :block) (5 :click :queue) (6 :close :queue)))
              "the offline table again, because it changed"))
        (send-program run '(:bump) connection)
        (let ((frame (hear peer)))
          (ok (not (member :rules frame)) "no table when it did not change")
          (ok (not (member :keys frame))))))))

(deftest refused-events-carry-the-runs-explanation
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (say peer '(:type :events :events ((:id 1 :handle 999 :event :click)
                                           (:id 2 :commit 1 :handle 3 :event :click))))
        (turn run connection)
        (let ((results (getf (hear peer) :results)))
          (ok (equal (mapcar (lambda (r) (list (getf r :id) (getf r :status) (getf r :reason))) results)
                     '((1 :refused :gone) (2 :refused :disabled))))
          (ok (equal (getf (first results) :text) (getf (ui:ui-explain run 1 1) :text))
              "text is ui-explain's")
          (ok (equal (getf (second results) :text) "disabled: w/save is disabled")))
        (ok (null (hear peer)) "a refused event makes no frame")))))

(deftest an-event-is-applied-at-most-once
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada")))))
        (turn run connection)
        (hear-all peer)
        (dotimes (i 2)
          (say peer '(:type :events :events ((:id 2 :commit 2 :handle 3 :event :click))))
          (turn run connection))
        (ok (equal (types (hear-all peer)) '(:results :frame :results))
            "the retry gets its result again and makes no frame")
        (ok (equal (prop (hl:ui-snapshot run) '("w" "count") :string) "1") "one save")))))

(deftest an-ack-is-a-watermark
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (ok (equal (multiple-value-list (wire:wire-view-acked endpoint 1)) '(nil 0))
            "nothing acknowledged yet")
        (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada")))))
        (turn run connection)
        (say peer '(:type :ack :commit 2 :results 1))
        (turn run connection)
        (hear-all peer)
        (ok (equal (multiple-value-list (wire:wire-view-acked endpoint 1)) '(2 1)))
        (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Bo")))))
        (turn run connection)
        (ok (equal (hear peer) '(:type :results :results ((:id 1 :status :refused :reason :acked))))
            "an id at or below the watermark is not delivered again")
        (ok (eql (ui:ui-run-commit run) 2) "and it makes no commit")
        (testing "the watermark never goes back"
          (say peer '(:type :ack :commit 1 :results 0))
          (turn run connection)
          (ok (equal (multiple-value-list (wire:wire-view-acked endpoint 1)) '(2 1))))
        (testing "a view the endpoint does not have"
          (ok (equal (multiple-value-list (wire:wire-view-acked endpoint 99)) '(nil nil))))))))

(deftest resync-answers-with-the-frame-from-a-commit
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (send-program run '(:bump) connection)
        (send-program run '(:bump) connection)
        (hear-all peer)
        (say peer '(:type :resync :commit 1))
        (turn run connection)
        (ok (equal (hear peer)
                   '(:type :frame :kind :ops :commit 3
                     :ops ((:set 4 :string "1") (:set 4 :string "2")) :seen 0 :from 1)))
        (say peer '(:type :resync))
        (turn run connection)
        (let ((frame (hear peer)))
          (ok (eq (getf frame :kind) :tree))
          (ok (eql (getf frame :commit) 3))
          (ok (member :rules frame) "a tree frame always has the table"))))))

(deftest a-channel-that-drops-leaves-the-view-away
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (wire:channel-close peer)
        (turn run connection)
        (ok (eq (ui:ui-view-link run 1) :away))
        (ok (eq (wire:wire-connection-state connection) :closed))
        (ok (null (wire:wire-endpoint-connections endpoint)) "a closed connection is not listed")
        (ok (eql (wire:wire-pump connection) 0) "pumping a closed connection is harmless")))))

(deftest a-view-returns-on-a-new-channel
  (with-run (run endpoint :commit-history 1)
    (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
      (let ((transport (ui:ui-view-transport run 1)))
        (wire:channel-close peer)
        (turn run connection)
        (send-program run '(:bump))
        (testing "with the commit it has: the ops since"
          (multiple-value-bind (connection peer messages)
              (attach run endpoint :principal "Ada" :view 1 :run "run-1" :commit 1)
            (ok (equal messages
                       '((:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 2)
                         (:type :frame :kind :ops :commit 2 :ops ((:set 4 :string "1"))
                          :seen 0 :from 1))))
            (ok (eq (ui:ui-view-link run 1) :connected))
            (ok (eq (ui:ui-view-transport run 1) transport)
                "one transport per view id, kept across channels")
            (ok (= (length (ui:ui-views run)) 1) "the same view, not a second one")
            (say peer '(:type :ack :commit 2 :results 0))
            (wire:channel-close peer)
            (turn run connection)))
        (send-program run '(:bump))
        (testing "without a commit: from the commit it acknowledged last"
          (multiple-value-bind (connection peer messages)
              (attach run endpoint :principal "Ada" :view 1 :run "run-1")
            (ok (equal (second messages)
                       '(:type :frame :kind :ops :commit 3 :ops ((:set 4 :string "2"))
                         :seen 0 :from 2)))
            (wire:channel-close peer)
            (turn run connection)))
        (send-program run '(:bump))
        (send-program run '(:bump))
        (testing "with a commit the run no longer keeps: the tree"
          (multiple-value-bind (connection peer messages)
              (attach run endpoint :principal "Ada" :view 1 :run "run-1" :commit 3)
            (declare (ignore connection peer))
            (ok (eq (getf (second messages) :kind) :tree))
            (ok (eql (getf (second messages) :commit) 5))))))))

(deftest a-return-ignores-the-hellos-class-and-root
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (wire:channel-close peer)
        (turn run connection))
      (multiple-value-bind (connection peer messages)
          (attach run endpoint :principal "Ada" :view 1 :run "run-1" :commit 1
                               :class :compact :root '("w" "count"))
        (declare (ignore connection peer))
        (ok (equal (first messages)
                   '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1))
            "the view keeps the class and root it was attached with")))))

(deftest a-view-returns-only-for-its-principal
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (wire:channel-close peer)
        (turn run connection))
      (dolist (principal '("Bo" nil (:agent "Ada")))
        (multiple-value-bind (connection peer messages)
            (apply #'attach run endpoint :view 1 :run "run-1" :commit 1
                   (when principal (list :principal principal)))
          (ok (equal (types messages) '(:refused)))
          (ok (eq (getf (first messages) :reason) :denied))
          (ok (eq (hear peer) :eof) "the run end closes a refused channel")
          (ok (eq (wire:wire-connection-state connection) :closed))))
      (ok (eq (ui:ui-view-link run 1) :away) "the view still waits for its owner")
      (multiple-value-bind (connection peer messages)
          (attach run endpoint :view 1 :run "run-1" :commit 1 :principal '(:person "Ada"))
        (declare (ignore connection peer))
        (ok (equal (types messages) '(:welcome :frame)))))))

(deftest a-view-id-of-the-run-that-the-wire-did-not-attach-is-denied
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (let ((local (hl:make-headless-view run :id "desk" :principal '(:person "Ada"))))
        (hl:headless-view-drop local)
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :view "desk" :run "run-1" :principal "Ada")
          (declare (ignore connection peer))
          (ok (equal (types messages) '(:refused)))
          (ok (eq (getf (first messages) :reason) :denied)
              "the wire brings back only views it attached itself"))
        (ok (eq (ui:ui-view-link run "desk") :away))))))

(deftest a-second-channel-takes-a-connected-view-over
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (old-connection old-peer) (attach run endpoint :principal "Ada")
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :principal "Ada" :view 1 :run "run-1" :commit 1)
          (ok (equal (types messages) '(:welcome :frame)))
          (ok (eq (wire:wire-connection-state old-connection) :closed))
          (ok (eq (hear old-peer) :eof) "the old channel is closed, with no link message")
          (ok (eq (ui:ui-view-link run 1) :connected))
          (send-program run '(:bump) connection)
          (ok (eql (getf (hear peer) :commit) 2) "frames go to the new channel"))))))

(deftest authenticate-decides-who-a-hello-is
  (flet ((outcome (authenticate &rest hello)
           (with-run (run endpoint :authenticate authenticate)
             (multiple-value-bind (connection peer messages) (apply #'attach run endpoint hello)
               (declare (ignore peer))
               (list (types messages)
                     (getf (first messages) :reason)
                     (and (wire:wire-connection-view connection)
                          (ui:ui-view-principal run (wire:wire-connection-view connection))))))))
    (testing "a principal"
      (ok (equal (outcome (lambda (hello) (declare (ignore hello)) '(:agent "Robo")) :principal "Ada")
                 '((:welcome :frame) nil (:agent "Robo")))
          "what the function returns wins over the hello's claim"))
    (testing "a name"
      (ok (equal (outcome (lambda (hello) (declare (ignore hello)) "Grace"))
                 '((:welcome :frame) nil (:person "Grace")))))
    (testing "NIL refuses, with reason token"
      (ok (equal (outcome (lambda (hello) (equal (getf hello :token) "s3cret")) :token "guess")
                 '((:refused) :token nil))))
    (testing "T accepts without a principal: the run's own default"
      (let ((default (with-run (run endpoint)
                       (attach run endpoint)
                       (ui:ui-view-principal run 1))))
        (ok (equal (outcome (lambda (hello) (equal (getf hello :token) "s3cret")) :token "s3cret")
                   (list '(:welcome :frame) nil default)))))
    (testing "the function sees the hello as a plist"
      (let ((seen nil))
        (outcome (lambda (hello) (setf seen hello) t) :token "s3cret" :principal "Ada")
        (ok (equal seen '(:type :hello :versions (1) :principal "Ada" :token "s3cret")))))))

(deftest a-refusal-never-repeats-the-token
  (with-run (run endpoint :authenticate (lambda (hello) (declare (ignore hello)) nil))
    (multiple-value-bind (connection peer) (dial endpoint)
      (say peer '(:type :hello :versions (1) :token "a-very-secret-token"))
      (turn run connection)
      (let ((text (wire:channel-receive peer)))
        (ok (search "\"refused\"" text))
        (ok (not (search "a-very-secret-token" text)))))))

(deftest the-runs-view-access-is-the-runs
  (testing "a run that admits no view refuses the hello"
    (with-run (run endpoint :view-access :none)
      (multiple-value-bind (connection peer messages) (attach run endpoint :principal "Ada")
        (declare (ignore peer))
        (ok (equal (types messages) '(:refused)))
        (ok (eq (getf (first messages) :reason) :denied))
        (ok (eq (wire:wire-connection-state connection) :closed))
        (ok (null (ui:ui-views run))))))
  (testing "a run whose views only read refuses their events"
    (with-run (run endpoint :view-access :read)
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada")))))
        (turn run connection)
        (let ((result (first (getf (hear peer) :results))))
          (ok (eq (getf result :status) :refused))
          (ok (eq (getf result :reason) :denied))
          (ok (stringp (getf result :text))))))))

(deftest versions
  (testing "no major in common"
    (with-fixtures ((wired wired))
      (destructuring-bind (run endpoint) wired
        (multiple-value-bind (connection peer) (dial endpoint)
          (say peer '(:type :hello :versions (2 3)))
          (turn run connection)
          (let ((refused (hear peer)))
            (ok (eq (getf refused :type) :refused))
            (ok (eq (getf refused :reason) :version))
            (ok (equal (getf refused :versions) '(1))))
          (ok (eq (hear peer) :eof))))))
  (testing "an endpoint made for other majors"
    (with-run (run endpoint :versions '(2))
      (multiple-value-bind (connection peer messages) (attach run endpoint)
        (declare (ignore connection peer))
        (ok (eq (getf (first messages) :reason) :version))
        (ok (equal (getf (first messages) :versions) '(2)))))))

(deftest restoration-and-facts-reach-the-run
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (say peer '(:type :restoration :entries ((("w" "name") :caret 3) (("w") :width 640))))
        (say peer '(:type :facts :facts ((:width 640) (:pointer :fine) (:pointer nil))))
        (turn run connection)
        (ok (null (hear peer)) "neither is answered")
        (ok (equal (ui:ui-restoration run 1) '((("w" "name") :caret 3) (("w") :width 640))))
        (testing "what the run cannot keep is answered as data"
          (say peer '(:type :restoration :entries ((() :caret 1))))
          (say peer '(:type :facts :facts ((:size (640 480)))))
          (turn run connection)
          (let ((messages (hear-all peer)))
            (ok (equal (mapcar (lambda (m) (list (getf m :type) (getf m :reason) (getf m :of))) messages)
                       '((:error :malformed "restoration") (:error :malformed "facts"))))))
        (wire:channel-close peer)
        (turn run connection))
      (testing "the record goes back to the view when it returns"
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :principal "Ada" :view 1 :run "run-1" :commit 1)
          (declare (ignore connection peer))
          (ok (equal (types messages) '(:welcome :frame :restoration)))
          (ok (equal (third messages)
                     '(:type :restoration :entries ((("w" "name") :caret 3) (("w") :width 640))))))))))

(deftest bye-detaches-the-view
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (say peer '(:type :bye))
        (turn run connection)
        (ok (eq (hear peer) :eof) "no link message after a bye: the channel closes")
        (ok (eq (wire:wire-connection-state connection) :closed))
        (ok (eq (ui:ui-view-link run 1) :detached))))))

(deftest a-view-the-program-gives-up-is-told
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (ui:ui-detach-view run 1)
        (turn run connection)
        (ok (equal (hear peer) '(:type :link :link :detached :reason :closed)))
        (ok (eq (hear peer) :eof))
        (ok (eq (wire:wire-connection-state connection) :closed))))))

(deftest the-end-of-the-run
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (multiple-value-bind (pending pending-peer) (dial endpoint)
          (send-program run :quit connection pending)
          (ok (not (ui:ui-run-live-p run)))
          (ok (equal (hear-all peer)
                     '((:type :frame :kind :end :commit 1 :ops ((:remove 0 1) (:destroy 1))
                        :seen 0 :from 1)
                       (:type :link :link :detached :reason :ended))))
          (ok (eq (hear peer) :eof))
          (ok (eq (wire:wire-connection-state connection) :closed))
          (testing "a connection that had not said hello is refused at its next pump"
            (ok (eq (getf (hear pending-peer) :reason) :ended))
            (ok (eq (hear pending-peer) :eof))
            (ok (eq (wire:wire-connection-state pending) :closed)))
          (testing "a hello after the end"
            (multiple-value-bind (late late-peer) (dial endpoint)
              (say late-peer '(:type :hello :versions (1)))
              (wire:wire-pump late)
              (ok (eq (getf (hear late-peer) :reason) :ended)))))))))

(deftest nothing-a-peer-sends-signals-from-the-pump
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (dolist (text '("this is not JSON" "[1,2,3]" "{\"no\":\"type\"}" "{\"type\":\"events\"}"
                        "{\"type\":\"flurb\"}" "{\"type\":\"call\",\"id\":1}"
                        "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":1,\"ops\":[],\"seen\":0}"
                        "{\"type\":\"hello\",\"versions\":[1]}"
                        "{\"type\":\"events\",\"events\":[{\"id\":1,\"handle\":2,\"event\":\"change\",\"payload\":[{\"$sym\":\"no-such-package-of-the-wire:x\"}]}]}"
                        "{\"type\":\"events\",\"events\":[{\"id\":2,\"handle\":2,\"event\":\"no-such-event\",\"payload\":[1,2,3]}]}"
                        "{\"type\":\"resync\",\"commit\":-5}"
                        "{\"type\":\"ack\",\"commit\":99,\"results\":-1}"))
          (say-text peer text)
          (ok (handler-case (progn (turn run connection) t)
                (error () nil))
              text))
        (ok (eq (wire:wire-connection-state connection) :attached) "the connection goes on")
        (ok (ui:ui-run-live-p run))
        (let ((messages (hear-all peer)))
          (ok (equal (mapcar (lambda (m) (list (getf m :type) (getf m :reason) (getf m :of)))
                             (subseq messages 0 8))
                     '((:error :malformed nil) (:error :malformed nil) (:error :malformed nil)
                       (:error :malformed nil) (:error :unknown-message "flurb")
                       (:error :unknown-message "call") (:error :unknown-message "frame")
                       (:error :malformed "hello")))))
        (say peer '(:type :ping :n 9))
        (turn run connection)
        (ok (equal (hear peer) '(:type :pong :n 9)))))))

(deftest a-send-that-fails-leaves-the-view-away
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (attach run endpoint :principal "Ada")
        (wire:channel-close peer)
        (ui:ui-send '(:bump) run)
        (hl:ui-step run)
        (ok (integerp (wire:wire-pump connection)) "the pump does not signal")
        (ok (eq (wire:wire-connection-state connection) :closed))
        (ok (eq (ui:ui-view-link run 1) :away))))))

(deftest a-prop-with-no-wire-form-is-the-programs-error
  (ok (subtypep 'wire:wire-encode-error 'wire:wire-error))
  (ok (signals (setf *sink* (wire:encode-message
                             (list :type :frame :kind :ops :commit 1 :seen 0
                                   :ops (list (list :set 1 :value (make-hash-table))))))
               'wire:wire-encode-error)))

(deftest serve-pumps-from-a-thread
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (dial endpoint)
        (ok (eq (wire:wire-serve connection) connection))
        (flet ((await (type)
                 ;; The reader thread hands each message to the run's queue; the test
                 ;; thread is the run's loop.
                 (loop repeat 400
                       do (hl:ui-step run)
                          (let ((text (wire:channel-receive peer :timeout 0.05)))
                            (when (stringp text)
                              (let ((message (wire:decode-message text)))
                                (when (eq (getf message :type) type) (return message))))))))
          (say peer '(:type :hello :versions (1) :principal "Ada"))
          (ok (await :welcome))
          (ok (eq (getf (await :frame) :kind) :tree))
          (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada")))))
          (ok (equal (await :results) '(:type :results :results ((:id 1 :status :applied)))))
          (ok (equal (getf (await :frame) :ops) '((:set 3 :enabled t))))
          (ui:ui-send '(:bump) run)
          (ok (equal (getf (await :frame) :ops) '((:set 4 :string "1")))
              "a frame the program caused is written without a pump")
          (say peer '(:type :bye))
          (loop repeat 400
                until (eq (wire:wire-connection-state connection) :closed)
                do (hl:ui-step run) (sleep 0.01))
          (ok (eq (wire:wire-connection-state connection) :closed))
          (ok (eq (ui:ui-view-link run 1) :detached)))))))
