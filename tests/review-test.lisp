(in-package #:ui-wire/tests)

;;; What the review of slice UW found and the sealed tests did not see. One or more tests
;;; per finding; the ids are those of the review.

(defun wait-until (test &key run (seconds 10))
  "True as soon as TEST holds, NIL when it does not within SECONDS. The calling thread is
the loop of RUN meanwhile."
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        thereis (funcall test)
        while (< (get-internal-real-time) deadline)
        do (when (and run (ui:ui-run-live-p run)) (hl:ui-step run))
           (bt:thread-yield)))

(defun reader-threads ()
  "The live reader threads of served connections."
  (remove "ui-wire reader" (bt:all-threads) :key #'bt:thread-name :test-not #'equal))

(defun closed-p (connection)
  (eq (wire:wire-connection-state connection) :closed))

(defun next-text (channel)
  "The next text of CHANNEL as a plist, or :EOF; NIL when none comes in ten seconds."
  (let ((text (wire:channel-receive channel :timeout 10)))
    (if (stringp text) (wire:decode-message text) text)))

;;; ---- M1: the display is the run's own ----

(deftest a-hello-for-the-display-is-denied
  (dolist (authenticate (list nil (constantly t)))
    (dolist (hello '("\"view\":{\"$kw\":\"display\"}"
                     "\"view\":{\"$kw\":\"|DISPLAY\"}"
                     "\"view\":{\"$sym\":\"keyword:display\"}"
                     "\"view\":{\"$kw\":\"display\"},\"run\":\"run-1\""
                     "\"view\":{\"$kw\":\"display\"},\"run\":\"another\""))
      (testing (format nil "~A, ~:[no authenticate~;authenticate accepts~]" hello authenticate)
        (with-run (run endpoint :authenticate authenticate)
          (ui:ui-report-restoration run :display '((("w" "name") :scroll 42)))
          (let ((views (ui:ui-views run)))
            (multiple-value-bind (connection peer) (dial endpoint)
              (say-text peer (format nil "{\"type\":\"hello\",\"versions\":[1],~A}" hello))
              (turn run connection)
              (let ((answer (hear peer)))
                (ok (eq (getf answer :type) :refused))
                (ok (eq (getf answer :reason) :denied)))
              (ok (eq (hear peer) :eof) "no restoration, and the channel is closed")
              (ok (closed-p connection))
              (ok (equal (ui:ui-views run) views) "the run has no view more")
              (ok (equal (ui:ui-restoration run :display) '((("w" "name") :scroll 42)))))))))))

;;; ---- M2, S1: a served connection ----

(deftest a-served-channel-that-drops-leaves-the-view-away
  (let ((before (reader-threads)))
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (dial endpoint)
        (wire:wire-serve connection)
        (say peer '(:type :hello :versions (1) :view "s"))
        (ok (wait-until (lambda () (eq (wire:wire-connection-state connection) :attached)) :run run))
        (wire:channel-close peer)
        (ok (wait-until (lambda () (eq (ui:ui-view-link run "s") :away)) :run run)
            "the view is away")
        (ok (wait-until (lambda () (closed-p connection)) :run run))
        (ok (wait-until (lambda () (null (set-difference (reader-threads) before))) :run run)
            "its reader is gone")
        (testing "and comes back on another channel"
          (multiple-value-bind (again peer) (dial endpoint)
            (wire:wire-serve again)
            (say peer '(:type :hello :versions (1) :view "s"))
            (ok (wait-until (lambda () (eq (ui:ui-view-link run "s") :connected)) :run run))))))
    (ok (wait-until (lambda () (null (set-difference (reader-threads) before))))
        "the end of the run ends the reader")))

(deftest a-served-handshake-ends-with-its-run
  (testing "a peer that waits is refused"
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (dial endpoint)
        (wire:wire-serve connection)
        (ui:ui-stop run)
        (ok (eq (getf (next-text peer) :reason) :ended))
        (ok (eq (next-text peer) :eof))
        (ok (wait-until (lambda () (closed-p connection)))))))
  (testing "a peer that says hello after the end is refused"
    (with-run (run endpoint)
      (ui:ui-stop run)
      (multiple-value-bind (connection peer) (dial endpoint)
        (say peer '(:type :hello :versions (1)))
        (wire:wire-serve connection)
        (ok (eq (getf (next-text peer) :reason) :ended))
        (ok (wait-until (lambda () (closed-p connection)))))))
  (testing "a peer that drops when the run takes no more calls: the connection closes still"
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (dial endpoint)
        (wire:wire-serve connection)
        (wire:channel-close peer)
        (ui:ui-stop run)
        (ok (wait-until (lambda () (closed-p connection))))))))

(deftest serving-twice-starts-one-reader
  (let ((before (reader-threads)))
    (with-run (run endpoint)
      (multiple-value-bind (connection peer) (dial endpoint)
        (ok (eq (wire:wire-serve connection) connection))
        (ok (eq (wire:wire-serve connection) connection))
        (ok (= (length (set-difference (reader-threads) before)) 1))
        (wire:channel-close peer)
        (ok (wait-until (lambda () (null (set-difference (reader-threads) before))) :run run))))))

;;; ---- S2, S7: the script runner and an end that is wrong ----

(defclass crashing-end (silent-end)
  ((crash-in :initarg :crash-in :reader crash-in :documentation "The name of what signals.")
   (closed :initform 0 :accessor times-closed))
  (:documentation "An end whose harness signals in one of its methods."))

(defun crash (harness where)
  (when (equal (crash-in harness) where) (error "the end crashed in ~A" where)))

(defmethod conf:conformance-connect :before ((harness crashing-end)) (crash harness "connect"))
(defmethod conf:conformance-break :before ((harness crashing-end)) (crash harness "break"))
(defmethod conf:conformance-do :before ((harness crashing-end) op step)
  (declare (ignore op step))
  (crash harness "do"))
(defmethod conf:conformance-settle :before ((harness crashing-end)) (crash harness "settle"))
(defmethod conf:conformance-state ((harness crashing-end)) (crash harness "state") '())
(defmethod conf:conformance-close ((harness crashing-end))
  (incf (times-closed harness))
  (crash harness "close"))

(defun failures-of (steps harness)
  "The failures of a script of STEPS, JSON text, against HARNESS."
  (let ((report (conf:run-conformance-script
                 (json:decode (format nil "{\"name\":\"x\",\"end\":\"run\",\"steps\":[~A]}" steps))
                 :harness harness)))
    (ok (eq (conf:conformance-report-passed-p report)
            (null (conf:conformance-report-failures report))))
    (conf:conformance-report-failures report)))

(deftest an-error-of-the-harness-is-the-failure-of-its-step
  (loop for (where steps step) in '(("connect" "{\"expect-none\":true}" 0)
                                    ("settle" "{\"expect-none\":true}" 0)
                                    ("do" "{\"expect-none\":true},{\"do\":\"quit\"}" 1)
                                    ("break" "{\"expect-none\":true},{\"do\":\"break\"}" 1)
                                    ("state" "{\"expect-none\":true},{\"state\":{}}" 1)
                                    ("close" "{\"expect-none\":true},{\"expect-none\":true}" 1))
        do (testing where
             (let* ((harness (make-instance 'crashing-end :crash-in where))
                    (failures (failures-of steps harness)))
               (ok (= (length failures) 1))
               (ok (eql (getf (first failures) :step) step))
               (ok (search (format nil "crashed in ~A" where) (getf (first failures) :got))
                   "got is the text of the error")
               (ok (= (times-closed harness) 1))))))

(deftest a-step-the-runner-cannot-play-is-a-failure
  (dolist (step '("{\"frobnicate\":1}" "{\"send\":{\"type\":{\"$ref\":\"nobody\"}}}"))
    (let ((failures (failures-of (format nil "{\"expect-none\":true},~A" step)
                                 (make-instance 'silent-end))))
      (ok (= (length failures) 1))
      (ok (eql (getf (first failures) :step) 1))
      (ok (stringp (getf (first failures) :got))))))

(defclass closing-end (silent-end) ()
  (:documentation "An end that closes the channel instead of answering."))

(defmethod conf:conformance-settle ((harness closing-end))
  (mapc #'wire:channel-close (peers harness)))

(deftest a-closed-channel-is-not-silence-in-a-report
  (flet ((got (end)
           (getf (first (failures-of "{\"expect-none\":true},{\"expect\":{\"type\":\"welcome\"}}"
                                     (make-instance end)))
                 :got :no-failure)))
    (ok (eq (got 'closing-end) :closed))
    (ok (null (got 'silent-end)) "silence")))

;;; ---- S3: a view that was given up is forgotten ----

(deftest a-view-given-up-leaves-nothing-at-the-endpoint
  (flet ((acked (endpoint) (multiple-value-list (wire:wire-view-acked endpoint "s"))))
    (testing "bye"
      (with-run (run endpoint)
        (multiple-value-bind (connection peer) (attach run endpoint :view "s")
          (ok (equal (acked endpoint) '(nil 0)))
          (say peer '(:type :bye))
          (turn run connection)
          (ok (equal (acked endpoint) '(nil nil)))
          (testing "and its id is not used again"
            (multiple-value-bind (connection peer messages) (attach run endpoint :view "s")
              (declare (ignore connection peer))
              (ok (equal (types messages) '(:refused))))))))
    (testing "the program closes it"
      (with-run (run endpoint)
        (let ((connection (attach run endpoint :view "s")))
          (ui:ui-detach-view run "s")
          (turn run connection)
          (ok (equal (acked endpoint) '(nil nil))))))
    (testing "the program closes it while it is away"
      (with-run (run endpoint)
        (multiple-value-bind (connection peer) (attach run endpoint :view "s")
          (wire:channel-close peer)
          (turn run connection)
          (ok (equal (acked endpoint) '(nil 0)) "away: it may return")
          (ui:ui-detach-view run "s")
          (ok (equal (acked endpoint) '(nil nil))))))
    (testing "the end of the run"
      (with-run (run endpoint)
        (let ((connection (attach run endpoint :view "s")))
          (send-program run :quit connection)
          (ok (equal (acked endpoint) '(nil nil))))))))

;;; ---- S4: a value with no wire form ----

(defclass unwritable-program () ()
  (:documentation "A text input whose value is what the last (:v VALUE) said."))

(defmethod ui:ui-init ((program unwritable-program)) "")

(defmethod ui:ui-update ((program unwritable-program) model message)
  (declare (ignore model))
  (values (second message) nil))

(defmethod ui:ui-view ((program unwritable-program) model)
  (ui:window (list (ui:text-input "f" :key "f" :value model :on-change '(:v)))
             :key "w" :title "T"))

(defun call-with-unwritable-value (function)
  "Call FUNCTION with a run whose view \"s\" was not sent the last commit, in which the
value of the input is (1 #<hash table>); its endpoint; the connection; the peer's end."
  (let* ((run (hl:make-headless-ui (make-instance 'unwritable-program)))
         (endpoint (wire:make-wire-endpoint run :run-id "run-1"))
         (causes '()))
    (handler-bind ((ui:ui-transport-error (lambda (condition)
                                            (push (type-of (ui:ui-error-cause condition)) causes)
                                            (continue condition))))
      (unwind-protect
           (multiple-value-bind (connection peer) (attach run endpoint :view "s")
             (ui:ui-send (list :v (list 1 (make-hash-table))) run)
             (hl:ui-step run)
             (ok (equal causes '(wire:wire-encode-error)) "the program is told when it commits")
             (setf causes '())
             (funcall function run endpoint connection peer)
             (ok (null causes) "and nobody is told of it by a peer's message"))
        (stop run)))))

(defun input-value (frame)
  "The value of the text input that the ops of FRAME give it."
  (loop for (kind handle third fourth) in (getf frame :ops)
        when (and (eq kind :create) (eql handle 2)) return (cdr (assoc :value fourth))
        when (and (eq kind :set) (eql handle 2) (eq third :value)) return fourth))

(deftest a-resync-over-a-value-with-no-wire-form
  (call-with-unwritable-value
   (lambda (run endpoint connection peer)
     (declare (ignore endpoint))
     (say peer '(:type :resync :commit 1))
     (say peer '(:type :resync))
     (say peer '(:type :ping :n 1))
     (ok (eql (wire:wire-pump connection) 3))
     (let ((messages (hear-all peer)))
       (ok (equal (types messages) '(:frame :frame :pong)))
       (ok (equal (mapcar (lambda (frame) (getf frame :kind)) (of-type :frame messages))
                  '(:ops :tree)))
       (ok (eql (getf (first messages) :from) 1))
       (ok (equal (mapcar #'input-value (of-type :frame messages)) '((1 nil) (1 nil)))
           "NIL stands for what has no wire form"))
     (ok (ui:ui-run-live-p run)))))

(deftest a-refusal-whose-current-value-has-no-wire-form
  (call-with-unwritable-value
   (lambda (run endpoint connection peer)
     (declare (ignore endpoint))
     (say peer '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change
                                         :payload ("x") :queued t))))
     (ok (eql (wire:wire-pump connection) 1))
     (let ((result (first (getf (hear peer) :results))))
       (ok (equal (list (getf result :id) (getf result :status) (getf result :reason))
                  '(1 :refused :stale)))
       (ok (stringp (getf result :text)))
       (ok (eq (getf result :current :none) :none) "current is left out"))
     (ok (ui:ui-run-live-p run)))))

(deftest an-attach-over-a-value-with-no-wire-form
  (call-with-unwritable-value
   (lambda (run endpoint connection peer)
     (declare (ignore connection peer))
     (testing "a new view"
       (let ((messages (nth-value 2 (attach run endpoint :view "n"))))
         (ok (equal (types messages) '(:welcome :frame)))
         (ok (equal (input-value (second messages)) '(1 nil))))
       (ok (equal (multiple-value-list (wire:wire-view-acked endpoint "n")) '(nil 0))
           "the endpoint knows it"))
     (testing "a view that returns"
       (let ((messages (nth-value 2 (attach run endpoint :view "s" :commit 1))))
         (ok (equal (types messages) '(:welcome :frame)))
         (ok (equal (input-value (second messages)) '(1 nil))))))))

;;; ---- S5: bounds ----

(defun ping-text (size)
  "A ping of SIZE characters."
  (let ((frame "{\"type\":\"ping\",\"n\":\"\"}"))
    (format nil "{\"type\":\"ping\",\"n\":\"~A\"}"
            (make-string (- size (length frame)) :initial-element #\a))))

(deftest an-endpoint-bounds-a-message
  (with-run (run endpoint)
    (let ((endpoint (wire:make-wire-endpoint run :max-message-size 100)))
      (testing "in the handshake"
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :token (make-string 100 :initial-element #\a))
          (ok (equal (mapcar (lambda (message) (getf message :reason)) messages) '(:malformed)))
          (ok (eq (hear peer) :eof))
          (ok (closed-p connection))))
      (testing "when attached"
        (multiple-value-bind (connection peer) (attach run endpoint)
          (say-text peer (ping-text 100))
          (say-text peer (ping-text 101))
          (say-text peer (ping-text 100))
          (turn run connection)
          (let ((messages (hear-all peer)))
            (ok (equal (types messages) '(:pong :error :pong)))
            (ok (eq (getf (second messages) :reason) :malformed))))))))

(deftest a-view-bounds-a-message
  (multiple-value-bind (view peer) (connected-view :max-message-size 5000)
    (hear-all peer)
    (say-text peer (ping-text 5000))
    (say-text peer (ping-text 5001))
    (wire:wire-view-pump view)
    (let ((messages (hear-all peer)))
      (ok (equal (types messages) '(:pong :error)))
      (ok (eq (getf (second messages) :reason) :malformed)))
    (ok (eq (wire:wire-view-link view) :connected))))

(deftest the-default-bound-and-none
  (with-run (run endpoint)
    (flet ((answers (endpoint)
             (multiple-value-bind (connection peer) (attach run endpoint)
               (say-text peer (ping-text 1048576))
               (say-text peer (ping-text 1048577))
               (turn run connection)
               (types (hear-all peer)))))
      (ok (equal (answers endpoint) '(:pong :error)))
      (ok (equal (answers (wire:make-wire-endpoint run :max-message-size nil)) '(:pong :pong)))))
  (testing "a stream channel"
    (flet ((line (size &rest options)
             (wire:channel-receive
              (apply #'wire:make-stream-channel
                     (make-string-input-stream (format nil "~A~%" (ping-text size)))
                     (make-broadcast-stream) options))))
      (ok (= (length (line 1048576)) 1048576))
      (ok (signals (wire:decode-message (line 1048577)) 'wire:wire-decode-error))
      (ok (= (length (line 1048577 :max-line-length nil)) 1048577)))))

(deftest a-bound-is-a-positive-integer-or-nil
  (with-run (run endpoint)
    (dolist (bound '(-1 1.5 "10" :none))
      (ok (signals (wire:make-wire-endpoint run :max-message-size bound) 'type-error))
      (ok (signals (wire:make-wire-view :max-message-size bound) 'type-error))
      (ok (signals (wire:make-stream-channel (make-string-input-stream "") (make-broadcast-stream)
                                             :max-line-length bound)
                   'type-error)))))

(deftest a-stream-channel-bounds-a-line
  (flet ((texts (input limit)
           (loop with channel = (wire:make-stream-channel (make-string-input-stream input)
                                                          (make-broadcast-stream)
                                                          :max-line-length limit)
                 for text = (wire:channel-receive channel)
                 until (eq text :eof) collect text))
         (malformed-p (text)
           (and (stringp text)
                (handler-case (progn (wire:decode-message text) nil)
                  (wire:wire-decode-error (condition)
                    (eq (wire:wire-error-reason condition) :malformed))))))
    (let* ((bye "{\"type\":\"bye\"}")
           (size (length bye)))
      (testing "a longer line is one malformed message, and the next line is read"
        (let ((texts (texts (format nil "~A~%~A~A~%~A~%" bye bye (make-string 1000 :initial-element #\Space) bye)
                            size)))
          (ok (= (length texts) 3))
          (ok (equal (first texts) bye) "a line of the bound's length passes")
          (ok (malformed-p (second texts)) "though the part within the bound is a message")
          (ok (equal (third texts) bye))))
      (testing "a line without an end"
        (let ((texts (texts (format nil "~A~A" bye bye) size)))
          (ok (= (length texts) 1))
          (ok (malformed-p (first texts)))
          (ok (< (length (first texts)) 200) "the line is not handed on"))))))

(deftest an-int-has-as-many-digits-as-a-json-number
  (flet ((int (size)
           (wire:wire-datum (json:decode (format nil "{\"$int\":\"~A\"}"
                                                 (make-string size :initial-element #\7)))))
         (reason (thunk)
           (handler-case (progn (funcall thunk) nil)
             (wire:wire-decode-error (condition) (wire:wire-error-reason condition)))))
    (ok (integerp (int 4300)))
    (ok (eq (reason (lambda () (int 4301))) :malformed))
    (testing "the bound is json-protocol's"
      (let ((json:*json-max-number-length* 20))
        (ok (integerp (int 20)))
        (ok (eq (reason (lambda () (int 21))) :malformed))))
    (testing "and stands when json-protocol has none"
      (let ((json:*json-max-number-length* nil))
        (ok (integerp (int 4300)))
        (ok (eq (reason (lambda () (int 4301))) :malformed))))))

;;; ---- ui-wire#15: a fault of a channel class is told ----

(defclass faulty (wire:wire-channel)
  ((inner :initarg :inner :reader faulty-inner)
   (operation :initarg :operation :reader faulty-operation :documentation "The one that fails.")
   (fault :initarg :fault :reader faulty-fault :documentation "Called with the text to fail."))
  (:documentation "A channel over INNER with one operation that signals."))

(flet ((try (channel operation &optional (text ""))
         (when (eq operation (faulty-operation channel))
           (funcall (faulty-fault channel) text))))
  (defmethod wire:channel-send ((channel faulty) text)
    (try channel :send text)
    (wire:channel-send (faulty-inner channel) text))
  (defmethod wire:channel-receive ((channel faulty) &key (timeout 0))
    (try channel :receive)
    (wire:channel-receive (faulty-inner channel) :timeout timeout))
  (defmethod wire:channel-close ((channel faulty))
    (wire:channel-close (faulty-inner channel))
    (try channel :close))
  (defmethod wire:channel-open-p ((channel faulty))
    (wire:channel-open-p (faulty-inner channel))))

(defun warnings-of (function)
  "Call FUNCTION. The texts of the warnings it signalled, muffled."
  (let ((texts '()))
    (handler-bind ((warning (lambda (warning)
                              (push (princ-to-string warning) texts)
                              (muffle-warning warning))))
      (funcall function))
    (nreverse texts)))

(defun warnings-of-connection (operation fault)
  "The warnings of a connection whose channel has FAULT in OPERATION, from the hello to its
end, and whether it is closed."
  (with-run (run endpoint)
    (multiple-value-bind (ours peer) (wire:make-memory-channel-pair)
      (let ((connection (wire:wire-accept endpoint (make-instance 'faulty :inner ours :operation operation
                                                                          :fault fault))))
        (say peer '(:type :hello :versions (1) :principal "Ada"))
        (values (warnings-of (lambda ()
                               (turn run connection)
                               (wire:channel-close peer)
                               (turn run connection)))
                (closed-p connection))))))

(deftest-parametrize a-fault-of-a-channel-class-is-a-warning
    ((operation name)
     (:send "CHANNEL-SEND")
     (:receive "CHANNEL-RECEIVE")
     (:close "CHANNEL-CLOSE"))
  (multiple-value-bind (warnings closed)
      (warnings-of-connection operation (lambda (text) (error "no way to write ~A" text)))
    (ok closed "the connection ends all the same")
    (ok warnings)
    (dolist (warning warnings)
      (ok (and (search name warning) (search "FAULTY" warning) (search "SIMPLE-ERROR" warning))
          "it names the operation, the class of the channel and the error")
      (ok (not (search "no way" warning)) "but not the error's text, which has the message"))))

(deftest-parametrize a-dropped-link-is-no-warning
    ((operation condition)
     (:send 'wire:wire-channel-closed)
     (:send 'end-of-file)
     (:receive 'end-of-file)
     (:close 'end-of-file))
  (multiple-value-bind (warnings closed)
      (warnings-of-connection operation (lambda (text) (declare (ignore text)) (error condition)))
    (ok closed)
    (ok (null warnings) (format nil "~S" warnings))))

(deftest a-fault-at-the-view-end-is-a-warning-too
  (let* ((view (wire:make-wire-view))
         (warnings (warnings-of
                    (lambda ()
                      (wire:wire-view-connect
                       view (make-instance 'faulty :inner (wire:make-memory-channel-pair) :operation :send
                                                   :fault (lambda (text) (error "no way to write ~A" text))))))))
    (ok (eq (wire:wire-view-link view) :away))
    (ok (= 1 (length warnings)))
    (ok (search "CHANNEL-SEND" (first warnings)))))
