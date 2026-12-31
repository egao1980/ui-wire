(in-package #:ui-wire/tests)

;;; A channel for an end that has no socket and no thread of its own (ui-wire#47): a run
;;; end in a web worker. What the end sends goes to a function of the host; what the other
;;; side posted is delivered by the host's message event, one text each.

(defun post-channel-with-log ()
  "A post channel, and a function that returns what it posted so far, oldest first."
  (let ((posted '()))
    (values (wire:make-post-channel (lambda (text) (push text posted)))
            (lambda () (reverse posted)))))

(deftest a-post-channel-sends-through-its-function
  (multiple-value-bind (channel posted) (post-channel-with-log)
    (ok (typep channel 'wire:post-channel))
    (ok (typep channel 'wire:wire-channel))
    (ok (wire:channel-open-p channel))
    (ok (equal (wire:channel-send channel "one") "one"))
    (wire:channel-send channel "two")
    (ok (equal (funcall posted) '("one" "two")) "each text is posted at once, in order")
    (ok (null (wire:channel-receive channel)) "an end does not read what it sent")))

(deftest a-post-channel-reads-what-was-delivered-in-order
  (let ((channel (wire:make-post-channel #'identity)))
    (ok (null (wire:channel-receive channel)) "nothing waits: NIL")
    (ok (eq (wire:post-channel-deliver channel "a") t))
    (wire:post-channel-deliver channel "b")
    (ok (equal (wire:channel-receive channel) "a"))
    (ok (equal (wire:channel-receive channel) "b"))
    (ok (null (wire:channel-receive channel)))
    (ok (null (wire:channel-receive channel :timeout 0.05)) "a timeout with no thread to deliver ends")))

(deftest a-closed-post-channel-reads-eof-after-what-was-delivered
  (let* ((closed 0)
         (channel (wire:make-post-channel #'identity :on-close (lambda () (incf closed)))))
    (wire:post-channel-deliver channel "last")
    (wire:channel-close channel)
    (ok (not (wire:channel-open-p channel)))
    (ok (equal (wire:channel-receive channel) "last") "what came before the close is still read")
    (ok (eq (wire:channel-receive channel) :eof))
    (ok (eq (wire:channel-receive channel) :eof) "and again")
    (ok (null (wire:post-channel-deliver channel "late")) "what comes after the close is dropped")
    (ok (eq (wire:channel-receive channel) :eof))
    (wire:channel-close channel)
    (ok (= closed 1) "the host is told once")))

(deftest sending-on-a-closed-post-channel-is-a-condition
  (multiple-value-bind (channel posted) (post-channel-with-log)
    (wire:channel-close channel)
    (ok (signals (setf *sink* (wire:channel-send channel "x")) 'wire:wire-channel-closed))
    (ok (null (funcall posted)) "nothing is posted")
    (handler-case (progn (setf *sink* (wire:channel-send channel "x")) (fail "no error"))
      (wire:wire-channel-closed (e)
        (ok (eq (wire:wire-error-channel e) channel))))))

(deftest a-post-channel-takes-strings-and-a-function
  (ok (signals (setf *sink* (wire:make-post-channel "no function")) 'type-error))
  (let ((channel (wire:make-post-channel #'identity)))
    (ok (signals (setf *sink* (wire:post-channel-deliver channel 42)) 'type-error))))

(deftest a-full-post-channel-drops-what-is-delivered
  (let ((channel (wire:make-post-channel #'identity :max-inbox-size 10)))
    (ok (wire:post-channel-deliver channel "12345"))
    (ok (wire:post-channel-deliver channel "67890"))
    (ok (null (wire:post-channel-deliver channel "x")) "no room: not taken")
    (ok (equal (wire:channel-receive channel) "12345"))
    (ok (wire:post-channel-deliver channel "x") "room again")))

(deftest a-run-end-on-a-post-channel-needs-no-thread
  ;; The whole exchange of the README, with the run stepped by hand: hello, welcome and
  ;; the tree, an event, the commit, its results and frame. No thread is started.
  (let ((threads (length (bt:all-threads))))
    (with-run (run endpoint)
      (multiple-value-bind (channel posted) (post-channel-with-log)
        (let ((connection (wire:wire-accept endpoint channel)))
          (flet ((deliver (message)
                   (wire:post-channel-deliver channel (wire:encode-message message))
                   (prog1 (wire:wire-pump connection)
                     (when (ui:ui-run-live-p run) (hl:ui-step run))
                     (wire:wire-pump connection)))
                 (said () (mapcar #'wire:decode-message (funcall posted))))
            (ok (= (deliver '(:type :hello :versions (1) :principal "Ada")) 1))
            (ok (equal (types (said)) '(:welcome :frame)))
            (ok (eq (wire:wire-connection-state connection) :attached))
            (deliver '(:type :ack :commit 1 :results 0))
            ;; Handle 2 is the input "name" of the conformance program.
            (deliver '(:type :events
                       :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada")))))
            (let ((results (first (of-type :results (said))))
                  (frames (of-type :frame (said))))
              (ok (equal (getf (first (getf results :results)) :status) :applied))
              (ok (= (length frames) 2) "the commit of the event is a second frame")
              (ok (eq (getf (second frames) :kind) :ops))
              (ok (= (getf (second frames) :commit) 2)))))
        (ok (= (length (bt:all-threads)) threads) "no thread was started")))))
