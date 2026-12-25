(in-package #:ui-wire/ws/tests)

;;; The channel rules of UW over a real socket, and WIRE-DIAL.

(deftest the-subprotocol-is-the-wires-major-version
  (ok (equal wws:+wire-subprotocol+ "ui-wire.1")))

(deftest a-socket-carries-messages-in-order-both-ways
  (with-channel-pair (run-end view-end)
    (ok (typep run-end 'wws:ws-channel))
    (ok (typep view-end 'wws:ws-channel))
    (ok (typep view-end 'wire:wire-channel))
    (ok (wire:channel-open-p run-end))
    (ok (wire:channel-open-p view-end))
    (dotimes (i 50)
      (wire:channel-send view-end (format nil "up ~D" i))
      (wire:channel-send run-end (format nil "down ~D" i)))
    (ok (equal (loop repeat 50 collect (receive run-end))
               (loop for i below 50 collect (format nil "up ~D" i))))
    (ok (equal (loop repeat 50 collect (receive view-end))
               (loop for i below 50 collect (format nil "down ~D" i))))
    (ok (null (wire:channel-receive run-end)) "nothing more: NIL at once")
    (ok (null (wire:channel-receive view-end)))))

(deftest text-outside-ascii-arrives-as-it-was-sent
  (with-channel-pair (run-end view-end)
    (let ((text (format nil "{\"s\":\"Ünïcödé — 日本語 ~C\"}" (code-char #x1F388))))
      (wire:channel-send view-end text)
      (ok (equal (receive run-end) text))
      (wire:channel-send run-end text)
      (ok (equal (receive view-end) text)))))

(deftest both-ends-speak-the-subprotocol
  (with-channel-pair (run-end view-end)
    (ok (equal (ws:connection-protocol (wws:ws-channel-connection view-end)) "ui-wire.1"))
    (ok (equal (ws:connection-protocol (wws:ws-channel-connection run-end)) "ui-wire.1"))))

(deftest a-closed-socket-reads-eof-after-what-was-sent
  (with-channel-pair (run-end view-end)
    (wire:channel-send view-end "a")
    (wire:channel-send view-end "b")
    (wire:channel-close view-end)
    (ok (not (wire:channel-open-p view-end)))
    (ok (equal (receive run-end) "a"))
    (ok (equal (receive run-end) "b"))
    (ok (eq (receive run-end) :eof) "the close wakes a waiting receive")
    (ok (eq (wire:channel-receive run-end) :eof) "and it stays the end")
    (ok (not (wire:channel-open-p run-end)) "closed by the peer is closed")
    (ok (eq (wire:channel-receive view-end) :eof) "the end that closed reads the end too")))

(deftest closing-is-idempotent-from-either-end
  (with-channel-pair (run-end view-end)
    (wire:channel-close run-end)
    (wire:channel-close run-end)
    (ok (eq (receive view-end) :eof))
    (wire:channel-close view-end)
    (wire:channel-close view-end)
    (ok (not (wire:channel-open-p run-end)))
    (ok (not (wire:channel-open-p view-end)))))

(deftest sending-on-a-closed-socket-is-a-condition
  (with-channel-pair (run-end view-end)
    (wire:channel-close view-end)
    (ok (signals (setf *sink* (wire:channel-send view-end "late")) 'wire:wire-channel-closed)
        "the end that closed")
    (ok (eventually (lambda () (not (wire:channel-open-p run-end)))))
    (ok (signals (setf *sink* (wire:channel-send run-end "late")) 'wire:wire-channel-closed)
        "the end whose peer closed")
    (ok (eq (handler-case (wire:channel-send run-end "late")
              (wire:wire-channel-closed (condition) (wire:wire-error-channel condition)))
            run-end)
        "the condition names the channel")))

(deftest receive-waits-up-to-its-timeout
  (with-channel-pair (run-end view-end)
    (multiple-value-bind (value seconds)
        (seconds (lambda () (wire:channel-receive run-end :timeout 0.3)))
      (ok (null value))
      (ok (<= 0.25 seconds 3) "it waited about the timeout"))
    (let ((sender (bt:make-thread (lambda ()
                                    (sleep 0.2)
                                    (wire:channel-send view-end "woke"))
                                  :name "ws-test sender")))
      (multiple-value-bind (value seconds)
          (seconds (lambda () (wire:channel-receive run-end :timeout 5)))
        (ok (equal value "woke"))
        (ok (< seconds 3) "a message ends the wait"))
      (bt:join-thread sender))))

(deftest a-socket-is-safe-across-threads
  (with-channel-pair (run-end view-end)
    (let ((senders (loop for thread below 4
                         collect (let ((thread thread))
                                   (bt:make-thread
                                    (lambda ()
                                      (dotimes (i 25)
                                        (wire:channel-send view-end (format nil "~D:~D" thread i))))
                                    :name "ws-test sender")))))
      (mapc #'bt:join-thread senders)
      (let ((texts (loop repeat 100 collect (receive run-end))))
        (ok (every #'stringp texts) "all hundred arrived whole")
        (ok (= (length (remove-duplicates texts :test #'equal)) 100))
        (dotimes (thread 4)
          (ok (equal (remove-if-not (lambda (text) (char= (char text 0) (digit-char thread))) texts)
                     (loop for i below 25 collect (format nil "~D:~D" thread i)))
              (format nil "thread ~D's messages kept their order" thread)))))))

(deftest a-binary-message-ends-the-channel
  (with-channel-pair (run-end view-end)
    (ws:send (wws:ws-channel-connection run-end)
             (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3))
             :type :binary)
    (ok (eq (receive view-end) :eof) "not a wire message: the channel is over")
    (ok (not (wire:channel-open-p view-end)))
    (ok (eventually (lambda () (not (wire:channel-open-p run-end))))
        "the socket was closed, so the sender's end is over too")))

(deftest dialing-nothing-is-a-condition
  (ok (subtypep 'wws:wire-dial-error 'wire:wire-error))
  (let ((url "ws://127.0.0.1:1/ws"))
    (ok (signals (setf *sink* (wws:wire-dial url)) 'wws:wire-dial-error))
    (let ((condition (handler-case (wws:wire-dial url)
                       (wws:wire-dial-error (condition) condition))))
      (ok (eq (wire:wire-error-reason condition) :unreachable))
      (ok (equal (wws:wire-dial-error-url condition) url))
      (ok (typep (wws:wire-dial-error-cause condition) 'ws-protocol:ws-error)
          "the cause is the WebSocket library's condition")
      (ok (search "127.0.0.1:1" (princ-to-string condition)) "the report names the URL"))))

(deftest dialing-a-server-that-selects-no-subprotocol-is-a-condition
  (let* ((backend (client-backend))
         (http (serve-app (lambda (env) (ws:upgrade env :backend backend)))))
    (unwind-protect
         (ok (signals (setf *sink* (wws:wire-dial (url-of http))) 'wws:wire-dial-error))
      (server:stop http))))
