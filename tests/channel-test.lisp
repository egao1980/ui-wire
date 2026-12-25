(in-package #:ui-wire/tests)

;;; The channel seam: whole messages as strings, in order.

(deftest a-memory-pair-carries-messages-in-order-both-ways
  (multiple-value-bind (a b) (wire:make-memory-channel-pair)
    (ok (typep a 'wire:wire-channel))
    (ok (typep b 'wire:wire-channel))
    (ok (wire:channel-open-p a))
    (ok (wire:channel-open-p b))
    (wire:channel-send a "one")
    (wire:channel-send a "two")
    (wire:channel-send b "back")
    (ok (equal (wire:channel-receive b) "one"))
    (ok (equal (wire:channel-receive b) "two"))
    (ok (null (wire:channel-receive b)) "nothing waits: NIL")
    (ok (equal (wire:channel-receive a) "back"))
    (ok (null (wire:channel-receive a)) "an end does not read what it sent")))

(deftest a-closed-channel-reads-eof-after-what-was-sent
  (multiple-value-bind (a b) (wire:make-memory-channel-pair)
    (wire:channel-send a "last")
    (wire:channel-close a)
    (ok (not (wire:channel-open-p a)))
    (ok (not (wire:channel-open-p b)) "closed for both ends")
    (ok (equal (wire:channel-receive b) "last") "what was sent before the close is still read")
    (ok (eq (wire:channel-receive b) :eof))
    (ok (eq (wire:channel-receive b) :eof) "and again")
    (ok (eq (wire:channel-receive a) :eof))
    (wire:channel-close a)
    (wire:channel-close b)
    (ok (not (wire:channel-open-p a)) "closing again is harmless")))

(deftest sending-on-a-closed-channel-is-a-condition
  (multiple-value-bind (a b) (wire:make-memory-channel-pair)
    (wire:channel-close b)
    (ok (signals (setf *sink* (wire:channel-send b "x")) 'wire:wire-channel-closed))
    (ok (signals (setf *sink* (wire:channel-send a "x")) 'wire:wire-channel-closed)
        "the peer's end too")
    (handler-case (progn (setf *sink* (wire:channel-send a "x")) (fail "no error"))
      (wire:wire-channel-closed (e)
        (ok (eq (wire:wire-error-channel e) a))
        (ok (typep e 'wire:wire-error))))))

(deftest receive-waits-up-to-its-timeout
  (multiple-value-bind (a b) (wire:make-memory-channel-pair)
    (declare (ignorable a))
    (let ((start (get-internal-real-time)))
      (ok (null (wire:channel-receive b :timeout 0.2)))
      (ok (>= (/ (- (get-internal-real-time) start) internal-time-units-per-second) 0.15)
          "it waited"))
    (testing "a message sent by another thread ends the wait"
      (let ((sender (bt:make-thread (lambda () (sleep 0.05) (wire:channel-send a "late"))
                                    :name "ui-wire test sender")))
        (ok (equal (wire:channel-receive b :timeout 10) "late"))
        (bt:join-thread sender)))
    (testing "so does a close"
      (let ((closer (bt:make-thread (lambda () (sleep 0.05) (wire:channel-close a))
                                    :name "ui-wire test closer")))
        (ok (eq (wire:channel-receive b :timeout 10) :eof))
        (bt:join-thread closer)))))

(deftest a-memory-pair-is-safe-across-threads
  (multiple-value-bind (a b) (wire:make-memory-channel-pair)
    (let ((senders (loop for n below 4
                         collect (let ((n n))
                                   (bt:make-thread
                                    (lambda ()
                                      (dotimes (i 50) (wire:channel-send a (format nil "~D-~D" n i))))
                                    :name "ui-wire test sender")))))
      (mapc #'bt:join-thread senders)
      (let ((got (loop for text = (wire:channel-receive b) while text collect text)))
        (ok (= (length got) 200) "nothing lost, nothing twice")
        (ok (= (length (remove-duplicates got :test #'equal)) 200))
        (ok (every (lambda (n)
                     (let ((mine (remove-if-not (lambda (text)
                                                  (eql (char text 0) (digit-char n)))
                                                got)))
                       (equal mine (loop for i below 50 collect (format nil "~D-~D" n i)))))
                   '(0 1 2 3))
            "each sender's messages keep their order")))))

(deftest a-stream-channel-is-json-lines
  (let* ((out (make-string-output-stream))
         (in (make-string-input-stream
              (format nil "{\"type\":\"ping\"}~%~%{\"type\":\"bye\"}~%")))
         (channel (wire:make-stream-channel in out)))
    (ok (typep channel 'wire:wire-channel))
    (ok (wire:channel-open-p channel))
    (wire:channel-send channel "{\"a\":1}")
    (wire:channel-send channel "{\"b\":2}")
    (ok (equal (get-output-stream-string out) (format nil "{\"a\":1}~%{\"b\":2}~%"))
        "one document per line")
    (ok (equal (wire:channel-receive channel) "{\"type\":\"ping\"}"))
    (ok (equal (wire:channel-receive channel) "{\"type\":\"bye\"}") "an empty line is no message")
    (ok (eq (wire:channel-receive channel) :eof) "the end of the stream is the end of the channel")
    (wire:channel-close channel)
    (ok (not (wire:channel-open-p channel)))
    (ok (signals (setf *sink* (wire:channel-send channel "z")) 'wire:wire-channel-closed))))

(deftest messages-travel-a-stream-channel-whole
  (let* ((out (make-string-output-stream))
         (writer (wire:make-stream-channel (make-string-input-stream "") out))
         (message '(:type :events :events ((:id 1 :commit 1 :handle 2 :event :change
                                            :payload ("two
lines"))))))
    (wire:channel-send writer (wire:encode-message message))
    (let ((reader (wire:make-stream-channel
                   (make-string-input-stream (get-output-stream-string out))
                   (make-string-output-stream))))
      (ok (equal (wire:decode-message (wire:channel-receive reader)) message)
          "a newline inside a string is escaped by JSON, so a line is a message")
      (ok (eq (wire:channel-receive reader) :eof)))))
