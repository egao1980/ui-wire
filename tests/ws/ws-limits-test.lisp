(in-package #:ui-wire/ws/tests)

;;; 0.10.0: what a peer may hold on to (ui-wire#8), a send that never waits for a peer (#7)
;;; and what a refused dial says (#10).

;;; ---- A connection the test plays ----

(defclass played-connection (ws-protocol:ws-connection)
  ((handlers :initform '() :accessor handlers)
   (sent :initform (make-box) :reader sent)
   (closes :initform (make-box) :reader closes)
   (gate :initform nil :accessor gate :documentation "True lets a send through."))
  (:documentation "A ws-protocol connection without a socket. A send waits for the gate."))

(defun played-connection (&key open)
  (let ((connection (make-instance 'played-connection :url "/ws" :ready-state :open)))
    (setf (gate connection) open)
    connection))

(defmethod ws-protocol:on-event ((connection played-connection) event handler)
  (push (cons event handler) (handlers connection)))

(defmethod ws-protocol:send-text ((connection played-connection) text &key)
  (eventually (lambda () (or (gate connection) (box-list (closes connection)))) :timeout 20)
  (unless (gate connection)
    (error 'ws-protocol:ws-connection-error :message "closed under a write"))
  (box-add (sent connection) text))

(defmethod ws-protocol:close-connection ((connection played-connection) &key code reason)
  (declare (ignore reason))
  (box-add (closes connection) code))

(defun arrive (connection text)
  "The peer says TEXT: the call of the connection's reader thread."
  (funcall (cdr (assoc :message (handlers connection))) text))

(defun arriving (connection texts)
  "A thread on which TEXTS arrive one by one, and the box of those taken."
  (let ((taken (make-box)))
    (values (bt:make-thread (lambda ()
                              (dolist (text texts)
                                (arrive connection text)
                                (box-add taken text)))
                            :name "ws-test reader")
            taken)))

;;; ---- What came in ----

(deftest a-full-inbox-holds-the-reader-back
  (let* ((connection (played-connection :open t))
         (channel (wws:make-ws-channel connection :max-inbox-size 1000))
         (texts (loop for char across "abcdefgh" collect (make-string 600 :initial-element char))))
    (multiple-value-bind (thread taken) (arriving connection texts)
      (sleep 0.3)
      (ok (= (length (box-list taken)) 2) "a third one waits")
      (ok (equal (loop repeat 8 collect (receive channel)) texts) "nothing is lost")
      (bt:join-thread thread))
    (wire:channel-close channel)))

(deftest a-close-frees-a-reader-that-waits
  (let* ((connection (played-connection :open t))
         (channel (wws:make-ws-channel connection :max-inbox-size 10)))
    (multiple-value-bind (thread taken) (arriving connection '("0123456789" "late"))
      (declare (ignore taken))
      (sleep 0.2)
      (ok (bt:thread-alive-p thread))
      (wire:channel-close channel)
      (ok (eventually (lambda () (not (bt:thread-alive-p thread)))))
      (ok (equal (receive channel) "0123456789"))
      (ok (eq (receive channel) :eof)))))

(deftest an-inbox-without-a-limit
  (let* ((connection (played-connection :open t))
         (channel (wws:make-ws-channel connection :max-inbox-size nil)))
    (loop repeat 3 do (arrive connection (make-string 2000000 :initial-element #\x)))
    (ok (= (length (receive channel)) 2000000))
    (wire:channel-close channel)))

;;; ---- What goes out ----

(deftest a-send-does-not-wait-for-the-peer
  (let* ((connection (played-connection))
         (channel (wws:make-ws-channel connection)))
    (multiple-value-bind (value seconds)
        (seconds (lambda () (dotimes (i 50 t) (wire:channel-send channel (format nil "~D" i)))))
      (ok value)
      (ok (< seconds 1)))
    (ok (null (box-list (sent connection))))
    (setf (gate connection) t)
    (wire:channel-close channel)
    (ok (eventually (lambda () (box-list (closes connection)))))
    (ok (equal (box-list (sent connection)) (loop for i below 50 collect (format nil "~D" i)))
        "all of it goes out in order, and then the close")
    (ok (equal (box-list (closes connection)) '(1000)))))

(deftest a-full-outbox-ends-the-channel
  (let* ((connection (played-connection))
         (channel (wws:make-ws-channel connection :max-outbox-size 1000)))
    (wire:channel-send channel (make-string 5000 :initial-element #\x))
    (ok (wire:channel-open-p channel) "one message goes in whatever its size")
    (let ((condition (handler-case (wire:channel-send channel "one more")
                       (wire:wire-channel-closed (condition) condition))))
      (ok (typep condition 'wire:wire-channel-closed))
      (ok (search "reads too slowly" (princ-to-string condition))))
    (ok (not (wire:channel-open-p channel)))
    (ok (eventually (lambda () (box-list (closes connection)))) "a stuck write is cut off")
    (ok (null (box-list (sent connection))))))

(deftest closing-does-not-wait-for-a-stuck-write
  (let* ((connection (played-connection))
         (channel (wws:make-ws-channel connection)))
    (wire:channel-send channel "stuck")
    (multiple-value-bind (value seconds) (seconds (lambda () (wire:channel-close channel)))
      (ok (null value))
      (ok (< seconds 1/2)))
    (ok (eventually (lambda () (box-list (closes connection))) :timeout 5))))

(deftest a-peer-that-stops-reading-does-not-stop-the-run
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box)
                                                 :max-outbox-size 2000000)
        (let ((ada (wire:make-wire-view :principal "Ada" :max-message-size nil))
              ;; Its reader takes one message and then nothing more off the socket.
              (stalled (wws:wire-dial (wws:wire-listener-url listener) :max-inbox-size 1)))
          (join run endpoint box listener ada)
          (wire:channel-send stalled (wire:encode-message '(:type :hello :versions (1))))
          (ok (eventually (lambda ()
                            (turn run (box-list box))
                            (= (length (ui:ui-views run)) 2)))
              "both are attached")
          (let ((slowest 0) (name nil))
            (dotimes (i 60)
              (setf name (make-string 300000 :initial-element (code-char (+ 97 (mod i 26)))))
              (setf slowest (max slowest
                                 (nth-value 1 (seconds (lambda ()
                                                         (ui:ui-send (list :rename name) run)
                                                         (turn run (box-list box)))))))
              (wire:wire-view-pump ada))
            (ok (< slowest 1) (format nil "the slowest turn took ~,3F s" slowest))
            (settle run endpoint box ada)
            (ok (equal (prop (wire:wire-view-tree ada) '("w" "name") :value) name)
                "the other view has followed all the way")
            (ok (eq (ui:ui-view-link run (wire:wire-view-id ada)) :connected))
            (ok (eq (ui:ui-view-link run (- 3 (wire:wire-view-id ada))) :away)
                "the one that does not read is away"))
          (wire:wire-view-close ada)
          (wire:channel-close stalled))))))

;;; ---- Before the hello ----

(defun status-line (port path)
  "The status line of a plain GET of PATH."
  (let ((socket (usocket:socket-connect "127.0.0.1" port)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (format stream "GET ~A HTTP/1.1~C~CHost: 127.0.0.1:~D~C~CConnection: close~C~C~C~C"
                   path #\Return #\Newline port #\Return #\Newline #\Return #\Newline
                   #\Return #\Newline)
           (force-output stream)
           (string-right-trim '(#\Return) (read-line stream)))
      (usocket:socket-close socket))))

(deftest a-peer-that-never-says-hello-is-closed
  (with-run (run endpoint)
    (wws:with-wire-listener (listener endpoint :hello-timeout 1/2)
      (let ((silent (wws:wire-dial (wws:wire-listener-url listener))))
        (multiple-value-bind (value seconds) (seconds (lambda () (receive silent)))
          (ok (eq value :eof))
          (ok (<= 0.3 seconds 3)))
        (ok (eventually (lambda ()
                          (hl:ui-step run)
                          (null (wire:wire-endpoint-connections endpoint))))
            "the endpoint keeps nothing of it")
        (wire:channel-close silent)))))

(deftest a-hello-in-time-has-no-deadline
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :hello-timeout 1/2 :on-accept (keeper box))
        (let ((view (wire:make-wire-view :principal "Ada"))
              (channel (wws:wire-dial (wws:wire-listener-url listener))))
          (wire:wire-view-connect view channel)
          ;; The run is busy for longer than the deadline: the peer has done its part.
          (sleep 1.2)
          (ok (wire:channel-open-p channel))
          (settle run endpoint box view)
          (ok (eq (wire:wire-view-link view) :connected))
          (sleep 1)
          (settle run endpoint box view)
          (ok (eq (wire:wire-view-link view) :connected) "a silent view stays")
          (wire:wire-view-close view))))))

(deftest a-listener-without-a-deadline
  (with-run (run endpoint)
    (wws:with-wire-listener (listener endpoint :hello-timeout nil)
      (let ((silent (wws:wire-dial (wws:wire-listener-url listener))))
        (ok (null (wire:channel-receive silent :timeout 1)))
        (wire:channel-close silent)))))

(deftest handshakes-without-a-hello-are-counted
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :max-handshakes 3 :on-accept (keeper box)
                                                 :app (constantly '(200 () ("the app"))))
        (let* ((url (wws:wire-listener-url listener))
               (channels (loop repeat 3 collect (wws:wire-dial url)))
               (refusal (handler-case (wws:wire-dial url)
                          (wws:wire-dial-error (condition) condition))))
          (ok (typep refusal 'wws:wire-dial-error))
          (ok (eql (wws:wire-dial-error-status refusal) 503))
          (ok (search "200" (status-line (wws:wire-listener-port listener) "/"))
              "the other pages are served")
          (ok (= (length (box-list box)) 3) "the endpoint never heard of the fourth")
          (testing "a hello makes room"
            (wire:channel-send (first channels) (wire:encode-message '(:type :hello :versions (1))))
            (let ((channel (eventually (lambda ()
                                         (handler-case (wws:wire-dial url)
                                           (wws:wire-dial-error () nil))))))
              (ok channel)
              (when channel (push channel channels))))
          (testing "and so does a peer that leaves"
            (wire:channel-close (second (reverse channels)))
            (ok (eventually (lambda ()
                              (handler-case (push (wws:wire-dial url) channels)
                                (wws:wire-dial-error () nil))))))
          (mapc #'wire:channel-close channels))))))

(deftest-parametrize a-listener-refuses-limits-that-are-none
    ((keys)
     :ids ("timeout" "handshakes" "inbox" "outbox")
     ('(:hello-timeout 0))
     ('(:max-handshakes 0))
     ('(:max-inbox-size -1))
     ('(:max-outbox-size "many")))
  (with-run (run endpoint)
    (ok (signals (setf *sink* (apply #'wws:make-wire-listener endpoint keys)) 'type-error))))

;;; ---- The size of a message ----

(deftest the-endpoints-limit-holds-before-a-message-is-whole
  (with-run (run conformance-endpoint)
    (let ((endpoint (wire:make-wire-endpoint run :max-message-size 1000))
          (box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (testing "a little over it: the answer is a message, as before"
          (let ((channel (wws:wire-dial (wws:wire-listener-url listener))))
            (wire:channel-send channel (make-string 2000 :initial-element #\x))
            (ok (stringp (eventually (lambda ()
                                       (turn run (box-list box))
                                       (wire:channel-receive channel)))))
            (wire:channel-close channel)))
        (testing "four octets a character is all a message can have"
          (let ((channel (wws:wire-dial (wws:wire-listener-url listener)))
                (accepted (length (box-list box))))
            (wire:channel-send channel (make-string 5000 :initial-element #\x))
            (ok (eq (receive channel) :eof))
            (ok (eventually (lambda ()
                              (let ((ours (nth (1- accepted) (box-list box))))
                                (wire:wire-pump ours)
                                (eq (wire:wire-connection-state ours) :closed)))))))))))

;;; ---- A listener that is mounted ----

(deftest a-mounted-listener-resumes
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (paper-listener endpoint :on-accept (keeper box))))
      (ok (wws:wire-listener-accepting-p listener) "from the start")
      (ok (eql (status-of (ask listener)) 101))
      (wws:stop-wire-listener listener)
      (ok (not (wws:wire-listener-accepting-p listener)))
      (ok (eql (status-of (ask listener)) 503))
      (ok (eq (wws:resume-wire-listener listener) listener))
      (ok (wws:wire-listener-accepting-p listener))
      (ok (eql (status-of (ask listener)) 101))
      (ok (not (wws:wire-listener-running-p listener)) "it has bound nothing"))))

(deftest a-failing-on-accept-leaves-no-connection
  (with-run (run endpoint)
    (let ((listener (paper-listener endpoint :on-accept (lambda (connection)
                                                          (declare (ignore connection))
                                                          (error 'stuck)))))
      (ok (signals (ask listener) 'stuck))
      (ok (null (wire:wire-endpoint-connections endpoint))))))

;;; ---- Dialing ----

(deftest-parametrize a-wildcard-listener-has-a-url-to-dial
    ((host url)
     :ids ("ipv4" "ipv6" "name")
     ("0.0.0.0" "ws://127.0.0.1:7001/ws")
     ("::" "ws://[::1]:7001/ws")
     ("localhost" "ws://localhost:7001/ws"))
  (with-run (run endpoint)
    (ok (equal (wws:wire-listener-url (wws:make-wire-listener (guard run) :host host :port 7001))
               url))))

(deftest dialing-no-url-is-a-type-error
  (ok (eql (handler-case (wws:wire-dial nil) (type-error (e) (type-error-datum e))) nil))
  (ok (signals (setf *sink* (wws:wire-dial nil)) 'type-error)))

(deftest a-refused-dial-says-why
  (with-run (run endpoint)
    (wws:with-wire-listener (listener endpoint)
      (let* ((url (wws:wire-listener-url listener))
             (refusal (handler-case
                          (wws:wire-dial url :headers '(("origin" . "http://evil.example")))
                        (wws:wire-dial-error (condition) condition)))
             (report (princ-to-string refusal)))
        (ok (eql (wws:wire-dial-error-status refusal) 403))
        (ok (search "origin-not-allowed" (wws:wire-dial-error-answer refusal)))
        (ok (search url report))
        (ok (search "403: origin-not-allowed" report))
        (ok (typep (wws:wire-dial-error-cause refusal) 'ws-protocol:ws-handshake-error))))))

(deftest a-dial-that-reaches-nobody-has-no-status
  (let ((condition (handler-case (wws:wire-dial "ws://127.0.0.1:1/ws")
                     (wws:wire-dial-error (condition) condition))))
    (ok (null (wws:wire-dial-error-status condition)))
    (ok (null (wws:wire-dial-error-answer condition)))))

(deftest-parametrize what-a-server-answers-is-shown-as-plain-text
    ((body answer)
     :ids ("lines" "escapes" "directions" "long" "blank")
     ((format nil "no~C~Cadmittance" #\Return #\Newline) "no admittance")
     ((format nil "~C[31mred~C[0m" (code-char 27) (code-char 27)) "[31mred [0m")
     ((format nil "a~Cb" (code-char #x202E)) "a b")
     ((make-string 5000 :initial-element #\x)
      (concatenate 'string (make-string 200 :initial-element #\x) "..."))
     ("   " nil))
  (let ((http (serve-app (lambda (env)
                           (declare (ignore env))
                           (list 403 '(:content-type "text/plain; charset=utf-8") (list body))))))
    (unwind-protect
         (ok (equal (handler-case (wws:wire-dial (url-of http))
                      (wws:wire-dial-error (condition) (wws:wire-dial-error-answer condition)))
                    answer))
      (server:stop http))))
