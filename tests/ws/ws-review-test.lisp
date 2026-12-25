(in-package #:ui-wire/ws/tests)

;;; What the independent review of the listener found: the hosts it is known by (ui-wire#6,
;;; DNS rebinding), a stop that fails half way, arguments that could never match, and answers
;;; that nothing pinned.

;;; ---- Stand-ins, on the public protocols ----

(defclass paper-backend (ws-protocol:ws-backend) ()
  (:documentation "Accepts every upgrade with a 101 and has no socket."))

(defclass paper-connection (ws-protocol:ws-connection) ())

(defmethod ws-protocol:accept ((backend paper-backend) env &key &allow-other-keys)
  (make-instance 'paper-connection :url (getf env :path-info) :ready-state :connecting))

(defmethod ws-protocol:accept-response ((connection paper-connection))
  '(101 () ()))

(defmethod ws-protocol:on-event ((connection paper-connection) event handler)
  (declare (ignore event handler)))

(defmethod ws-protocol:close-connection ((connection paper-connection) &key code reason)
  (declare (ignore code reason))
  (setf (ws-protocol:ready-state connection) :closed))

(define-condition stuck (error) ()
  (:documentation "What a stand-in signals when it is told to fail."))

(defclass stubborn-backend (ws-backend-websocket-driver:websocket-driver-backend)
  ((failures :initform 1 :accessor failures))
  (:documentation "Real sockets; the first FAILURES closes at the run end signal STUCK."))

(defclass stubborn-connection (ws-backend-websocket-driver:websocket-driver-connection)
  ((backend :initarg :backend :reader stubborn-connection-backend)))

(defmethod ws-protocol:accept :around ((backend stubborn-backend) env &key &allow-other-keys)
  (change-class (call-next-method) 'stubborn-connection :backend backend))

(defmethod ws-protocol:close-connection :around ((connection stubborn-connection) &key code reason)
  (declare (ignore code reason))
  (let ((backend (stubborn-connection-backend connection)))
    (cond ((plusp (failures backend))
           (decf (failures backend))
           (error 'stuck))
          (t (call-next-method)))))

(defclass balky-http-backend (server:http-server-backend)
  ((inner :initform (http-server-backend-hunchentoot:make-hunchentoot-backend) :reader inner)
   (start-failures :initarg :start-failures :initform 0 :accessor start-failures)
   (stop-failures :initarg :stop-failures :initform 0 :accessor stop-failures))
  (:documentation "The stack's HTTP server, whose first starts and stops fail."))

(defclass balky-server (server:http-server)
  ((inner :initarg :inner :reader inner)
   (backend :initarg :backend :reader balky-server-backend)))

(defmethod server:backend-make-server ((backend balky-http-backend) &rest arguments
                                       &key &allow-other-keys)
  (make-instance 'balky-server :backend backend
                               :inner (apply #'server:backend-make-server (inner backend)
                                             arguments)))

(defmethod server:start ((server balky-server) &rest arguments &key &allow-other-keys)
  (let ((backend (balky-server-backend server)))
    (when (plusp (start-failures backend))
      (decf (start-failures backend))
      (error 'server:http-server-bind-error :message "port in use")))
  (apply #'server:start (inner server) arguments)
  server)

(defmethod server:stop ((server balky-server) &rest arguments &key &allow-other-keys)
  (let ((backend (balky-server-backend server)))
    (when (plusp (stop-failures backend))
      (decf (stop-failures backend))
      (error 'stuck)))
  (apply #'server:stop (inner server) arguments))

(defmethod server:running-p ((server balky-server))
  (server:running-p (inner server)))

(defmethod server:server-port ((server balky-server))
  (server:server-port (inner server)))

;;; ---- Helpers ----

(defun guard (run)
  "An endpoint of RUN that authenticates, so that its listener may be anywhere."
  (wire:make-wire-endpoint run :authenticate (lambda (hello) (declare (ignore hello)) t)))

(defun paper-listener (endpoint &rest keys)
  "A listener whose app answers 101 to what it lets through, without a socket."
  (apply #'wws:make-wire-listener endpoint
         (append keys (list :backend (make-instance 'paper-backend)
                            :on-accept (keeper (make-box))))))

(defun ask (listener &key (host "127.0.0.1:4321") origin protocol (path "/ws")
                       (headers *upgrade-headers*))
  "The response of LISTENER's app to a handshake. NIL for a header leaves it out."
  (funcall (wws:wire-listener-app listener)
           (request-env path :headers (list* (cons "host" host) (cons "origin" origin)
                                             (cons "sec-websocket-protocol" protocol)
                                             headers))))

;;; ---- A. The hosts a listener is known by ----

(deftest-parametrize a-listener-knows-its-hosts
    ((keys hosts)
     :ids ("loopback" "another-loopback" "a-name" "wildcard" "wildcard-ipv6" "given" "any")
     ('() '("127.0.0.1" "localhost" "::1"))
     ('(:host "127.0.0.5") '("127.0.0.1" "localhost" "::1" "127.0.0.5"))
     ('(:host "shell.example") '("shell.example"))
     ('(:host "0.0.0.0") '())
     ('(:host "::") '())
     ('(:host "0.0.0.0" :hosts ("shell.example")) '("shell.example"))
     ('(:hosts :any) :any))
  (with-run (run endpoint)
    (let ((known (wws:wire-listener-hosts (apply #'wws:make-wire-listener (guard run) keys))))
      (if (listp hosts)
          (ok (and (listp known) (null (set-exclusive-or known hosts :test #'string-equal))))
          (ok (eq known hosts))))))

(deftest-parametrize only-a-known-host-opens-the-wire
    ((keys host origin status)
     :ids ("rebound" "rebound-no-origin" "rebound-listed-origin" "rebound-any-origin"
           "ipv4" "name-in-capitals" "ipv6" "trailing-dot" "no-port" "tls-in-front"
           "another-port" "empty-host" "no-host" "no-host-no-origin" "two-hosts" "port-is-no-number"
           "given-name" "given-name-is-the-whole-list" "unlisted-name"
           "wildcard-knows-none" "any-host" "any-host-foreign-origin")
     ('() "evil.example:4321" "http://evil.example:4321" 403)
     ('() "evil.example:4321" nil 403)
     ('(:origins ("http://evil.example")) "evil.example" "http://evil.example" 403)
     ('(:origins :any) "evil.example" "http://evil.example" 403)
     ('() "127.0.0.1:4321" "http://127.0.0.1:4321" 101)
     ('() "LOCALHOST:4321" "HTTP://localhost:4321" 101)
     ('() "[::1]:4321" "http://[::1]:4321" 101)
     ('() "localhost.:4321" "http://localhost.:4321" 101)
     ('() "localhost" "http://localhost" 101)
     ('() "localhost" "https://localhost" 101)
     ('() "127.0.0.1:4321" "http://127.0.0.1:9999" 403)
     ('() "" "http://" 403)
     ('() nil "http://127.0.0.1:4321" 403)
     ('() nil nil 101)
     ('() "127.0.0.1:4321,evil.example" "http://127.0.0.1:4321,evil.example" 403)
     ('() "127.0.0.1:evil" nil 403)
     ('(:hosts ("shell.example")) "Shell.Example" "https://shell.example" 101)
     ('(:hosts ("shell.example")) "127.0.0.1:4321" nil 403)
     ('(:hosts ("shell.example")) "evil.example" "https://evil.example" 403)
     ('(:host "0.0.0.0") "0.0.0.0:4321" "http://0.0.0.0:4321" 403)
     ('(:hosts :any) "proxy.example" "https://proxy.example" 101)
     ('(:hosts :any) "proxy.example" "https://evil.example" 403))
  (with-run (run endpoint)
    (let ((listener (apply #'paper-listener (guard run) keys)))
      (ok (eql (status-of (ask listener :host host :origin origin)) status)))))

(deftest an-unknown-host-is-refused-by-name-on-the-wire-path-only
  (with-run (run endpoint)
    (let ((listener (paper-listener endpoint :app (lambda (env)
                                                    (declare (ignore env))
                                                    '(200 () ("the shell"))))))
      (ok (search "host-not-known" (first (third (ask listener :host "evil.example")))))
      (ok (search "origin-not-allowed"
                  (first (third (ask listener :origin "http://evil.example")))))
      (ok (eql (status-of (ask listener :host "evil.example" :headers '())) 403)
          "a plain request too")
      (ok (eql (status-of (ask listener :headers '())) 426))
      (ok (eql (status-of (ask listener :host "evil.example" :path "/")) 200)
          "the app looks at Host itself"))))

(deftest an-unknown-host-is-refused-over-a-socket
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :hosts '("localhost") :on-accept (keeper box))
        (ok (signals (setf *sink* (dial-raw listener)) 'ws-protocol:ws-connection-error)
            "127.0.0.1 is not in the list")
        (ok (null (box-list box)))
        (let ((channel (wws:wire-dial (format nil "ws://localhost:~D/ws"
                                              (wws:wire-listener-port listener)))))
          (ok (eventually (lambda () (box-list box))))
          (wire:channel-close channel))))))

(deftest-parametrize the-hosts-decide-whether-a-listener-is-open
    ((keys open)
     :ids ("mounted-under-a-name" "one-name-of-two" "any-host" "bound-off-loopback"
           "wildcard" "loopback-names" "default")
     ('(:hosts ("shell.example")) '("shell.example"))
     ('(:hosts ("localhost" "shell.example")) '("shell.example"))
     ('(:hosts :any) :any)
     ('(:host "192.168.1.20" :hosts ("localhost")) '("192.168.1.20"))
     ('(:host "0.0.0.0") '("0.0.0.0"))
     ('(:hosts ("LOCALHOST" "127.0.0.9" "::1")) nil)
     ('() nil))
  (with-run (run endpoint)
    (ok (equal (handler-case (progn (wws:wire-listener-app
                                     (apply #'wws:make-wire-listener endpoint keys))
                                    nil)
                 (wws:wire-listener-open (condition) (wws:wire-listener-open-hosts condition)))
               open)
        "no app without the condition")
    (ok (typep (handler-bind ((wws:wire-listener-open #'continue))
                 (apply #'wws:make-wire-listener endpoint keys))
               'wws:wire-listener)
        "CONTINUE makes it anyway")
    (ok (typep (apply #'wws:make-wire-listener (guard run) keys) 'wws:wire-listener)
        "an endpoint that authenticates may be known by any name")))

;;; ---- B. A stop that fails half way ----

(deftest a-channel-that-fails-to-close-does-not-keep-the-others-open
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (wws:start-wire-listener
                      (wws:make-wire-listener endpoint
                                              :backend (change-class (client-backend)
                                                                     'stubborn-backend)
                                              :on-accept (keeper box))))
           (url (wws:wire-listener-url listener))
           (views (list (wws:wire-dial url) (wws:wire-dial url) (wws:wire-dial url))))
      (unwind-protect
           (progn
             (ok (eventually (lambda () (= (length (box-list box)) 3))))
             (ok (signals (wws:stop-wire-listener listener) 'stuck) "the failure is told")
             (ok (not (wws:wire-listener-running-p listener)))
             (ok (= (count :eof (mapcar (lambda (view)
                                          (wire:channel-receive view :timeout 2))
                                        views))
                    2)
                 "the two others are closed"))
        (mapc #'wire:channel-close views)
        (wws:stop-wire-listener listener)))))

(deftest a-server-that-fails-to-stop-is-not-forgotten
  (with-run (run endpoint)
    (let* ((server:*http-server-backend* (make-instance 'balky-http-backend :stop-failures 1))
           (box (make-box))
           (listener (wws:start-wire-listener
                      (wws:make-wire-listener endpoint :on-accept (keeper box))))
           (url (wws:wire-listener-url listener))
           (view (wws:wire-dial url)))
      (unwind-protect
           (progn
             (ok (signals (wws:stop-wire-listener listener) 'stuck))
             (ok (wws:wire-listener-running-p listener) "it still listens, and says so")
             (ok (eq (receive view) :eof) "what it accepted is closed all the same")
             (ok (signals (setf *sink* (wws:wire-dial url)) 'wws:wire-dial-error)
                 "and it accepts no more")
             (wws:start-wire-listener listener)
             (ok (equal (wws:wire-listener-url listener) url) "a start keeps the server")
             (let ((again (wws:wire-dial url)))
               (ok (wire:channel-open-p again) "and accepts again")
               (wire:channel-close again)))
        (wws:stop-wire-listener listener))
      (ok (not (wws:wire-listener-running-p listener)) "the second stop reached the server")
      (ok (signals (setf *sink* (wws:wire-dial url)) 'wws:wire-dial-error)))))

;;; ---- C. Arguments that could never match ----

(deftest-parametrize a-listener-refuses-arguments-that-cannot-match
    ((keys)
     :ids ("origin-with-slash" "origin-with-path" "origin-with-query" "origin-without-scheme"
           "origin-without-host" "origin-bad-port" "origin-null" "origin-a-symbol"
           "origins-a-string" "path-without-slash" "path-empty" "host-with-port"
           "host-in-brackets" "host-with-dot" "host-empty" "hosts-a-string")
     ('(:origins ("https://shell.example/")))
     ('(:origins ("https://good.example" "https://shell.example/app")))
     ('(:origins ("https://shell.example?x")))
     ('(:origins ("shell.example")))
     ('(:origins ("https://")))
     ('(:origins ("https://shell.example:http")))
     ('(:origins ("null")))
     ('(:origins (:shell)))
     ('(:origins "https://shell.example"))
     ('(:path "ws"))
     ('(:path ""))
     ('(:hosts ("shell.example:443")))
     ('(:hosts ("[::1]")))
     ('(:hosts ("shell.example.")))
     ('(:hosts ("")))
     ('(:hosts "shell.example")))
  (with-run (run endpoint)
    (ok (signals (setf *sink* (apply #'wws:make-wire-listener (guard run) keys)) 'type-error))))

(deftest-parametrize a-listener-takes-origins
    ((origins) :ids ("none" "any" "plain" "port" "ipv6" "another-scheme")
     ('()) (:any) ('("https://shell.example")) ('("http://shell.example:8080"))
     ('("http://[::1]:8080")) ('("chrome-extension://abcdefgh")))
  (with-run (run endpoint)
    (ok (typep (wws:make-wire-listener endpoint :origins origins) 'wws:wire-listener))))

(deftest a-wrong-path-can-be-corrected
  (with-run (run endpoint)
    (let ((listener (handler-bind ((type-error (lambda (condition)
                                                 (declare (ignore condition))
                                                 (store-value "/wire"))))
                      (wws:make-wire-listener endpoint :path "wire"))))
      (ok (search "/wire" (wws:wire-listener-url listener))))))

;;; ---- D. An upgrade that connects nobody ----

(deftest an-upgrade-that-did-not-connect-answers-for-itself
  ;; WS:UPGRADE of ws-protocol 0.9.0 always calls ON-CONNECT, whatever the backend, so a
  ;; version that does not is played by a stand-in for that public function.
  (with-run (run endpoint)
    (let ((listener (paper-listener endpoint))
          (upgrade #'ws:upgrade))
      (unwind-protect
           (progn
             (setf (fdefinition 'ws:upgrade)
                   (lambda (env &key &allow-other-keys)
                     (declare (ignore env))
                     '(400 () ("not today"))))
             (ok (equal (ask listener) '(400 () ("not today")))))
        (setf (fdefinition 'ws:upgrade) upgrade))
      (ok (null (wire:wire-endpoint-connections endpoint))))))

;;; ---- E. The contract as built ----

(deftest on-accept-runs-before-the-handshake-is-answered
  (with-run (run endpoint)
    (let ((entered (make-box))
          (gate (make-box))
          (dialed (make-box)))
      (wws:with-wire-listener (listener endpoint
                                        :on-accept (lambda (connection)
                                                     (box-add entered connection)
                                                     (eventually (lambda () (box-list gate)))))
        (let* ((url (wws:wire-listener-url listener))
               (thread (bt:make-thread (lambda () (box-add dialed (wws:wire-dial url)))
                                       :name "ui-wire/ws/tests dial")))
          (ok (eventually (lambda () (box-list entered))))
          (sleep 0.2)
          (ok (null (box-list dialed)) "no answer while ON-ACCEPT runs")
          (box-add gate t)
          (bt:join-thread thread)
          (ok (wire:channel-open-p (first (box-list dialed))))
          (wire:channel-close (first (box-list dialed))))))))

(deftest a-failing-on-accept-refuses-that-socket-only
  (with-run (run endpoint)
    (let ((box (make-box))
          (fail t))
      (wws:with-wire-listener (listener endpoint
                                        :on-accept (lambda (connection)
                                                     (when (shiftf fail nil) (error 'stuck))
                                                     (box-add box connection)))
        (let ((url (wws:wire-listener-url listener)))
          (ok (search "500" (handler-case (progn (wws:wire-dial url) "a wire")
                              (wws:wire-dial-error (condition)
                                (princ-to-string (wws:wire-dial-error-cause condition))))))
          (let ((channel (wws:wire-dial url)))
            (ok (eventually (lambda () (box-list box))) "the next one is accepted")
            (wire:channel-close channel)))))))

(deftest a-failing-on-accept-closes-its-channel
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (paper-listener endpoint :on-accept (lambda (connection)
                                                           (box-add box connection)
                                                           (error 'stuck)))))
      (ok (signals (ask listener) 'stuck) "the server the app is mounted in answers 500")
      (let ((connection (first (box-list box))))
        (wire:wire-pump connection)
        (ok (eq (wire:wire-connection-state connection) :closed))))))

(deftest a-stopped-listener-answers-503-where-it-is-mounted
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (paper-listener endpoint :on-accept (keeper box))))
      (ok (eql (status-of (ask listener)) 101))
      (wws:stop-wire-listener listener)
      (ok (eql (status-of (ask listener)) 503))
      (ok (eql (length (box-list box)) 1) "nothing more reached the endpoint")
      (ok (eql (status-of (ask listener :origin "http://evil.example")) 403)
          "a refusal stays a refusal"))))

;;; ---- F. Answers nothing pinned ----

(deftest-parametrize an-origin-that-is-not-one-is-refused
    ((origin)
     :ids ("null" "own-then-foreign" "foreign-then-own" "empty" "host-only")
     ("null")
     ("http://127.0.0.1:4321,http://evil.example")
     ("http://evil.example, http://127.0.0.1:4321")
     ("")
     ("127.0.0.1:4321"))
  (with-run (run endpoint)
    (ok (eql (status-of (ask (paper-listener endpoint :origins '("http://evil.example"))
                             :origin origin))
             403))))

(deftest header-names-and-values-compare-without-case
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (flet ((dial (name value)
                 (ws:connect (wws:wire-listener-url listener)
                             :backend (client-backend)
                             :protocols (list wws:+wire-subprotocol+)
                             :headers (list (cons name value)))))
          (ok (signals (setf *sink* (dial "ORIGIN" "http://evil.example"))
                       'ws-protocol:ws-connection-error))
          (ok (null (box-list box)))
          (let ((connection (dial "oRiGiN" (string-upcase (own-origin listener)))))
            (ok (eventually (lambda () (box-list box))))
            (ws:close connection)))))
    (ok (eql (status-of (ask (paper-listener endpoint)
                             :headers '(("upgrade" . "WebSocket")
                                        ("connection" . "keep-alive, UPGRADE")
                                        ("sec-websocket-key" . "dGhlIHNhbXBsZSBub25jZQ==")
                                        ("sec-websocket-version" . "13"))))
             101))))

(deftest a-client-of-another-subprotocol-gets-no-wire
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (ok (signals (setf *sink* (dial-raw listener :protocols '("chat")))
                     'ws-protocol:ws-connection-error))
        (sleep 0.1)
        (ok (null (box-list box)) "nothing reached the endpoint")
        (ok (null (wire:wire-endpoint-connections endpoint)))))
    (let ((listener (paper-listener endpoint)))
      (ok (eql (status-of (ask listener :protocol "chat, superchat")) 400))
      (ok (eql (status-of (ask listener :protocol "UI-WIRE.1")) 400) "names have a case")
      (ok (eql (status-of (ask listener :protocol "chat, ui-wire.1")) 101))
      (ok (eql (status-of (ask listener)) 101) "none offered"))))

(deftest a-stopped-listener-starts-again
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (wws:make-wire-listener endpoint :on-accept (keeper box))))
      (unwind-protect
           (progn
             (wws:start-wire-listener listener)
             (wws:stop-wire-listener listener)
             (wws:start-wire-listener listener)
             (ok (wws:wire-listener-running-p listener))
             (let ((channel (wws:wire-dial (wws:wire-listener-url listener))))
               (ok (wire:channel-open-p channel) "the URL is the new server's")
               (ok (eventually (lambda () (box-list box))))
               (wire:channel-close channel)))
        (wws:stop-wire-listener listener)))))

(deftest a-listener-that-cannot-bind-stays-stopped
  (with-run (run endpoint)
    (testing "an address this machine does not have (192.0.2.0/24 is for documentation)"
      (let ((listener (wws:make-wire-listener (guard run) :host "192.0.2.1")))
        (ok (signals (wws:start-wire-listener listener) 'server:http-server-bind-error))
        (ok (not (wws:wire-listener-running-p listener)))))
    (testing "it starts once the port is free"
      (let* ((server:*http-server-backend* (make-instance 'balky-http-backend :start-failures 1))
             (listener (paper-listener endpoint)))
        (unwind-protect
             (progn
               (wws:stop-wire-listener listener)
               (ok (signals (wws:start-wire-listener listener) 'server:http-server-bind-error))
               (ok (not (wws:wire-listener-running-p listener)))
               (ok (eql (status-of (ask listener)) 503) "it was stopped and still is")
               (wws:start-wire-listener listener)
               (ok (wws:wire-listener-running-p listener))
               (ok (eql (status-of (ask listener)) 101)))
          (wws:stop-wire-listener listener))))))

(deftest a-port-in-use-is-a-bind-error
  (if (uiop:os-windows-p)
      (skip "http-server-backend-hunchentoot binds a port in use on Windows")
      (with-run (run endpoint)
        (wws:with-wire-listener (one endpoint)
          (let ((two (wws:make-wire-listener endpoint :port (wws:wire-listener-port one))))
            (ok (signals (wws:start-wire-listener two) 'server:http-server-bind-error))
            (ok (not (wws:wire-listener-running-p two)))
            (wws:stop-wire-listener one)
            (ok (wws:wire-listener-running-p (wws:start-wire-listener two)))
            (wws:stop-wire-listener two))))))
