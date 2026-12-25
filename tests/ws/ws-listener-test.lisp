(in-package #:ui-wire/ws/tests)

;;; The listener: a server for an endpoint, what its app answers, who may dial.

(defun dial-raw (listener &key origin (protocols (list wws:+wire-subprotocol+)) (path "/ws"))
  "A ws-protocol connection to LISTENER's port, with an Origin header when ORIGIN."
  (ws:connect (format nil "ws://127.0.0.1:~D~A" (wws:wire-listener-port listener) path)
              :backend (client-backend)
              :protocols protocols
              :headers (when origin (list (cons "origin" origin)))))

(defun own-origin (listener)
  (format nil "http://127.0.0.1:~D" (wws:wire-listener-port listener)))

(deftest a-listener-binds-a-free-port-and-names-its-url
  (with-run (run endpoint)
    (let ((listener (wws:make-wire-listener endpoint :on-accept (keeper (make-box)))))
      (ok (typep listener 'wws:wire-listener))
      (ok (eq (wws:wire-listener-endpoint listener) endpoint))
      (ok (not (wws:wire-listener-running-p listener)) "made stopped")
      (unwind-protect
           (progn
             (ok (eq (wws:start-wire-listener listener) listener))
             (ok (wws:wire-listener-running-p listener))
             (let ((port (wws:wire-listener-port listener)))
               (ok (and (integerp port) (< 0 port 65536)) "the real port, not 0")
               (ok (equal (wws:wire-listener-url listener)
                          (format nil "ws://127.0.0.1:~D/ws" port)))
               (ok (eq (wws:start-wire-listener listener) listener) "started twice")
               (ok (eql (wws:wire-listener-port listener) port) "is the same server")))
        (wws:stop-wire-listener listener))
      (ok (not (wws:wire-listener-running-p listener)))
      (wws:stop-wire-listener listener)
      (ok (not (wws:wire-listener-running-p listener)) "stopped twice"))))

(deftest a-listener-takes-its-path
  (with-run (run endpoint)
    (wws:with-wire-listener (listener endpoint :path "/wire" :on-accept (keeper (make-box)))
      (ok (equal (wws:wire-listener-url listener)
                 (format nil "ws://127.0.0.1:~D/wire" (wws:wire-listener-port listener))))
      (let ((channel (wws:wire-dial (wws:wire-listener-url listener))))
        (ok (wire:channel-open-p channel))
        (wire:channel-close channel))
      (ok (signals (setf *sink* (wws:wire-dial
                                 (format nil "ws://127.0.0.1:~D/ws"
                                         (wws:wire-listener-port listener))))
                   'wws:wire-dial-error)
          "the default path is no longer the wire"))))

(deftest serving-a-run-with-a-loop-is-the-default
  (with-run (run endpoint)
    (ok (eq (wws:wire-listener-on-accept (wws:make-wire-listener endpoint))
            #'wire:wire-serve))))

(deftest an-accepted-socket-is-a-connection-of-the-endpoint
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (let ((channel (wws:wire-dial (wws:wire-listener-url listener))))
          (let ((connection (eventually (lambda () (first (box-list box))))))
            (ok (typep connection 'wire:wire-connection))
            (ok (eq (wire:wire-connection-state connection) :handshake))
            (ok (equal (wire:wire-endpoint-connections endpoint) (list connection))))
          (wire:channel-close channel))))))

(deftest a-client-that-offers-no-subprotocol-is-accepted
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (let ((connection (dial-raw listener :protocols nil)))
          (ok (null (ws:connection-protocol connection)))
          (ok (eventually (lambda () (first (box-list box)))))
          (ws:close connection))
        (let ((connection (dial-raw listener :protocols '("chat" "ui-wire.1"))))
          (ok (equal (ws:connection-protocol connection) "ui-wire.1") "offered among others")
          (ws:close connection))))))

(deftest stopping-closes-what-was-accepted
  (with-run (run endpoint)
    (let ((box (make-box))
          (view (wire:make-wire-view :principal "Ada")))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (let ((url (wws:wire-listener-url listener)))
          (join run endpoint box listener view)
          (ok (eq (wire:wire-view-link view) :connected))
          (wws:stop-wire-listener listener)
          (ok (eventually (lambda ()
                            (wire:wire-view-pump view)
                            (eq (wire:wire-view-link view) :away)))
              "the view's socket was closed: it is away")
          (ok (signals (setf *sink* (wws:wire-dial url)) 'wws:wire-dial-error)
              "nothing listens any more"))))))

(deftest the-app-mounts-in-a-server-of-ones-own
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (wws:make-wire-listener endpoint :on-accept (keeper box)))
           (http (serve-app (wws:wire-listener-app listener)))
           (view (wire:make-wire-view :principal "Ada")))
      (unwind-protect
           (progn
             (wire:wire-view-connect view (wws:wire-dial (url-of http)))
             (settle run endpoint box view)
             (ok (eq (wire:wire-view-link view) :connected))
             (ok (equal (wire:wire-view-tree view) (hl:ui-snapshot run))))
        (wire:wire-view-close view)
        (server:stop http)))))

;;; ---- What the app answers ----

(deftest-parametrize the-app-answers-what-is-not-an-allowed-upgrade
    ((path headers status)
     :ids ("wire-path-plain-get" "other-path" "other-path-upgrade" "foreign-origin")
     ("/ws" '() 426)
     ("/" '() 404)
     ("/elsewhere" *upgrade-headers* 404)
     ("/ws" (cons '("origin" . "http://evil.example") *upgrade-headers*) 403))
  (with-run (run endpoint)
    (let* ((box (make-box))
           (listener (wws:make-wire-listener endpoint :on-accept (keeper box)))
           (response (funcall (wws:wire-listener-app listener)
                              (request-env path :headers headers))))
      (ok (eql (status-of response) status))
      (ok (null (box-list box)) "nothing reached the endpoint")
      (ok (null (wire:wire-endpoint-connections endpoint))))))

(deftest a-plain-get-of-the-wire-path-is-told-to-upgrade
  (with-run (run endpoint)
    (let ((response (funcall (wws:wire-listener-app (wws:make-wire-listener endpoint))
                             (request-env "/ws"))))
      (ok (eql (status-of response) 426))
      (ok (string-equal (header-of response :upgrade) "websocket")))))

(deftest other-requests-go-to-the-app-given
  (with-run (run endpoint)
    (let* ((seen '())
           (listener (wws:make-wire-listener
                      endpoint
                      :app (lambda (env)
                             (push (getf env :path-info) seen)
                             '(200 (:content-type "text/html") ("<p>the shell</p>")))))
           (app (wws:wire-listener-app listener)))
      (ok (equal (funcall app (request-env "/"))
                 '(200 (:content-type "text/html") ("<p>the shell</p>"))))
      (ok (eql (status-of (funcall app (request-env "/main.dart.js"))) 200))
      (ok (equal (reverse seen) '("/" "/main.dart.js")))
      (ok (eql (status-of (funcall app (request-env "/ws"))) 426)
          "the wire path stays the listener's")
      (ok (equal (reverse seen) '("/" "/main.dart.js")) "and the app is not asked"))))

;;; ---- Origins ----

(deftest-parametrize who-may-dial
    ((origins origin allowed)
     :ids ("no-origin" "own-origin" "foreign-origin" "foreign-origin-listed"
           "another-not-listed" "any-origin")
     ('() nil t)
     ('() :own t)
     ('() "http://evil.example" nil)
     ('("http://shell.example" "http://evil.example") "http://evil.example" t)
     ('("http://shell.example") "http://evil.example" nil)
     (:any "http://evil.example" t))
  (with-run (run endpoint)
    (let ((box (make-box)))
      (wws:with-wire-listener (listener endpoint :origins origins :on-accept (keeper box))
        (let ((origin (if (eq origin :own) (own-origin listener) origin)))
          (if allowed
              (let ((connection (dial-raw listener :origin origin)))
                (ok (equal (ws:connection-protocol connection) "ui-wire.1"))
                (ok (eventually (lambda () (first (box-list box)))) "the endpoint has it")
                (ws:close connection))
              (progn
                (ok (signals (setf *sink* (dial-raw listener :origin origin))
                             'ws-protocol:ws-connection-error))
                (sleep 0.1)
                (ok (null (box-list box)) "nothing reached the endpoint"))))))))

(deftest a-refused-origin-leaves-the-listener-serving
  (with-run (run endpoint)
    (let ((box (make-box))
          (view (wire:make-wire-view :principal "Ada")))
      (wws:with-wire-listener (listener endpoint :on-accept (keeper box))
        (ok (signals (setf *sink* (dial-raw listener :origin "http://evil.example"))
                     'ws-protocol:ws-connection-error))
        (join run endpoint box listener view)
        (ok (eq (wire:wire-view-link view) :connected))
        (wire:wire-view-close view)))))

;;; ---- A listener off loopback ----

(deftest an-endpoint-says-whether-it-authenticates
  (with-run (run endpoint)
    (ok (not (wire:wire-endpoint-authenticated-p endpoint)))
    (ok (wire:wire-endpoint-authenticated-p
         (wire:make-wire-endpoint run :authenticate (lambda (hello) (declare (ignore hello)) t))))))

(deftest-parametrize a-loopback-listener-needs-no-authentication
    ((host) :ids ("ipv4" "name" "ipv6")
     ("127.0.0.1") ("localhost") ("::1"))
  (with-run (run endpoint)
    (ok (typep (wws:make-wire-listener endpoint :host host) 'wws:wire-listener))))

(deftest a-listener-off-loopback-needs-an-endpoint-that-authenticates
  (with-run (run endpoint)
    (ok (subtypep 'wws:wire-listener-open 'wire:wire-error))
    (ok (signals (setf *sink* (wws:make-wire-listener endpoint :host "0.0.0.0"))
                 'wws:wire-listener-open))
    (ok (signals (setf *sink* (wws:make-wire-listener endpoint :host "192.168.1.20"))
                 'wws:wire-listener-open))
    (ok (eq (handler-case (wws:make-wire-listener endpoint :host "0.0.0.0")
              (wws:wire-listener-open (condition) (wire:wire-error-reason condition)))
            :open))
    (testing "CONTINUE makes it anyway"
      (let ((listener (handler-bind ((wws:wire-listener-open #'continue))
                        (wws:make-wire-listener endpoint :host "0.0.0.0"))))
        (ok (typep listener 'wws:wire-listener))
        (ok (not (wws:wire-listener-running-p listener)))))
    (testing "an endpoint that authenticates may listen anywhere"
      (let ((guarded (wire:make-wire-endpoint
                      run :authenticate (lambda (hello) (declare (ignore hello)) t))))
        (ok (typep (wws:make-wire-listener guarded :host "0.0.0.0") 'wws:wire-listener))))))
