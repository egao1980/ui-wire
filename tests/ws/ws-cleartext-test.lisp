(in-package #:ui-wire/ws/tests)

;;; A listener of an endpoint with a credential store, off loopback and without TLS
;;; (ui-wire#16). No socket is opened here: the HTTP server is a stand-in that only notes what
;;; it was asked to serve, so nothing listens on the network, also when a signal is missing.

(defclass noting-backend (server:http-server-backend)
  ((hosts :initform '() :accessor served-hosts)
   (on-stop :initform (constantly nil) :accessor on-stop))
  (:documentation "A backend whose servers bind nothing. SERVED-HOSTS: the host of each start.
ON-STOP: called by each stop while the server still runs."))

(defclass noting-server (server:http-server)
  ((backend :initarg :backend :reader noting-server-backend)
   (noted-running :initform nil :accessor noted-running)))

(defmethod server:backend-make-server ((backend noting-backend) &key host port app
                                       &allow-other-keys)
  (make-instance 'noting-server :backend backend :host host :port port :app app))

(defmethod server:start ((server noting-server) &key background)
  (declare (ignore background))
  (push (server:server-host server) (served-hosts (noting-server-backend server)))
  (setf (noted-running server) t)
  server)

(defmethod server:stop ((server noting-server) &key soft)
  (declare (ignore soft))
  (funcall (on-stop (noting-server-backend server)))
  (setf (noted-running server) nil)
  server)

(defmethod server:running-p ((server noting-server))
  (noted-running server))

(defmacro with-store-endpoint ((endpoint backend &rest options) &body body)
  "BODY with an ENDPOINT that has a credential store, and BACKEND the HTTP backend in force, one
that binds nothing. OPTIONS: more keys of MAKE-WIRE-ENDPOINT."
  (let ((run (gensym "RUN")) (other (gensym "ENDPOINT")))
    `(with-run (,run ,other)
       (let* ((,endpoint (wire:make-wire-endpoint
                          ,run :credentials (wire:make-credential-store) ,@options))
              (,backend (make-instance 'noting-backend))
              (server:*http-server-backend* ,backend))
         ,@body))))

(defun signalled-hosts (listener)
  "What WIRE-LISTENER-CLEARTEXT-HOSTS says when LISTENER is started, or :STARTED."
  (handler-case (progn (wws:start-wire-listener listener) :started)
    (wws:wire-listener-cleartext (condition) (wws:wire-listener-cleartext-hosts condition))))

(deftest-parametrize a-store-in-clear-off-loopback-signals
    ((host) :ids ("any-ipv4" "any-ipv6" "lan" "lan-ipv6" "name" "beside-127" "name-like-127" "short-127"
                             "mapped" "empty")
     ("0.0.0.0") ("::") ("192.168.1.20") ("fe80::1") ("shell.example") ("128.0.0.1")
     ("127.0.0.1.example") ("127.1") ("::ffff:127.0.0.1") (""))
  (with-store-endpoint (endpoint backend)
    (let ((listener (wws:make-wire-listener endpoint :host host)))
      (ok (equal (list host) (signalled-hosts listener)))
      (ok (null (served-hosts backend)) "nothing was bound")
      (ok (not (wws:wire-listener-running-p listener))))))

(deftest-parametrize a-store-on-loopback-signals-nothing
    ((host) :ids ("ipv4" "in-127" "end-of-127" "name" "name-in-capitals" "ipv6")
     ("127.0.0.1") ("127.8.9.10") ("127.255.255.254") ("localhost") ("LOCALHOST") ("::1"))
  (with-store-endpoint (endpoint backend)
    (ok (eq :started (signalled-hosts (wws:make-wire-listener endpoint :host host))))
    (ok (equal (list host) (served-hosts backend)))))

(deftest digits-of-another-script-are-no-loopback-address
  (with-store-endpoint (endpoint backend)
    (dolist (host (list (format nil "127.0.0.~C" (code-char #x661)) ; Arabic-Indic one
                        (format nil "~{~C~}.0.0.1"                  ; fullwidth 127
                                (mapcar #'code-char '(#xFF11 #xFF12 #xFF17)))))
      (ok (equal (list host) (signalled-hosts (wws:make-wire-listener endpoint :host host)))))
    (ok (null (served-hosts backend)))))

(deftest a-name-off-loopback-counts-as-the-address-does
  ;; What a proxy on this machine makes reachable is bound to loopback and known by its name.
  (with-store-endpoint (endpoint backend)
    (flet ((hosts (&rest keys)
             (signalled-hosts (apply #'wws:make-wire-listener endpoint keys))))
      (ok (equal '("shell.example") (hosts :hosts '("127.0.0.1" "shell.example"))))
      (ok (eq :any (hosts :hosts :any)))
      (ok (equal '("0.0.0.0") (hosts :host "0.0.0.0" :hosts '("127.0.0.1"))))
      (ok (equal '("0.0.0.0" "shell.example")
                 (hosts :host "0.0.0.0" :hosts '("shell.example"))))
      (ok (null (served-hosts backend))))))

(deftest the-condition-of-a-listener-in-clear
  (ok (subtypep 'wws:wire-listener-cleartext 'wire:wire-error))
  (ok (not (subtypep 'wws:wire-listener-cleartext 'wws:wire-listener-open))
      "who lets everybody in on purpose has not said that tokens may be read")
  (with-store-endpoint (endpoint backend)
    (let ((condition (handler-case (wws:start-wire-listener
                                    (wws:make-wire-listener endpoint :host "192.168.1.20"))
                       (wire:wire-error (condition) condition))))
      (ok (typep condition 'wws:wire-listener-cleartext))
      (ok (eq :cleartext (wire:wire-error-reason condition)))
      (ok (search "192.168.1.20" (princ-to-string condition)))
      (ok (search "TLS" (princ-to-string condition))))))

(deftest continue-opens-the-listener-all-the-same
  (with-store-endpoint (endpoint backend)
    (let* ((signals 0)
           (listener (wws:make-wire-listener endpoint :host "0.0.0.0"))
           (start (lambda ()
                    (handler-bind ((wws:wire-listener-cleartext
                                     (lambda (condition) (incf signals) (continue condition))))
                      (wws:start-wire-listener listener)))))
      (ok (eq listener (funcall start)))
      (ok (wws:wire-listener-running-p listener))
      (ok (equal '("0.0.0.0") (served-hosts backend)))
      (ok (eql 1 signals))
      (testing "one that runs is left as it is"
        (ok (eq listener (wws:start-wire-listener listener)))
        (ok (eql 1 (length (served-hosts backend)))))
      (testing "each opening asks again"
        (wws:stop-wire-listener listener)
        (ok (equal '("0.0.0.0") (signalled-hosts listener)))
        (ok (not (wws:wire-listener-running-p listener)))
        (funcall start)
        (ok (eql 2 signals))
        (ok (wws:wire-listener-running-p listener)))
      (wws:stop-wire-listener listener))))

(deftest a-start-that-waits-for-a-stop-asks-too
  ;; It finds the listener running, and by the time it may work the listener has stopped.
  (with-store-endpoint (endpoint backend)
    (let* ((listener (wws:make-wire-listener endpoint :host "0.0.0.0"))
           (stopping nil) (go-on nil) (outcome nil))
      (handler-bind ((wws:wire-listener-cleartext #'continue))
        (wws:start-wire-listener listener))
      (setf (on-stop backend) (lambda ()
                                (setf stopping t)
                                (eventually (lambda () go-on))))
      (let ((stopper (bt:make-thread (lambda () (wws:stop-wire-listener listener))))
            (starter nil))
        (ok (eventually (lambda () stopping)))
        (setf starter (bt:make-thread (lambda () (setf outcome (signalled-hosts listener)))))
        (sleep 0.2)
        (ok (null outcome) "the start waits for the stop")
        (setf go-on t)
        (bt:join-thread stopper)
        (bt:join-thread starter))
      (ok (equal '("0.0.0.0") outcome))
      (ok (eql 1 (length (served-hosts backend))))
      (ok (not (wws:wire-listener-running-p listener))))))

(deftest a-body-does-not-run-in-clear-unasked
  (with-store-endpoint (endpoint backend)
    (let ((ran nil))
      (ok (signals (wws:with-wire-listener (listener endpoint :host "0.0.0.0")
                     (setf ran (wws:wire-listener-url listener)))
                   'wws:wire-listener-cleartext))
      (ok (not ran))
      (ok (null (served-hosts backend))))))

(deftest a-listener-mounted-in-a-server-with-tls-signals-nothing
  ;; Its own server, the one that speaks cleartext, is never started.
  (with-store-endpoint (endpoint backend)
    (let ((app (wws:wire-listener-app
                (wws:make-wire-listener endpoint :hosts '("shell.example")))))
      (ok (eql 426 (status-of (funcall app (request-env "/ws" :headers '(("host" . "shell.example")))))))
      (ok (null (served-hosts backend))))))

(deftest who-else-is-asked
  (testing "a store beside a function is a store"
    (with-store-endpoint (endpoint backend :authenticate (constantly nil))
      (ok (equal '("0.0.0.0")
                 (signalled-hosts (wws:make-wire-listener endpoint :host "0.0.0.0"))))))
  (testing "an endpoint with only a function is not asked, as before"
    (with-run (run open)
      (let ((guarded (wire:make-wire-endpoint run :authenticate (constantly nil)))
            (server:*http-server-backend* (make-instance 'noting-backend)))
        (ok (eq :started (signalled-hosts
                          (wws:make-wire-listener guarded :host "0.0.0.0"))))
        (testing "and one with neither is asked when it is made, once"
          (let ((listener (handler-bind ((wws:wire-listener-open #'continue))
                            (wws:make-wire-listener open :host "0.0.0.0"))))
            (ok (eq :started (signalled-hosts listener)))))))))
