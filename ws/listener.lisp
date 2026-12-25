(in-package #:ui-wire.ws)

(defgeneric wire-listener-endpoint (listener)
  (:documentation "The endpoint LISTENER accepts views for."))

(defgeneric wire-listener-on-accept (listener)
  (:documentation "The function LISTENER calls with each new wire connection."))

(defgeneric wire-listener-port (listener)
  (:documentation "The port LISTENER is bound to; before the first start, the one asked for.
After a stop it is the last one."))

(defgeneric wire-listener-app (listener)
  (:documentation "LISTENER as a Clack app, to mount in a server of one's own, one with TLS for
example. LISTENER need not be started for it. STOP-WIRE-LISTENER closes what came in here
too, and later upgrades are answered 503."))

(defclass wire-listener ()
  ((endpoint :initarg :endpoint :reader wire-listener-endpoint)
   (host :initarg :host :reader listener-host)
   (asked-port :initarg :port :reader listener-asked-port)
   (port :initarg :port :reader wire-listener-port :writer (setf listener-port))
   (path :initarg :path :reader listener-path)
   (origins :initarg :origins :reader listener-origins)
   (other-app :initarg :other-app :reader listener-other-app)
   (on-accept :initarg :on-accept :reader wire-listener-on-accept)
   (backend :initarg :backend :reader listener-backend)
   (app :reader wire-listener-app :writer (setf listener-app))
   (lifecycle :initform (bt2:make-lock :name "ui-wire listener start") :reader listener-lifecycle
              :documentation "Held by a whole start or stop; taken before LOCK.")
   (server :initform nil :accessor listener-server :documentation "Set under LIFECYCLE.")
   (lock :initform (bt2:make-lock :name "ui-wire listener") :reader listener-lock)
   (stopped :initform nil :accessor listener-stopped
            :documentation "True from a stop to the next start. Guarded by LOCK.")
   (channels :initform '() :accessor listener-channels
             :documentation "The channels accepted, the closed ones until the next accept. Guarded by LOCK."))
  (:documentation "A server for the views of one endpoint over WebSockets, made by MAKE-WIRE-LISTENER."))

(defmethod print-object ((listener wire-listener) stream)
  (print-unreadable-object (listener stream :type t :identity t)
    (format stream "~A~:[ stopped~;~]" (wire-listener-url listener) (wire-listener-running-p listener))))

(defun wire-listener-url (listener)
  "The URL to dial LISTENER at: ws://HOST:PORT/PATH."
  (let ((host (listener-host listener)))
    (format nil "ws://~:[~A~;[~A]~]:~D~A" (find #\: host) host
            (wire-listener-port listener) (listener-path listener))))

(defun wire-listener-running-p (listener)
  "True while LISTENER's own server listens."
  (let ((server (listener-server listener)))
    (and server (server:running-p server) t)))

;;; ---- Accepting ----

(defun register (listener channel)
  "LISTENER closes CHANNEL when it stops. False when it has stopped already."
  (bt2:with-lock-held ((listener-lock listener))
    (unless (listener-stopped listener)
      (setf (listener-channels listener)
            (cons channel (remove-if-not #'wire:channel-open-p (listener-channels listener))))
      t)))

(defun call-owning (channel function)
  "The values of FUNCTION. When it does not return, nobody owns CHANNEL: it is closed."
  (let ((returned nil))
    (unwind-protect (multiple-value-prog1 (funcall function) (setf returned t))
      (unless returned (wire:channel-close channel)))))

(defun take-connection (listener ws-connection)
  "The channel on WS-CONNECTION, given to the endpoint unless LISTENER has stopped."
  (let ((channel (make-ws-channel ws-connection)))
    (if (register listener channel)
        (call-owning channel
                     (lambda ()
                       (funcall (wire-listener-on-accept listener)
                                (wire:wire-accept (wire-listener-endpoint listener) channel))))
        (wire:channel-close channel))
    channel))

;;; ---- The app ----

(defun plain-answer (status text &rest headers)
  (list status (list* :content-type "text/plain; charset=utf-8" headers) (list text)))

(defun header-names-p (env header token)
  "True when the comma-separated HEADER of the request ENV names TOKEN."
  (loop for name in (uiop:split-string (or (request-header env header) "") :separator ",")
          thereis (string-equal (string-trim '(#\Space #\Tab) name) token)))

(defun upgrade-request-p (env)
  "True when ENV is a WebSocket handshake (RFC 6455, 4.2.1)."
  (and (eq (getf env :request-method) :get)
       (header-names-p env "upgrade" "websocket")
       (header-names-p env "connection" "upgrade")
       (request-header env "sec-websocket-key")
       (equal (request-header env "sec-websocket-version") "13")))

(defun open-wire (listener env)
  "The response that upgrades the request ENV."
  (let* ((channel nil)
         (response (ws:upgrade env :backend (ws-backend (listener-backend listener))
                                   :protocols (list +wire-subprotocol+)
                                   :on-connect (lambda (connection)
                                                 (setf channel (take-connection listener connection))))))
    (cond ((not (wire:channel-open-p channel))
           (plain-answer 503 "The wire is closed."))
          ;; A delayed response writes the handshake, so it can fail after the endpoint has
          ;; the channel. Its return says nothing: an asynchronous server returns at once.
          ((functionp response)
           (lambda (responder)
             (call-owning channel (lambda () (funcall response responder)))))
          (t response))))

(defun answer-wire (listener env)
  (if (upgrade-request-p env)
      (let ((decision (origin-decision env (listener-origins listener))))
        (if (eq (policy:decision-effect decision) :permit)
            (open-wire listener env)
            (plain-answer 403 (format nil "~A: ~A"
                                      (policy:policy-rule-id (policy:decision-rule decision))
                                      (policy:decision-feedback decision)))))
      (plain-answer 426 "This is a WebSocket."
                    :upgrade "websocket" :connection "Upgrade" :sec-websocket-version "13")))

(defun answer (listener env)
  (let ((other-app (listener-other-app listener)))
    (cond ((equal (getf env :path-info) (listener-path listener)) (answer-wire listener env))
          (other-app (funcall other-app env))
          (t (plain-answer 404 "Not found.")))))

;;; ---- Making, starting, stopping ----

(defun loopback-host-p (host)
  "True when only this machine reaches HOST: localhost, ::1 or an address in 127/8. Another
name is not looked up, whatever it begins with."
  (or (string-equal host "localhost")
      (string= host "::1")
      (let ((parts (uiop:split-string host :separator ".")))
        (and (= (length parts) 4)
             (every (lambda (part)
                      (and (<= 1 (length part) 3) (every #'digit-char-p part)
                           (<= (parse-integer part) 255)))
                    parts)
             (= (parse-integer (first parts)) 127)))))

(defun make-wire-listener (endpoint &key (host "127.0.0.1") (port 0) (path "/ws") origins app
                                      (on-accept #'wire:wire-serve) backend)
  "A stopped listener for the views of ENDPOINT.

HOST, PORT: where START-WIRE-LISTENER binds; port 0 is a free one. PATH: the wire's.
ORIGINS: the origins, strings such as \"https://shell.example\", whose pages may dial
besides the page this server served, or :ANY. A request without Origin does not come from
a browser and may dial. APP: a Clack app for every other path; without it they are 404.
ON-ACCEPT: called with each new WIRE-CONNECTION before the handshake is answered, so it
has to return soon. The default WIRE-SERVE is for a run with a loop; for a run stepped by
hand keep the connection and WIRE-PUMP it. BACKEND: a ws-protocol backend.

The server speaks cleartext; for wss mount WIRE-LISTENER-APP in a server with TLS. When
HOST is not loopback and ENDPOINT has no :AUTHENTICATE, WIRE-LISTENER-OPEN is signalled;
CONTINUE makes the listener anyway."
  (check-type host string)
  (check-type port (integer 0 65535))
  (check-type path string)
  (check-type origins (or list (eql :any)))
  (unless (or (loopback-host-p host) (wire:wire-endpoint-authenticated-p endpoint))
    (cerror "Make the listener anyway." 'wire-listener-open :host host))
  (let ((listener (make-instance 'wire-listener :endpoint endpoint :host host :port port :path path
                                                :origins origins :other-app app
                                                :on-accept on-accept :backend backend)))
    (setf (listener-app listener) (lambda (env) (answer listener env)))
    listener))

(defun start-wire-listener (listener)
  "Bind and listen. Returns LISTENER. One that runs is left as it is; one that was stopped
starts again, with port 0 on another free port. A port that cannot be bound is
http-server-protocol's HTTP-SERVER-ERROR."
  (bt2:with-lock-held ((listener-lifecycle listener))
    (unless (wire-listener-running-p listener)
      (bt2:with-lock-held ((listener-lock listener))
        (setf (listener-stopped listener) nil))
      (let ((server (server:serve (wire-listener-app listener)
                                  :host (listener-host listener)
                                  :port (listener-asked-port listener))))
        (setf (listener-server listener) server
              (listener-port listener) (server:server-port server)))))
  listener)

(defun stop-wire-listener (listener)
  "Stop listening and close every channel LISTENER accepted, so each view reads :EOF and is
away. Idempotent. Returns LISTENER."
  (bt2:with-lock-held ((listener-lifecycle listener))
    (let ((server (shiftf (listener-server listener) nil))
          (channels (bt2:with-lock-held ((listener-lock listener))
                      (setf (listener-stopped listener) t)
                      (shiftf (listener-channels listener) '()))))
      ;; The server does not close sockets that were upgraded.
      (unwind-protect (when server (server:stop server))
        (mapc #'wire:channel-close channels))))
  listener)

(defmacro with-wire-listener ((var endpoint &rest keys) &body body)
  "BODY with VAR a started listener for ENDPOINT, made with the KEYS of MAKE-WIRE-LISTENER.
It is stopped when BODY is left."
  (let ((listener (gensym "LISTENER")))
    `(let* ((,listener (make-wire-listener ,endpoint ,@keys))
            (,var ,listener))
       (unwind-protect (progn (start-wire-listener ,listener) ,@body)
         (stop-wire-listener ,listener)))))
