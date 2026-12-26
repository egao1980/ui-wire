(in-package #:ui-wire.ws)

(defgeneric wire-listener-endpoint (listener)
  (:documentation "The endpoint LISTENER accepts views for."))

(defgeneric wire-listener-hosts (listener)
  (:documentation "The host names LISTENER is known by, a list of strings, or :ANY."))

(defgeneric wire-listener-on-accept (listener)
  (:documentation "The function LISTENER calls with each new wire connection."))

(defgeneric wire-listener-port (listener)
  (:documentation "The port LISTENER is bound to; before the first start, the one asked for.
After a stop it is the last one."))

(defgeneric wire-listener-app (listener)
  (:documentation "LISTENER as a Clack app, to mount in a server of one's own, one with TLS for
example. LISTENER need not be started for it, but has to be made with the :HOSTS that server is
reached by: a request for the wire that names another host is refused. STOP-WIRE-LISTENER
closes what came in here too, and later upgrades are answered 503."))

(defclass wire-listener ()
  ((endpoint :initarg :endpoint :reader wire-listener-endpoint)
   (host :initarg :host :reader listener-host)
   (hosts :initarg :hosts :reader wire-listener-hosts)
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
   (server :initform nil :accessor listener-server
           :documentation "The server until it has stopped. Set under LIFECYCLE.")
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

(defun offers-wire-p (env)
  "True when the handshake ENV offers the wire's subprotocol, or none at all."
  (let ((offered (request-header env "sec-websocket-protocol")))
    (or (null offered)
        (ws-protocol:select-ws-protocol offered (list +wire-subprotocol+)))))

(defun open-wire (listener env)
  "The response that upgrades the request ENV."
  (let* ((channel nil)
         (response (ws:upgrade env :backend (ws-backend (listener-backend listener))
                                   :protocols (list +wire-subprotocol+)
                                   :on-connect (lambda (connection)
                                                 (setf channel (take-connection listener connection))))))
    (cond ((null channel) response) ; the upgrade connected nobody and says why
          ((not (wire:channel-open-p channel))
           (plain-answer 503 "The wire is closed."))
          ;; A delayed response writes the handshake, so it can fail after the endpoint has
          ;; the channel. Its return says nothing: an asynchronous server returns at once.
          ((functionp response)
           (lambda (responder)
             (call-owning channel (lambda () (funcall response responder)))))
          (t response))))

(defun answer-wire (listener env)
  (flet ((refusal (action)
           (let ((decision (wire-decision action env (wire-listener-hosts listener)
                                          (listener-origins listener))))
             (unless (eq (policy:decision-effect decision) :permit)
               (plain-answer 403 (format nil "~A: ~A"
                                         (policy:policy-rule-id (policy:decision-rule decision))
                                         (policy:decision-feedback decision)))))))
    (or (refusal "ask")
        (unless (upgrade-request-p env)
          (plain-answer 426 "This is a WebSocket."
                        :upgrade "websocket" :connection "Upgrade" :sec-websocket-version "13"))
        (refusal "dial")
        (unless (offers-wire-p env)
          (plain-answer 400 (format nil "This WebSocket speaks ~A." +wire-subprotocol+)))
        (open-wire listener env))))

(defun answer (listener env)
  (let ((other-app (listener-other-app listener)))
    (cond ((equal (getf env :path-info) (listener-path listener)) (answer-wire listener env))
          (other-app (funcall other-app env))
          (t (plain-answer 404 "Not found.")))))

;;; ---- Making, starting, stopping ----

(defun make-wire-listener (endpoint &key (host "127.0.0.1") (port 0) (path "/ws")
                                      (hosts nil hosts-given) origins app
                                      (on-accept #'wire:wire-serve) backend)
  "A stopped listener for the views of ENDPOINT.

HOST, PORT: where START-WIRE-LISTENER binds; port 0 is a free one. PATH: the wire's.
HOSTS: every name the listener is reached by, strings without port or brackets, or :ANY. A
request for the wire whose Host names another is refused. By default the loopback names when
HOST is loopback, no name when HOST is a wildcard address, and otherwise HOST.
ORIGINS: the origins, strings such as \"https://shell.example\", whose pages may dial
besides the page this server served, or :ANY. A request without Origin does not come from
a browser and may dial. APP: a Clack app for every other path; without it they are 404.
ON-ACCEPT: called with each new WIRE-CONNECTION before the handshake is answered, so it
has to return soon; when it signals, that socket is closed and its client gets a 500. The
default WIRE-SERVE is for a run with a loop; for a run stepped by hand keep the connection
and WIRE-PUMP it. BACKEND: a ws-protocol backend.

The server speaks cleartext; for wss mount WIRE-LISTENER-APP in a server with TLS. When
HOST or one of HOSTS is not loopback and ENDPOINT has neither :AUTHENTICATE nor :CREDENTIALS,
WIRE-LISTENER-OPEN is signalled; CONTINUE makes the listener anyway. With :CREDENTIALS it is
START-WIRE-LISTENER that signals, WIRE-LISTENER-CLEARTEXT."
  (check-type host string)
  (check-type port (integer 0 65535))
  (check-type path (satisfies wire-path-p) "a path that begins with a slash")
  (check-type origins (or (eql :any) (satisfies origin-list-p))
              "a list of origins, SCHEME://HOST or SCHEME://HOST:PORT, or :ANY")
  (check-type hosts (or (eql :any) (satisfies host-list-p))
              "a list of host names without port, brackets or trailing dot, or :ANY")
  (let* ((hosts (if hosts-given hosts (default-hosts host)))
         (open (open-hosts host hosts)))
    (unless (or (null open) (wire:wire-endpoint-authenticated-p endpoint))
      (cerror "Make the listener anyway." 'wire-listener-open :hosts open))
    (let ((listener (make-instance 'wire-listener :endpoint endpoint :host host :hosts hosts
                                                  :port port :path path
                                                  :origins origins :other-app app
                                                  :on-accept on-accept :backend backend)))
      (setf (listener-app listener) (lambda (env) (answer listener env)))
      listener)))

(defun check-cleartext (listener)
  "Signal WIRE-LISTENER-CLEARTEXT when LISTENER's own server, which speaks cleartext, would
carry the tokens of a credential store where others can read them."
  (let ((open (open-hosts (listener-host listener) (wire-listener-hosts listener))))
    (when (and open (wire:wire-endpoint-credentials (wire-listener-endpoint listener)))
      (cerror "Listen in cleartext anyway." 'wire-listener-cleartext :hosts open))))

(defun open-own-server (listener)
  "Bind and listen, unless LISTENER does. Its lifecycle lock is held."
  ;; The app accepts before the server listens.
  (let ((was-stopped (bt2:with-lock-held ((listener-lock listener))
                       (shiftf (listener-stopped listener) nil)))
        (running nil))
    (unwind-protect
         (progn
           (unless (wire-listener-running-p listener)
             (let ((server (server:serve (wire-listener-app listener)
                                         :host (listener-host listener)
                                         :port (listener-asked-port listener))))
               (setf (listener-server listener) server
                     (listener-port listener) (server:server-port server))))
           (setf running t))
      (unless running
        (bt2:with-lock-held ((listener-lock listener))
          (setf (listener-stopped listener) was-stopped))))))

(defun start-wire-listener (listener)
  "Bind and listen. Returns LISTENER. One that runs is left as it is; one that was stopped
starts again, with port 0 on another free port. A port that cannot be bound is
http-server-protocol's HTTP-SERVER-BIND-ERROR, and LISTENER is as it was.

When the host or one of the hosts of LISTENER is not loopback and its endpoint has a
credential store, WIRE-LISTENER-CLEARTEXT is signalled before anything is bound, at each
opening; CONTINUE listens anyway, for a listener behind a proxy that ends TLS."
  ;; Whether there is something to open is known under the lock only: a stop may be on its
  ;; way. The question is put outside it: a handler may take its time, or stop LISTENER.
  (loop with asked = nil
        until (bt2:with-lock-held ((listener-lifecycle listener))
                (when (or asked (wire-listener-running-p listener))
                  (open-own-server listener)
                  t))
          do (check-cleartext listener)
             (setf asked t))
  listener)

(defun close-channels (channels)
  "Close every one of CHANNELS, also when the close of one does not return."
  (when channels
    (unwind-protect (wire:channel-close (first channels))
      (close-channels (rest channels)))))

(defun stop-wire-listener (listener)
  "Stop listening and close every channel LISTENER accepted, so each view reads :EOF and is
away. Idempotent. Returns LISTENER. When the server or a channel signals, the others are
closed all the same; a server that did not stop is stopped by the next call."
  (bt2:with-lock-held ((listener-lifecycle listener))
    (let ((channels (bt2:with-lock-held ((listener-lock listener))
                      (setf (listener-stopped listener) t)
                      (shiftf (listener-channels listener) '())))
          (server (listener-server listener)))
      ;; The server does not close sockets that were upgraded.
      (unwind-protect (when server
                        (server:stop server)
                        (setf (listener-server listener) nil))
        (close-channels channels))))
  listener)

(defmacro with-wire-listener ((var endpoint &rest keys) &body body)
  "BODY with VAR a started listener for ENDPOINT, made with the KEYS of MAKE-WIRE-LISTENER.
It is stopped when BODY is left."
  (let ((listener (gensym "LISTENER")))
    `(let* ((,listener (make-wire-listener ,endpoint ,@keys))
            (,var ,listener))
       (unwind-protect (progn (start-wire-listener ,listener) ,@body)
         (stop-wire-listener ,listener)))))
