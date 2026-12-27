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
             :documentation "The channels accepted, the closed ones until the next accept. Guarded by LOCK.")
   (channel-options :initarg :channel-options :reader listener-channel-options
                    :documentation "The keys of MAKE-WS-CHANNEL.")
   (hello-timeout :initarg :hello-timeout :reader listener-hello-timeout)
   (max-handshakes :initarg :max-handshakes :reader listener-max-handshakes)
   (watched :initform nil :accessor listener-watched
            :documentation "True while a thread waits for hellos. Guarded by LOCK.")
   (emptied :initform (bt2:make-condition-variable :name "ui-wire listener")
            :reader listener-emptied
            :documentation "Told when a stop has taken CHANNELS away."))
  (:documentation "A server for the views of one endpoint over WebSockets, made by MAKE-WIRE-LISTENER."))

(defmethod print-object ((listener wire-listener) stream)
  (print-unreadable-object (listener stream :type t :identity t)
    (format stream "~A~:[ stopped~;~]" (wire-listener-url listener) (wire-listener-running-p listener))))

(defun wire-listener-url (listener)
  "The URL to dial LISTENER at, on this machine when it is bound to every address:
ws://HOST:PORT/PATH."
  (let* ((bound (listener-host listener))
         (host (cond ((string= bound "0.0.0.0") "127.0.0.1")
                     ((string= bound "::") "::1")
                     (t bound))))
    (format nil "ws://~:[~A~;[~A]~]:~D~A" (find #\: host) host
            (wire-listener-port listener) (listener-path listener))))

(defun wire-listener-running-p (listener)
  "True while LISTENER's own server listens."
  (let ((server (listener-server listener)))
    (and server (server:running-p server) t)))

(defun wire-listener-accepting-p (listener)
  "True while LISTENER takes views, through its own server or one it is mounted in: from
MAKE-WIRE-LISTENER to STOP-WIRE-LISTENER, and again after a start or RESUME-WIRE-LISTENER."
  (bt2:with-lock-held ((listener-lock listener))
    (not (listener-stopped listener))))

;;; ---- Accepting ----

(defun awaits-hello-p (channel)
  "True when CHANNEL is open and its peer has said nothing yet."
  (with-channel (channel)
    (not (or (channel-closed channel) (channel-heard channel)))))

(defun late-channels (listener)
  "The channels whose hello is overdue, and the seconds until the next one is; NIL when none
waits for a hello. LISTENER's lock is held."
  (loop with now = (get-internal-real-time)
        for channel in (listener-channels listener)
        for age = (/ (- now (channel-born channel)) internal-time-units-per-second)
        for left = (- (listener-hello-timeout listener) age)
        when (awaits-hello-p channel)
          if (<= left 0) collect channel into late
            else minimize left into next and count t into waiting
        finally (return (values late (and (plusp waiting) next)))))

(defun next-late-channels (listener)
  "Wait until a hello is overdue. The channels, or NIL when nobody has one to say."
  (bt2:with-lock-held ((listener-lock listener))
    (loop
      (multiple-value-bind (late seconds) (late-channels listener)
        (cond (late (return late))
              (seconds (bt2:condition-wait (listener-emptied listener) (listener-lock listener)
                                           :timeout seconds))
              (t (setf (listener-watched listener) nil)
                 (return nil)))))))

(defun close-late-channel (channel)
  (hang-up channel :code 1008 :reason "no hello")
  ;; The endpoint forgets it, also when nobody pumps it.
  (when (channel-wire channel)
    (wire:wire-connection-close (channel-wire channel))))

(defun watch-hellos (listener)
  "Close the channels of LISTENER whose hello does not come, on a thread that ends when no
other is expected. LISTENER's lock is held."
  (unless (or (listener-watched listener) (null (listener-hello-timeout listener)))
    (setf (listener-watched listener) t)
    (bt2:make-thread
     (lambda ()
       (loop for late = (next-late-channels listener)
             while late
             do (dolist (channel late)
                  (call-guarded (lambda () (close-late-channel channel))))))
     :name "ui-wire hello deadline")))

(defun register (listener channel)
  "LISTENER closes CHANNEL when it stops, or when no hello comes. NIL, or a string for the
client that says why LISTENER does not take it."
  (bt2:with-lock-held ((listener-lock listener))
    (let ((channels (remove-if-not #'wire:channel-open-p (listener-channels listener)))
          (most (listener-max-handshakes listener)))
      (cond ((listener-stopped listener) "The wire is closed.")
            ((and most (>= (count-if #'awaits-hello-p channels) most))
             "Too many connections have not said hello yet. Try again later.")
            (t (setf (listener-channels listener) (cons channel channels))
               (watch-hellos listener)
               nil)))))

(defun call-owning (channel function)
  "The values of FUNCTION. When it does not return, nobody owns CHANNEL: it is closed."
  (let ((returned nil))
    (unwind-protect (multiple-value-prog1 (funcall function) (setf returned t))
      (unless returned (wire:channel-close channel)))))

(defun give-to-endpoint (listener channel)
  (let ((connection (wire:wire-accept (wire-listener-endpoint listener) channel))
        (kept nil))
    (setf (channel-wire channel) connection)
    (unwind-protect (progn (funcall (wire-listener-on-accept listener) connection)
                      (setf kept t))
      (unless kept (wire:wire-connection-close connection)))))

(defun take-connection (listener ws-connection)
  "The channel on WS-CONNECTION, given to the endpoint. When LISTENER does not take it the
channel is closed, and the second value is what to tell the client."
  (let* ((channel (apply #'open-channel ws-connection (listener-channel-options listener)))
         (refusal (register listener channel)))
    (if refusal
        (hang-up channel)
        (call-owning channel (lambda () (give-to-endpoint listener channel))))
    (values channel refusal)))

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
         (refusal nil)
         (limit (wire:wire-endpoint-max-message-size (wire-listener-endpoint listener)))
         (response (ws:upgrade env :backend (ws-backend (listener-backend listener) limit)
                                   :protocols (list +wire-subprotocol+)
                                   :on-connect (lambda (connection)
                                                 (setf (values channel refusal)
                                                       (take-connection listener connection))))))
    (cond ((null channel) response) ; the upgrade connected nobody and says why
          ((not (wire:channel-open-p channel))
           (plain-answer 503 (or refusal "The wire is closed.")))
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
                                      (on-accept #'wire:wire-serve) backend
                                      (hello-timeout 10) (max-handshakes 32)
                                      (max-inbox-size +default-max-inbox-size+)
                                      (max-outbox-size +default-max-outbox-size+))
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
and WIRE-PUMP it. BACKEND: a ws-protocol backend. The one made without it refuses, before it
is whole, a message of more octets than one for ENDPOINT can have.

What a peer may hold on to; NIL is no limit. HELLO-TIMEOUT: the seconds until its first
message; a silent one is closed, code 1008. MAX-HANDSHAKES: how many may be connected and
have said nothing; one more is answered 503. A client that says hello when it connects
notices neither. MAX-INBOX-SIZE, MAX-OUTBOX-SIZE: as in MAKE-WS-CHANNEL, for each view.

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
  (check-type hello-timeout (or null (real (0))) "a positive number of seconds, or NIL")
  (check-type max-handshakes (or null (integer 1)))
  (check-type max-inbox-size queue-limit)
  (check-type max-outbox-size queue-limit)
  (let* ((hosts (if hosts-given hosts (default-hosts host)))
         (open (open-hosts host hosts)))
    (unless (or (null open) (wire:wire-endpoint-authenticated-p endpoint))
      (cerror "Make the listener anyway." 'wire-listener-open :hosts open))
    (let ((listener (make-instance 'wire-listener
                                   :endpoint endpoint :host host :hosts hosts
                                   :port port :path path
                                   :origins origins :other-app app
                                   :on-accept on-accept :backend backend
                                   :hello-timeout hello-timeout :max-handshakes max-handshakes
                                   :channel-options (list :max-inbox-size max-inbox-size
                                                          :max-outbox-size max-outbox-size))))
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

(defun resume-wire-listener (listener)
  "Take views again after STOP-WIRE-LISTENER, without binding anything: for a listener whose
WIRE-LISTENER-APP is mounted in another server. Returns LISTENER. One that accepts is left as
it is."
  (bt2:with-lock-held ((listener-lifecycle listener))
    (bt2:with-lock-held ((listener-lock listener))
      (setf (listener-stopped listener) nil)))
  listener)

(defun close-channels (channels)
  "Close every one of CHANNELS, also when the close of one does not return."
  (when channels
    (unwind-protect (wire:channel-close (first channels))
      (close-channels (rest channels)))))

(defun await-goodbyes (channels)
  "Give the writers of CHANNELS +CLOSE-PATIENCE+ in all for their last texts."
  (loop with deadline = (+ (get-internal-real-time)
                           (* +close-patience+ internal-time-units-per-second))
        for channel in channels
        do (await-goodbye channel (/ (- deadline (get-internal-real-time))
                                     internal-time-units-per-second))))

(defun stop-wire-listener (listener)
  "Stop listening and close every channel LISTENER accepted, so each view reads :EOF and is
away. Idempotent. Returns LISTENER. When the server or a channel signals, the others are
closed all the same; a server that did not stop is stopped by the next call. The last
texts to the views get a second to be written."
  (bt2:with-lock-held ((listener-lifecycle listener))
    (let ((channels (bt2:with-lock-held ((listener-lock listener))
                      (setf (listener-stopped listener) t)
                      (bt2:condition-broadcast (listener-emptied listener))
                      (shiftf (listener-channels listener) '())))
          (server (listener-server listener)))
      ;; The server does not close sockets that were upgraded.
      (unwind-protect (when server
                        (server:stop server)
                        (setf (listener-server listener) nil))
        (close-channels channels))
      (await-goodbyes channels)))
  listener)

(defmacro with-wire-listener ((var endpoint &rest keys) &body body)
  "BODY with VAR a started listener for ENDPOINT, made with the KEYS of MAKE-WIRE-LISTENER.
It is stopped when BODY is left."
  (let ((listener (gensym "LISTENER")))
    `(let* ((,listener (make-wire-listener ,endpoint ,@keys))
            (,var ,listener))
       (unwind-protect (progn (start-wire-listener ,listener) ,@body)
         (stop-wire-listener ,listener)))))
