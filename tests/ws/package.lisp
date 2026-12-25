(defpackage #:ui-wire/ws/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:wire #:ui-wire) (#:wws #:ui-wire.ws)
                    (#:conf #:ui-wire.conformance)
                    (#:ui #:ui-protocol) (#:hl #:stack-ui-headless)
                    (#:server #:http-server-protocol)
                    (#:bt #:bordeaux-threads)))

(in-package #:ui-wire/ws/tests)

;;; The contract of ui-wire/ws (cl-stack docs/capabilities/ui.md, "ui-wire/ws
;;; contract"; ui-wire#3). Sealed: these files are the specification. They use only
;;; what ui-wire, ui-wire.ws, ui-wire.conformance, ui-protocol, its headless backend,
;;; ws-protocol, its websocket-driver backend and http-server-protocol export.
;;; Every socket is a real one on 127.0.0.1.

(defvar *sink* nil
  "Where a form under SIGNALS puts its value, so the compiler keeps the call.")

(defun eventually (predicate &key (timeout 5))
  "Call PREDICATE every 10 ms until it is true or TIMEOUT seconds passed. Its value."
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        for value = (funcall predicate)
        when value return value
        when (> (get-internal-real-time) deadline) return nil
        do (sleep 0.01)))

(defun seconds (thunk)
  "The value of THUNK and the seconds it took."
  (let* ((start (get-internal-real-time))
         (value (funcall thunk)))
    (values value (/ (- (get-internal-real-time) start) internal-time-units-per-second))))

(defun client-backend ()
  (ws-backend-websocket-driver:make-websocket-driver-backend))

(defun receive (channel)
  "The next message of CHANNEL, waiting up to five seconds."
  (wire:channel-receive channel :timeout 5))

;;; ---- A box: what another thread hands to the test ----

(defstruct (box (:constructor make-box ()))
  (lock (bt:make-lock "box"))
  (items '()))

(defun box-add (box item)
  (bt:with-lock-held ((box-lock box))
    (setf (box-items box) (append (box-items box) (list item))))
  item)

(defun box-list (box)
  (bt:with-lock-held ((box-lock box))
    (copy-list (box-items box))))

(defun keeper (box)
  "An :ON-ACCEPT that keeps each connection in BOX and does not serve it: the test pumps."
  (lambda (connection) (box-add box connection)))

;;; ---- Two ends of one socket, with no endpoint ----

(defun serve-app (app)
  "APP on a free loopback port of the stack's HTTP server. The server."
  (server:serve app :host "127.0.0.1" :port 0
                    :backend (http-server-backend-hunchentoot:make-hunchentoot-backend)))

(defun url-of (http &optional (path "/ws"))
  (format nil "ws://127.0.0.1:~D~A" (server:server-port http) path))

(defun call-with-channel-pair (function)
  (let* ((box (make-box))
         (backend (client-backend))
         (http (serve-app
                (lambda (env)
                  (ws:upgrade env :backend backend
                                  :protocols (list wws:+wire-subprotocol+)
                                  :on-connect (lambda (connection)
                                                (box-add box (wws:make-ws-channel connection)))))))
         (view-end nil))
    (unwind-protect
         (progn
           (setf view-end (wws:wire-dial (url-of http)))
           (let ((run-end (eventually (lambda () (first (box-list box))))))
             (unless run-end (error "the server never saw the connection"))
             (funcall function run-end view-end)))
      (when view-end (wire:channel-close view-end))
      (dolist (channel (box-list box)) (wire:channel-close channel))
      (server:stop http))))

(defmacro with-channel-pair ((run-end view-end) &body body)
  "BODY with the two ends of one WebSocket on loopback: RUN-END is the server's
channel (MAKE-WS-CHANNEL in :ON-CONNECT), VIEW-END the one WIRE-DIAL returned."
  `(call-with-channel-pair (lambda (,run-end ,view-end) ,@body)))

;;; ---- Runs ----

(defun stop (run)
  (when (ui:ui-run-live-p run) (ui:ui-stop run)))

(defmacro with-run ((run endpoint &rest options) &body body)
  "BODY with the conformance program on a headless RUN behind ENDPOINT (run id
\"run-1\" unless OPTIONS say otherwise). The run is stopped on the way out."
  `(multiple-value-bind (,run ,endpoint)
       (conf:make-conformance-run ,@(if (getf options :run-id)
                                        options
                                        (list* :run-id "run-1" options)))
     (declare (ignorable ,endpoint))
     (unwind-protect (progn ,@body)
       (stop ,run))))

(defun turn (run connections)
  "Let the run end work: pump, one step of the run, pump."
  (dolist (connection connections) (wire:wire-pump connection))
  (when (ui:ui-run-live-p run) (hl:ui-step run))
  (dolist (connection connections) (wire:wire-pump connection)))

(defun fingerprint (run endpoint box view)
  "What changes while the two ends still have something to do."
  (let ((id (wire:wire-view-id view)))
    (list (wire:wire-view-link view) (wire:wire-view-commit view)
          (length (wire:wire-view-results view)) (length (wire:wire-view-outbox view))
          (length (wire:wire-view-frames view))
          (wire:wire-view-restoration view)
          (and (ui:ui-run-live-p run) (ui:ui-run-commit run))
          (and id (multiple-value-list (wire:wire-view-acked endpoint id)))
          (and id (ui:ui-run-live-p run) (ui:ui-restoration run id))
          (mapcar #'wire:wire-connection-state (box-list box)))))

(defun settle (run endpoint box view)
  "Let both ends work, across the socket, until nothing has changed for a while."
  (loop with quiet = 0
        with last = nil
        repeat 600
        do (turn run (box-list box))
           (wire:wire-view-pump view)
           (let ((now (fingerprint run endpoint box view)))
             (if (equal now last)
                 (incf quiet)
                 (setf quiet 0 last now)))
        until (>= quiet 10)
        do (sleep 0.015))
  (turn run (box-list box)))

(defun join (run endpoint box listener view)
  "VIEW on a new socket to LISTENER, settled. Returns the view's channel."
  (let ((channel (wws:wire-dial (wws:wire-listener-url listener))))
    (wire:wire-view-connect view channel)
    (settle run endpoint box view)
    channel))

(defun send-program (run endpoint box view message)
  "MESSAGE to the conformance program, then both ends settle."
  (ui:ui-send message run)
  (settle run endpoint box view))

;;; ---- Trees ----

(defun find-node (tree key-path)
  "The node (class key props children) at KEY-PATH in a snapshot TREE, or NIL."
  (let ((node (find (first key-path) tree :key #'second :test #'equal)))
    (cond ((null node) nil)
          ((null (rest key-path)) node)
          (t (find-node (fourth node) (rest key-path))))))

(defun prop (tree key-path name)
  "The value of prop NAME of the node at KEY-PATH in TREE."
  (cdr (assoc name (third (find-node tree key-path)))))

(defun brief (results)
  (mapcar (lambda (result) (list (getf result :id) (getf result :status) (getf result :reason)))
          results))

(defun count-shown (run)
  (prop (hl:ui-snapshot run) '("w" "count") :string))

;;; ---- Requests the app answers without a socket ----

(defun request-env (path &key headers)
  "A Clack env for GET PATH with HEADERS, an alist of lower-case names."
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "host" table) "127.0.0.1:4321")
    (loop for (name . value) in headers do (setf (gethash name table) value))
    (list :request-method :get :path-info path :request-uri path
          :server-name "127.0.0.1" :server-port 4321 :url-scheme "http"
          :remote-addr "127.0.0.1" :headers table)))

(defparameter *upgrade-headers*
  '(("upgrade" . "websocket") ("connection" . "Upgrade")
    ("sec-websocket-key" . "dGhlIHNhbXBsZSBub25jZQ==")
    ("sec-websocket-version" . "13"))
  "The headers of a WebSocket handshake.")

(defun status-of (response)
  (first response))

(defun header-of (response name)
  "The value of header NAME, a keyword, in a Clack RESPONSE."
  (getf (second response) name))
