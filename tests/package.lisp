(defpackage #:ui-wire/tests
  (:use #:cl #:rove)
  (:import-from #:rove-fixtures #:deffixture #:with-fixtures #:yield)
  (:local-nicknames (#:wire #:ui-wire) (#:conf #:ui-wire.conformance)
                    (#:sessions #:ui-wire.sessions)
                    (#:ui #:ui-protocol) (#:hl #:stack-ui-headless)
                    (#:gallery #:stack-ui-gallery)
                    (#:layout-gallery #:ui-layout/gallery)
                    (#:json #:json-protocol) (#:logic #:logic-protocol)
                    (#:policy #:policy-protocol) (#:secrets #:secrets-protocol)
                    (#:crypto #:crypto-protocol) (#:enc #:encoding-protocol)
                    (#:bt #:bordeaux-threads)))

(in-package #:ui-wire/tests)

;;; The contract of slice UW (cl-stack docs/capabilities/ui.md, "UW contract").
;;; Sealed: these files and tests/conformance/ are the specification. They use
;;; only what ui-wire, ui-wire.conformance, ui-protocol, its headless backend,
;;; json-protocol and logic-protocol export.

(defvar *sink* nil
  "Where a form under SIGNALS puts its value, so the compiler keeps the call.")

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

(deffixture wired ()
  "The conformance program behind an endpoint with the run id \"run-1\": (run endpoint)."
  (let ((pair (multiple-value-list (conf:make-conformance-run :run-id "run-1"))))
    (yield pair)
    (stop (first pair))))

;;; ---- A scripted peer: it talks in message plists over one end of a memory channel ----

(defun say (channel message)
  (wire:channel-send channel (wire:encode-message message)))

(defun say-text (channel text)
  (wire:channel-send channel text))

(defun hear (channel)
  "The next message as a plist; NIL when none waits; :EOF when the channel is closed."
  (let ((text (wire:channel-receive channel)))
    (if (stringp text) (wire:decode-message text) text)))

(defun hear-all (channel)
  "Every message that waits, in order."
  (loop for message = (hear channel)
        while (consp message)
        collect message))

(defun types (messages)
  (mapcar (lambda (message) (getf message :type)) messages))

(defun of-type (type messages)
  (remove type messages :key (lambda (message) (getf message :type)) :test-not #'eq))

;;; ---- The run end under a scripted view ----

(defun turn (run &rest connections)
  "Let the run end work: pump, one step of the run, pump."
  (dolist (connection connections) (wire:wire-pump connection))
  (when (ui:ui-run-live-p run) (hl:ui-step run))
  (dolist (connection connections) (wire:wire-pump connection)))

(defun dial (endpoint)
  "A new channel to ENDPOINT. Returns the connection and the peer's end."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (values (wire:wire-accept endpoint ours) theirs)))

(defun attach (run endpoint &rest hello)
  "Dial, say hello (versions 1 and the keys HELLO), let the run answer.
Returns the connection, the peer's end and the messages the run sent."
  (multiple-value-bind (connection peer) (dial endpoint)
    (say peer (list* :type :hello :versions '(1) hello))
    (turn run connection)
    (values connection peer (hear-all peer))))

(defun send-program (run message &rest connections)
  "MESSAGE to the conformance program, then a turn."
  (ui:ui-send message run)
  (apply #'turn run connections))

;;; ---- The view end under a scripted run ----

(defun view-with-peer (&rest options)
  "A wire view connected to a scripted run. Returns the view and the peer's end;
the hello is still unread on it."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (let ((view (apply #'wire:make-wire-view options)))
      (wire:wire-view-connect view ours)
      (values view theirs))))

(defparameter *small-tree*
  '((:create 1 ui:window ((:title . "T")))
    (:create 2 ui:text-input ((:value . "") (:on-change . (:name)) (:enabled . t)))
    (:insert 1 2 0)
    (:create 3 ui:button ((:label . "Save") (:on-click . :save) (:enabled . t)))
    (:insert 1 3 1)
    (:create 4 ui:text ((:string . "0")))
    (:insert 1 4 2)
    (:insert 0 1 0))
  "The ops of a small tree a scripted run sends: window w, input name, button save, text count.")

(defparameter *small-keys* '((1 "w") (2 "name") (3 "save") (4 "count")))

(defparameter *small-rules* '((2 :change :queue) (3 :click :block)))

(defun welcome-view (view peer &key (run "run-1") (id 1) (commit 1) (ops *small-tree*)
                                 (keys *small-keys*) (rules *small-rules*))
  "The scripted run welcomes VIEW and sends it the small tree. Returns what the view
sent in answer, the hello left out."
  (hear-all peer)
  (say peer (list :type :welcome :version '(1 0) :run run :view id :class :full :commit commit))
  (say peer (list :type :frame :kind :tree :commit commit :ops ops :seen 0 :keys keys :rules rules))
  (wire:wire-view-pump view)
  (hear-all peer))

(defun connected-view (&rest options)
  "A wire view a scripted run has welcomed with the small tree. Returns view and peer."
  (multiple-value-bind (view peer) (apply #'view-with-peer options)
    (welcome-view view peer)
    (values view peer)))

(defun tell (view peer message)
  "The scripted run sends MESSAGE; the view pumps. Returns what the view sent."
  (say peer message)
  (wire:wire-view-pump view)
  (hear-all peer))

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
