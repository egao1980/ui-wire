(in-package #:ui-wire)

;;; The run end. An endpoint stands in front of one run; a connection is one
;;; channel to it; a WIRE-TRANSPORT is one view of the run, kept while its
;;; channels come and go.
;;;
;;; Order on the wire. Whatever a connection writes is put in its outbox by SAY, on
;;; the UI thread, in the order the run made it, and leaves in that order (FLUSH).
;;; The run calls TRANSPORT-LINK and TRANSPORT-FRAME from inside UI-ATTACH-VIEW and
;;; UI-VIEW-BACK, so the transport itself says welcome, before the first frame
;;; (GREET).
;;;
;;; Threads. WIRE-ACCEPT: any. The reader thread of WIRE-SERVE reads the channel and
;;; hands each text to the run's own thread; it writes only when the run is over.
;;; All else is on the UI thread.

(defgeneric wire-endpoint-run (endpoint)
  (:documentation "The run ENDPOINT stands in front of."))

(defgeneric wire-endpoint-run-id (endpoint)
  (:documentation "The run id, a string: WELCOME tells it and a returning view repeats it. It is
no secret."))

(defgeneric wire-endpoint-credentials (endpoint)
  (:documentation "The CREDENTIAL-STORE of ENDPOINT, or NIL."))

(defgeneric wire-endpoint-max-message-size (endpoint)
  (:documentation "The characters a message to ENDPOINT may have, or NIL for any number."))

(defgeneric wire-endpoint-assets (endpoint)
  (:documentation "The assets ENDPOINT declares, (name . url) each, in the order of :ASSETS: what the
restarts of WIRE-ASSET-ERROR made of them, and what a view of wire 1.2 is told. A server that
puts a page beside the wire reads there which origins the page has to fetch from. Not to be
modified."))

(defgeneric wire-connection-state (connection)
  (:documentation "The state of CONNECTION: :HANDSHAKE, :ATTACHED or :CLOSED."))

(defgeneric wire-connection-capabilities (connection)
  (:documentation "The capabilities of the hello on CONNECTION: a plist with keyword keys in
name order."))

(defgeneric wire-connection-credential (connection)
  (:documentation "The CREDENTIAL of the store that CONNECTION attached with, or NIL: before the
attach, with no store, and when :AUTHENTICATE accepted the hello."))

(defclass wire-endpoint ()
  ((run :initarg :run :reader wire-endpoint-run :documentation "The run it stands in front of.")
   (run-id :initarg :run-id :reader wire-endpoint-run-id
           :documentation "The run id, a string: what WELCOME tells and a returning view repeats.")
   (authenticate :initarg :authenticate :reader endpoint-authenticate)
   (credentials :initarg :credentials :reader wire-endpoint-credentials)
   (attach-policy :initarg :attach-policy :reader endpoint-attach-policy
                  :documentation "The rules that admit a hello, the program's among them.")
   (assets :initarg :assets :reader wire-endpoint-assets
           :documentation "What a view of 1.2 is told of assets, (name . url) each.")
   (versions :initarg :versions :reader endpoint-versions :documentation "The majors it speaks.")
   (program :initarg :program :reader endpoint-program)
   (max-message-size :initarg :max-message-size :reader wire-endpoint-max-message-size
                     :documentation "The characters an inbound message may have, or NIL.")
   (max-facts :initarg :max-facts :reader endpoint-max-facts
              :documentation "The facts one view may have, or NIL.")
   (max-fact-size :initarg :max-fact-size :reader endpoint-max-fact-size
                  :documentation "The characters of the name and value of a fact, or NIL.")
   (max-notes :initarg :max-notes :reader endpoint-max-notes
              :documentation "The entries the record of one view may have, or NIL.")
   (max-note-size :initarg :max-note-size :reader endpoint-max-note-size
                  :documentation "The characters of the key path and state of a note, or NIL.")
   (max-gone-views :initarg :max-gone-views :reader endpoint-max-gone-views
                   :documentation "The given-up views whose record stays in the run, or NIL.")
   (gone :initform '() :accessor endpoint-gone
         :documentation "(VIEW . PEER) of each view that was given up and whose record was not
dropped since, oldest first.")
   (after-turn :initarg :after-turn :reader endpoint-after-turn
               :documentation "The program's function that is called after each turn, or NIL.")
   (turn :initform nil :accessor endpoint-turn
         :documentation "True when something passed since AFTER-TURN was called.")
   (turn-queued :initform nil :accessor endpoint-turn-queued
                :documentation "True while the call of AFTER-TURN waits in the run's queue.")
   (bare :initform '() :accessor endpoint-bare
         :documentation "The views that lost the rectangles they were told, since that call.")
   (lock :initform (bordeaux-threads:make-lock "ui-wire endpoint") :reader endpoint-lock)
   (connections :initform '() :accessor endpoint-connections :documentation "Newest first.")
   (transports :initform (make-hash-table :test #'equal) :reader endpoint-transports
               :documentation "The transport of each view id this endpoint attached."))
  (:documentation "The run end of the wire, made by MAKE-WIRE-ENDPOINT."))

(defmethod print-object ((endpoint wire-endpoint) stream)
  (print-unreadable-object (endpoint stream :type t :identity t)
    (prin1 (wire-endpoint-run-id endpoint) stream)))

(defclass wire-connection ()
  ((endpoint :initarg :endpoint :reader connection-endpoint)
   (channel :initarg :channel :reader connection-channel)
   (state :initform :handshake :accessor connection-state :reader wire-connection-state
          :documentation ":HANDSHAKE, :ATTACHED or :CLOSED.")
   (version :initform nil :accessor connection-version :documentation "(major minor), agreed on.")
   (credential :initform nil :accessor connection-credential :reader wire-connection-credential
               :documentation "The CREDENTIAL its session lives with, or NIL. No secret.")
   (capabilities :initform '() :accessor connection-capabilities
                 :reader wire-connection-capabilities
                 :documentation "The hello's capabilities: a plist in name order.")
   (transport :initform nil :accessor connection-transport)
   (lock :initform (bordeaux-threads:make-lock "ui-wire connection") :reader connection-lock)
   (outbox :initform '() :accessor connection-outbox :documentation "Texts to send, newest first.")
   (closing :initform nil :accessor connection-closing
            :documentation "True: the channel is closed once the outbox is empty.")
   (broken :initform nil :accessor connection-broken :documentation "True once a send failed.")
   (served :initform nil :accessor connection-served
           :documentation "True when a thread serves it: what is said is sent at once.")
   (returning :initform t :accessor connection-returning
              :documentation "True until the first ACK: what the view says before it, it may have
said on an earlier channel, or noted while away.")
   (told :initform nil :accessor connection-told
         :documentation "True once a restoration record was sent on it.")
   (layout :initform nil :accessor connection-layout
           :documentation "(COMMIT . RECTANGLES) that wait for the peer to catch up, or NIL.")
   (layouts :initform 0 :accessor connection-layouts :documentation "The LAYOUTs sent.")
   (layouts-read :initform 0 :accessor connection-layouts-read
                 :documentation "The LAYOUTs the peer is known to have read.")
   (handed :initform 0 :accessor connection-handed
           :documentation "The texts in the run's queue. Guarded by LOCK, as is HANDED-SIZE.")
   (handed-size :initform 0 :accessor connection-handed-size
                :documentation "The characters of those texts."))
  (:documentation "One channel to an endpoint, made by WIRE-ACCEPT."))

(defclass wire-transport (ui-protocol:ui-transport)
  ((endpoint :initarg :endpoint :reader transport-endpoint)
   (claimed :initarg :claimed :reader transport-claimed
            :documentation "False when the view was attached with no principal: the run's default.")
   (peer :initarg :peer :reader transport-peer
         :documentation "Whose view it is, as far as the endpoint can tell: the principal it was
attached for, else its CREDENTIAL, else NIL, which all share that said neither.")
   (credential :initarg :credential :reader transport-credential
               :documentation "The CREDENTIAL that attached the view, or NIL. No secret.")
   (view :initform nil :accessor transport-view)
   (connection :initform nil :accessor transport-connection
               :documentation "The channel the view has now, or NIL.")
   (greeting :initform nil :accessor transport-greeting
             :documentation "True until WELCOME is said on the connection.")
   (handed :initform nil :accessor transport-handed
           :documentation "The commit of the last frame handed to the view: the next FROM. The
view may never have read that frame, so a return does not count from it.")
   (seen :initform 0 :accessor transport-seen :documentation "The highest event id judged.")
   (rules :initform :none :accessor transport-rules
          :documentation "The offline table the view was sent last.")
   (rules-commit :initform 0 :accessor transport-rules-commit
                 :documentation "The commit of the frame that brought that table: a view with an
older one may not have it.")
   (nodes :initform (make-hash-table) :reader transport-nodes
          :documentation "Handle -> the handle of its parent, 0 at the top: the nodes the view was
sent and still has.")
   (misplaced :initform (make-hash-table) :reader transport-misplaced
              :documentation "Whether each event with a source was refused for it, by its id, until
the view acknowledges the result.")
   (acked-commit :initform nil :accessor transport-acked-commit)
   (acked-results :initform 0 :accessor transport-acked-results)
   (facts :initform (make-hash-table :test #'equal) :reader transport-facts
          :documentation "Name -> value: the facts the view has in the run.")
   (taken :initform (make-hash-table :test #'equal) :reader transport-taken
          :documentation "Key path -> (SAID . KEPT): the restoration state the view said last, and
what the record had of it then.")
   (told :initform nil :accessor transport-told
         :documentation "(COMMIT . RECORD): the record sent to the view last, after the frame of
COMMIT. NIL once the view is known to have it.")
   (parting :initform nil :accessor transport-parting
            :documentation "True when the view is told no more: it said bye, or the run ended."))
  (:documentation "The ui-protocol transport of one view on the wire. One per view id, kept
across channels."))

;;; ---- Making ----

(defun fresh-run-id ()
  "A run id no other run has, in this process or in another."
  (format nil "run-~(~36R~)" (random (expt 2 96) (make-random-state t))))

(defun make-wire-endpoint (run &key run-id authenticate credentials attach-rules assets
                                 (versions '(1))
                                 (admission-rules (wire-admission-rules))
                                 (max-message-size *max-message-size*)
                                 (max-facts 1024) (max-fact-size 4096)
                                 (max-notes 1024) (max-note-size 65536) (max-gone-views 64)
                                 after-turn)
  "The run end of the wire for RUN.

RUN-ID: a string that names this run to a view that returns; the default is unique.
AUTHENTICATE: a function of the hello's plist. It returns a principal (kind name), a
name (a person), T (accepted, the run's default principal) or NIL (refused, reason
token). CREDENTIALS: a CREDENTIAL-STORE. A hello with a token or a pairing code of it is
accepted, for the principal its issuer gave it, and AUTHENTICATE is asked about any other.
With neither the hello's own claim is taken: right in one process or on loopback, never on
a network. ATTACH-RULES: a policy-protocol POLICY that forbids more than WIRE-ATTACH-POLICY.
VERSIONS: the majors it speaks. ADMISSION-RULES: see WIRE-ADMISSION-RULES.
MAX-MESSAGE-SIZE: the characters an inbound message may have, NIL for any number; a longer
one is malformed and is not decoded.
MAX-FACTS: the facts one view may have at a time, NIL for any number. MAX-FACT-SIZE: the
characters of the name and the value of one, as JSON. A fact beyond either is not taken and
is answered with one error, reason malformed, for the message. Each new fact costs the run
more than the one before it, whichever view reports it.
MAX-NOTES: the entries the restoration record of one view may have for the view to add another,
NIL for any number. MAX-NOTE-SIZE: the characters of the key path and the state of one, as
JSON. At the limit an entry whose node the view does not have makes room, the first reported
one; with none, the note is not taken and is answered as a fact is. What the record has stays,
and no other view's record is touched.
MAX-GONE-VIEWS: the views that were given up whose restoration record stays in the run, for a
hand-off, NIL for any number. Counted are the views this endpoint attached that ended, in
whatever way (a bye, the :AWAY-TIMEOUT of the run, a dead credential, UI-DETACH-VIEW), and left a
record that is not empty; each from when the program has handled the message that the view is
gone. Beyond the number the oldest record is dropped of the peer that has the most: the views of
one principal, else of one credential, are one peer's, and all views with neither are one
peer's too. Never counted or dropped is the record of a view that is connected or away, of a view
the program or another endpoint attached, or any when the run is over.

ASSETS: an alist of asset names, as an IMAGE or an ICON has them, and URLs. Every view of
wire 1.2 is told the whole table in its welcome, whatever part of the program it shows. An
URL is http or https with a host, and has no user, query, fragment or step up its path:
another signals WIRE-ASSET-ERROR. The host is an IP address (IPv6 in brackets) or a name of
letters, digits, hyphens and underscores, in any script. The wire serves no asset, and a view
cannot ask for one.

AFTER-TURN: a function that is called on the UI thread after messages were handled or frames
were written, once for all of them, by WIRE-PUMP or, for a connection that is served, from
the run's queue. It is the place to solve layouts and to call WIRE-SEND-LAYOUT. Its argument
is the list of the views that lost the rectangles they were told: a view that came, came back
or asked for a frame again, whose facts have been heard by then."
  (check-type run-id (or null string))
  (check-type credentials (or null credential-store))
  (check-type attach-rules (or null policy-protocol:policy))
  (check-type max-message-size size-limit)
  (check-type max-facts size-limit)
  (check-type max-fact-size size-limit)
  (check-type max-notes size-limit)
  (check-type max-note-size size-limit)
  (check-type max-gone-views size-limit)
  (check-type after-turn (or null function symbol))
  (make-instance 'wire-endpoint :run run
                                :run-id (or run-id (fresh-run-id))
                                :authenticate authenticate
                                :credentials credentials
                                :attach-policy (attach-policy-with attach-rules)
                                :assets (declared-assets assets)
                                :versions versions
                                :program (admission-program :run admission-rules)
                                :max-message-size max-message-size
                                :max-facts max-facts :max-fact-size max-fact-size
                                :max-notes max-notes :max-note-size max-note-size
                                :max-gone-views max-gone-views
                                :after-turn after-turn))

(defun wire-endpoint-authenticated-p (endpoint)
  "True when ENDPOINT was made with :AUTHENTICATE or :CREDENTIALS, so that no hello is taken
at its own word. A listener that others can reach asks this."
  (and (or (endpoint-authenticate endpoint) (wire-endpoint-credentials endpoint)) t))

(defun wire-accept (endpoint channel)
  "A new WIRE-CONNECTION on CHANNEL, in state :HANDSHAKE. Any thread. Give it to
WIRE-PUMP on the UI thread, or to WIRE-SERVE."
  (let ((connection (make-instance 'wire-connection :endpoint endpoint :channel channel)))
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (push connection (endpoint-connections endpoint)))
    connection))

(defun wire-endpoint-connections (endpoint)
  "The connections of ENDPOINT that are not closed, in the order they were accepted."
  (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
    (reverse (endpoint-connections endpoint))))

(defun view-transport (endpoint view)
  "The transport of VIEW when ENDPOINT attached it, or NIL."
  (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
    (values (gethash view (endpoint-transports endpoint)))))

(defun remember (transport)
  "TRANSPORT is the one of its view from now on, unless the view is given up already."
  (let ((endpoint (transport-endpoint transport)))
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (unless (transport-parting transport)
        (setf (gethash (transport-view transport) (endpoint-transports endpoint)) transport)))))

(defun forget (transport)
  "The view of TRANSPORT is given up: its id does not come back, so nothing is kept."
  (let* ((endpoint (transport-endpoint transport))
         (view (transport-view transport))
         (transports (endpoint-transports endpoint)))
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (when (eq (gethash view transports) transport) (remhash view transports)))))

(defun wire-view-acked (endpoint view)
  "The commit and the result id VIEW acknowledged last, as two values: NIL and 0 before
any ack, NIL and NIL for a view ENDPOINT did not attach or that was given up."
  (let ((transport (view-transport endpoint view)))
    (if transport
        (values (transport-acked-commit transport) (transport-acked-results transport))
        (values nil nil))))

(defun connection-run (connection)
  (wire-endpoint-run (connection-endpoint connection)))

(defun wire-connection-view (connection)
  "The id of the view on CONNECTION, or NIL before the attach."
  (let ((transport (connection-transport connection)))
    (and transport (transport-view transport))))

;;; ---- Writing ----

(defmethod end-program ((connection wire-connection))
  (endpoint-program (connection-endpoint connection)))

(defmethod end-state ((connection wire-connection))
  (connection-state connection))

(defmethod end-limit ((connection wire-connection))
  (wire-endpoint-max-message-size (connection-endpoint connection)))

(defun warn-of-fault (channel operation condition)
  "A dropped link (WIRE-CHANNEL-CLOSED, a STREAM-ERROR) is no news. Another error is a
fault of the channel class: warn, and leave its report out, which may quote a message."
  (unless (typep condition '(or wire-channel-closed stream-error))
    (warn "ui-wire: ~S on a ~S signalled ~S, so the channel counts as closed. The report ~
           of that error is not shown here: it may quote a message."
          operation (type-of channel) (type-of condition))))

(defmacro with-link ((channel operation failed) &body body)
  "The value of BODY, which calls OPERATION on CHANNEL, or FAILED when it signals an error."
  (let ((condition (gensym "CONDITION")))
    `(handler-case (progn ,@body)
       (error (,condition)
         (warn-of-fault ,channel ',operation ,condition)
         ,failed))))

(defun hang-up (channel)
  "Close CHANNEL. A channel that fails to close is as good as closed."
  (with-link (channel channel-close nil)
    (channel-close channel))
  nil)

(defun shut (connection)
  "Close CONNECTION. Its view, if any, has no channel from now on."
  (let ((endpoint (connection-endpoint connection))
        (transport (connection-transport connection)))
    (setf (connection-state connection) :closed
          (connection-outbox connection) '())
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (setf (endpoint-connections endpoint) (remove connection (endpoint-connections endpoint))))
    (when (and transport (eq (transport-connection transport) connection))
      (setf (transport-connection transport) nil))
    (hang-up (connection-channel connection))))

(defun wire-connection-close (connection)
  "Close CONNECTION, from any thread; the peer reads :EOF. Returns CONNECTION. Idempotent.
Its view, if any, is away, and may return, once the run end has read the end of the channel:
the thread of WIRE-SERVE does, or else the next WIRE-PUMP. A connection that never said
hello and that nobody serves is closed at once, and its endpoint has forgotten it."
  (let ((endpoint (connection-endpoint connection)))
    (hang-up (connection-channel connection))
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (when (and (eq (connection-state connection) :handshake)
                 (not (connection-served connection)))
        (setf (connection-state connection) :closed
              (endpoint-connections endpoint)
              (remove connection (endpoint-connections endpoint))))))
  connection)

(defun send-outbox (connection)
  "Send what waits, in order. False when a send failed."
  (let ((channel (connection-channel connection)))
    ;; The lock inside: a warning is signalled without it.
    (with-link (channel channel-send nil)
      (bordeaux-threads:with-lock-held ((connection-lock connection))
        (let ((texts (reverse (connection-outbox connection))))
          (setf (connection-outbox connection) '())
          (dolist (text texts t)
            (channel-send channel text)))))))

(defun flush (connection)
  "Send what CONNECTION has to say, and close it when that was the last of it. A send
that fails breaks it: what the peer sent before is still read, then its view is away."
  (unless (eq (connection-state connection) :closed)
    (unless (or (connection-broken connection) (send-outbox connection))
      (setf (connection-broken connection) t)
      (hang-up (connection-channel connection)))
    (when (connection-closing connection) (shut connection))))

(defvar *answering* nil
  "True while a message of a peer is handled: what cannot be written is no condition then.")

(defun answer-text (message)
  "MESSAGE as text, with NIL in the place of each datum that has no wire form. The program
was told of such a datum when it committed it; the peer that asks has no part in it."
  (handler-bind ((wire-encode-error
                   (lambda (condition)
                     (when (eq (wire-error-reason condition) :no-wire-form)
                       (use-value nil condition)))))
    (encode-message message)))

(defmethod say ((connection wire-connection) message)
  (let ((text (if *answering* (answer-text message) (encode-message message))))
    (bordeaux-threads:with-lock-held ((connection-lock connection))
      (push text (connection-outbox connection)))
    (when (connection-served connection) (flush connection))))

(defun finish (connection)
  "Close CONNECTION after what it has to say."
  (setf (connection-closing connection) t)
  (when (connection-served connection) (flush connection)))

(defun refuse (connection reason &key versions text)
  "Answer with REFUSED and close CONNECTION, which has no credential then."
  (setf (connection-credential connection) nil)
  (say connection
       (list :type :refused :reason reason :versions versions
             :text (format nil "~A: ~A" (wire-name reason) (or text (refusal-text reason)))))
  (finish connection))

(defmethod turn-away ((connection wire-connection) reason message)
  (declare (ignore message))
  (refuse connection reason))

(defun lost (connection)
  "The channel is gone without a bye: the view, if it has no other, is away."
  (let* ((run (connection-run connection))
         (transport (connection-transport connection))
         (ours (and transport (eq (transport-connection transport) connection))))
    (shut connection)
    (when (and ours (eq (ui-protocol:ui-view-link run (transport-view transport)) :connected))
      (ui-protocol:ui-view-away run (transport-view transport)))))

;;; ---- The transport: frames and links ----

(defun attached-view (run view)
  "The plist of VIEW in RUN, or NIL."
  (find view (ui-protocol:ui-views run) :key (lambda (plist) (getf plist :id)) :test #'equal))

(define-condition welcome-wanted (condition)
  ((connection :initarg :connection :reader welcome-wanted-connection))
  (:documentation "Signalled when the welcome on CONNECTION is written. No error. Restart
USE-VALUE: the token to tell."))

(defun paired-token (connection)
  "The token the welcome on CONNECTION tells, or NIL when it answers no pairing.

The run stands between the hello and its welcome: it calls GREET through the transport. So
that the token lies in no slot meanwhile it stays with ATTACH-PAIRED, which is further up
the stack, and is asked for from there."
  (restart-case (progn (signal 'welcome-wanted :connection connection) nil)
    (use-value (token)
      :report "Tell this token in the welcome."
      token)))

(defun speaks-minor-p (connection minor)
  "True when the channel of CONNECTION is of MINOR of wire 1, or of a later one."
  (>= (second (connection-version connection)) minor))

(defun greet (transport run view)
  "Say WELCOME, once per channel, before anything else of VIEW."
  (when (shiftf (transport-greeting transport) nil)
    (let* ((connection (transport-connection transport))
           (endpoint (transport-endpoint transport))
           (token (paired-token connection)))
      (setf (transport-view transport) view
            (connection-state connection) :attached)
      (say connection
           (list :type :welcome
                 :version (connection-version connection)
                 :run (wire-endpoint-run-id endpoint)
                 :view view
                 :class (getf (attached-view run view) :class)
                 :commit (ui-protocol:ui-run-commit run)
                 :root (ui-protocol:ui-view-root run view)
                 :credential token
                 :expires (and token (credential-life (connection-credential connection)))
                 :assets (and (speaks-minor-p connection 2)
                              (loop for (name . url) in (wire-endpoint-assets endpoint)
                                    collect (list name url))))))))

(defun frame-keys (run ops)
  "(handle key) for each create of OPS, in order."
  (loop for (kind handle) in ops
        when (eq kind :create)
          collect (list handle (ui-protocol:ui-handle-key run handle))))

(defun node-class-ancestors (class)
  "The names of the ui node classes above CLASS, a class name, nearest first, without UI-NODE."
  (let ((class (find-class class))
        (root (find-class 'ui-protocol:ui-node)))
    (closer-mop:ensure-finalized class)
    (loop for above in (rest (closer-mop:class-precedence-list class))
          when (and (not (eq above root)) (subtypep above root))
            collect (class-name above))))

(defun view-catalog (connection)
  "The classes the view says it knows, strings as \"ui-protocol:button\", and T; or NIL and NIL
when it says nothing the run can read, or is no view of 1.2."
  (let ((catalog (getf (connection-capabilities connection) :catalog :none)))
    (if (and (speaks-minor-p connection 2) (listp catalog) (every #'stringp catalog))
        (values catalog t)
        (values nil nil))))

(defun frame-classes (connection ops)
  "(class ancestors), in strings, for each class OPS create that the view does not know."
  (multiple-value-bind (catalog told-p) (view-catalog connection)
    (when told-p
      (loop for class in (remove-duplicates (loop for (kind nil class) in ops
                                                  when (eq kind :create)
                                                    collect class)
                                            :from-end t)
            for name = (symbol-text class)
            unless (member name catalog :test #'string=)
              collect (list name (mapcar #'symbol-text (node-class-ancestors class)))))))

(defun note-nodes (transport kind ops)
  "The view of TRANSPORT was sent OPS."
  (let ((nodes (transport-nodes transport)))
    (unless (eq kind :ops) (clrhash nodes))
    (loop for (kind . arguments) in ops
          do (case kind
               (:create (setf (gethash (first arguments) nodes) 0))
               (:insert (setf (gethash (second arguments) nodes) (first arguments)))
               (:destroy (remhash (first arguments) nodes))))))

(defun end-turn (endpoint)
  "UI thread, outside a commit: call the program's AFTER-TURN when something passed. The views
it was told of are not forgotten when it signals."
  (when (and (shiftf (endpoint-turn endpoint) nil)
             (ui-protocol:ui-run-live-p (wire-endpoint-run endpoint)))
    (let ((bare (endpoint-bare endpoint)))
      (funcall (endpoint-after-turn endpoint)
               (remove-if-not (lambda (view) (view-transport endpoint view)) bare))
      (setf (endpoint-bare endpoint)
            (set-difference (endpoint-bare endpoint) bare :test #'equal)))))

(defun note-turn (connection)
  "UI thread: something passed on CONNECTION. Nobody pumps one that is served, so the run is
asked to call END-TURN after what waits in its queue."
  (let ((endpoint (connection-endpoint connection)))
    (when (endpoint-after-turn endpoint)
      (setf (endpoint-turn endpoint) t)
      (when (and (connection-served connection) (not (endpoint-turn-queued endpoint)))
        (setf (endpoint-turn-queued endpoint)
              (give-to-run connection
                           (lambda ()
                             (setf (endpoint-turn-queued endpoint) nil)
                             (end-turn endpoint))))))))

(defun note-bare (connection)
  "The view of CONNECTION has none of the rectangles it was told, or may not have them."
  (setf (connection-layout connection) nil)
  (let ((endpoint (connection-endpoint connection)))
    (when (and (endpoint-after-turn endpoint) (speaks-minor-p connection 3))
      (pushnew (wire-connection-view connection) (endpoint-bare endpoint) :test #'equal)
      (note-turn connection))))

(defun hand-over (transport run view kind ops commit &optional (from (transport-handed transport)))
  "Put the frame (KIND OPS COMMIT) of VIEW, whose ops start after the commit FROM, on its
channel. HANDED, RULES and NODES change only when the frame is really on its way, so a frame
that has no wire form leaves a gap the view sees."
  (let* ((connection (transport-connection transport))
         (table (if (eq kind :end) nil (ui-protocol:ui-view-offline-rules run view)))
         (new-table-p (not (equal table (transport-rules transport)))))
    (when (and connection (not (connection-broken connection)))
      (say connection
           (append (list :type :frame :kind kind :commit commit :ops ops
                         :seen (transport-seen transport)
                         :from (if (eq kind :tree) nil from)
                         :keys (frame-keys run ops)
                         :classes (frame-classes connection ops))
                   (when (or (eq kind :tree)
                             (and (eq kind :ops)
                                  (or new-table-p (< (or from 0) (transport-rules-commit transport)))))
                     (list :rules table))))
      (setf (transport-handed transport) commit)
      (note-turn connection)
      (note-nodes transport kind ops)
      (unless (eq kind :end)
        (when new-table-p
          (setf (transport-rules transport) table
                (transport-rules-commit transport) commit))))))

(defun part (transport reason)
  "Tell the view it is given up on, unless it knows, close its channel and forget it."
  (let ((connection (transport-connection transport)))
    (unless (shiftf (transport-parting transport) t)
      (when connection
        (say connection (list :type :link :link :detached :reason reason))))
    (forget transport)
    (when connection (finish connection))))

(defun session-over (connection)
  "Why the session on CONNECTION is over, as its peer is told, or NIL. A session lives as
long as the credential it attached with; an end of 1.0 knows only :CLOSED."
  (let ((credential (connection-credential connection)))
    (when (and credential (eq (connection-state connection) :attached) (listening-p connection))
      (let ((state (credential-state credential)))
        (cond ((eq state :live) nil)
              ((plusp (second (connection-version connection))) state)
              (t :closed))))))

(defun give-up (run view)
  "UI thread, outside a commit: RUN gives VIEW up, if it still has it."
  (when (and (ui-protocol:ui-run-live-p run) (attached-view run view))
    (ui-protocol:ui-detach-view run view)))

(defun end-dead-views (endpoint)
  "UI thread, outside a commit: every view ENDPOINT attached with a credential that is dead by
now is given up, also one that is away."
  (let ((transports (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
                      (loop for transport being the hash-values of (endpoint-transports endpoint)
                            when (transport-credential transport) collect transport))))
    ;; The clock of a store is a program's: it is asked without the lock.
    (dolist (transport transports)
      (unless (eq (credential-state (transport-credential transport)) :live)
        (let ((connection (transport-connection transport)))
          (part transport (or (and connection (session-over connection)) :closed))
          (give-up (wire-endpoint-run endpoint) (transport-view transport)))))))

(defun end-session (connection)
  "UI thread, outside a commit: end the session on CONNECTION if it is over, and give up what
a dead credential left at its endpoint. True when no message of CONNECTION is to be handled:
the credential may also die between the two looks, and the second one ends the session."
  (let ((reason (session-over connection)))
    (when reason
      (part (connection-transport connection) reason)
      (give-up (connection-run connection) (wire-connection-view connection)))
    (end-dead-views (connection-endpoint connection))
    (not (listening-p connection))))

(defmethod ui-protocol:transport-frame ((transport wire-transport) run view kind ops commit)
  (greet transport run view)
  ;; A view whose session is over stays with the run until its next step: see below.
  (unless (transport-parting transport)
    (let* ((connection (transport-connection transport))
           (over (and connection (session-over connection))))
      (cond (over
             (part transport over)
             ;; This is inside the run's commit, where no view can be given up.
             (when (ui-protocol:ui-run-live-p run)
               (ui-protocol:ui-run-enqueue-call
                run (lambda ()
                      (give-up run view)
                      (end-dead-views (transport-endpoint transport))))))
            (t (hand-over transport run view kind ops commit)
               (when (eq kind :end) (part transport :ended)))))))

;;; ---- The records of views that were given up ----

(defun entry-to-drop (gone)
  "The entry of GONE, a list of (VIEW . PEER), oldest first, that goes first: the oldest of the
peer that has the most, so that no peer pushes out another's before its own."
  (let ((counts (make-hash-table :test #'equal)))
    (loop for (nil . peer) in gone do (incf (gethash peer counts 0)))
    (let ((most (loop for count being the hash-values of counts maximize count)))
      (find most gone :key (lambda (entry) (gethash (cdr entry) counts))))))

(defun count-record (endpoint view peer)
  "UI thread: the record of VIEW, which was given up, counts from now on. Drop what is too many.
A view that left no record takes no place."
  (let ((run (wire-endpoint-run endpoint)))
    ;; Without :SECRETS a record of nothing else would read as none.
    (when (ui-protocol:ui-restoration run view :secrets t)
      (setf (endpoint-gone endpoint)
            (append (endpoint-gone endpoint) (list (cons view peer))))
      (loop while (> (length (endpoint-gone endpoint)) (endpoint-max-gone-views endpoint))
            do (let ((entry (entry-to-drop (endpoint-gone endpoint))))
                 (setf (endpoint-gone endpoint) (remove entry (endpoint-gone endpoint) :test #'eq))
                 (ui-protocol:ui-forget-restoration run (car entry)))))))

(defun note-gone (transport run view)
  "RUN gave VIEW of TRANSPORT up, in whatever way. Its record is counted once the program has
handled the message that says so, when it may hand the record off. RUN queues that message right
after this, so the call that counts is queued by one that is before the message. A run that is
over keeps every record: its views all end at once, and the program may save what they left."
  (let ((endpoint (transport-endpoint transport))
        (peer (transport-peer transport)))
    (when (and (endpoint-max-gone-views endpoint) (ui-protocol:ui-run-live-p run))
      (ui-protocol:ui-run-enqueue-call
       run (lambda ()
             (ui-protocol:ui-run-enqueue-call
              run (lambda () (count-record endpoint view peer))))))))

(defmethod ui-protocol:transport-link ((transport wire-transport) run view link)
  (ecase link
    (:connected (greet transport run view))
    (:away nil)
    (:detached (part transport :closed)
               (note-gone transport run view))))

;;; ---- Hello ----

(defun channel-version (endpoint hello)
  "The version of the channel HELLO came on, (major minor), or NIL: the highest major both
ends speak, and the lower of their minors. An end of 1.0 says no minor."
  (let ((common (intersection (getf hello :versions) (endpoint-versions endpoint))))
    (when common
      (let* ((major (reduce #'max common))
             (ours (find major (wire-versions) :key #'first)))
        (list major (if ours (min (second ours) (getf hello :minor 0)) 0))))))

(defun authenticated (endpoint hello)
  "The principal of HELLO, (kind name) or NIL for the run's default, and whether HELLO is
accepted, as two values."
  (let* ((authenticate (endpoint-authenticate endpoint))
         (answer (if authenticate
                     (funcall authenticate hello)
                     (getf hello :principal t))))
    (values (principal-of answer) (and answer t))))

(defun judge (endpoint hello minor)
  "What the credential of HELLO, on a channel of MINOR, is worth: the :CREDENTIAL fact of the
attach rules, the principal the view acts for, the CREDENTIAL of the store it presented and
the PAIRING-CODE it said, which is spent now. The code decides before the token, and the
store before :AUTHENTICATE, which cannot rescue a dead credential."
  (let* ((store (wire-endpoint-credentials endpoint))
         (pairing (and store (plusp minor) (getf hello :pairing)))
         (token (and store (not pairing) (getf hello :token)))
         (credential (and token (find-credential store token))))
    (cond (pairing
           (let ((code (spend-code store pairing)))
             (if code
                 (values :accepted (code-principal code) nil code)
                 :bad-code)))
          (credential
           (let ((state (credential-state credential)))
             (if (eq state :live)
                 (values :accepted (credential-principal credential) credential)
                 state)))
          ((and store (not (endpoint-authenticate endpoint))) :refused)
          (t (multiple-value-bind (principal accepted-p) (authenticated endpoint hello)
               (cond ((not accepted-p) :refused)
                     ((endpoint-authenticate endpoint) (values :accepted principal))
                     (t (values :open principal))))))))

(defun attach-facts (run version minor credential view transport principal)
  "The facts the attach rules read: see WIRE-ATTACH-POLICY."
  (append (list (list :version (if version :common :none)))
          ;; A rule on (:MINOR 1) holds for the minors after it too: a minor only adds.
          (loop for spoken from (min minor 1) to minor
                collect (list :minor spoken))
          (list (list :run (if (ui-protocol:ui-run-live-p run) :live :ended))
                (list :view view))
          (when credential (list (list :credential credential)))
          (when (eq view :own)
            (list (list :principal (if (owner-p transport run principal) :same :other))))))

(defmethod handle-message ((connection wire-connection) (type (eql :hello)) message)
  (let* ((endpoint (connection-endpoint connection))
         (majors (endpoint-versions endpoint))
         (version (channel-version endpoint message))
         (minor (if version (second version) 0)))
    (multiple-value-bind (fact principal credential code)
        (and version (judge endpoint message minor))
      ;; Nobody is there to be answered any more. The view may be back on a newer channel
      ;; already, and must not lose it to this one.
      (if (not (channel-open-p (connection-channel connection)))
          (lost connection)
          (multiple-value-bind (view transport id any-id-p) (view-asked-for endpoint message credential)
            (multiple-value-bind (act reason text)
                (attach-verdict (endpoint-attach-policy endpoint)
                                (attach-facts (connection-run connection) version minor fact
                                              view transport principal))
              (flet ((attach ()
                       (if (eq act :return)
                           (bring-back connection transport message)
                           (attach-new connection message principal id any-id-p))))
                (cond ((eq act :refuse)
                       (refuse connection reason
                               :versions (and (eq reason :version) majors)
                               :text (if version
                                         text
                                         (format nil "this run speaks ~{~D~^, ~}" majors))))
                      (t (setf (connection-version connection) version
                               (connection-credential connection) credential)
                         (if code
                             (attach-paired connection code #'attach)
                             (attach)))))))))))

(defun view-asked-for (endpoint hello credential)
  "What the view of HELLO, which presented CREDENTIAL or none, is to ENDPOINT: the :VIEW fact of
the attach rules, and what is needed to act on it: the transport of an :OWN one; for a :NEW one
the id to ask for, or NIL, and whether another id will do when the run gave that one up."
  (let* ((run (wire-endpoint-run endpoint))
         (id (getf hello :view))
         (this-run-p (member (getf hello :run) (list nil (wire-endpoint-run-id endpoint))
                             :test #'equal))
         (known-p (and id (attached-view run id)))
         (transport (and this-run-p known-p (view-transport endpoint id))))
    (cond ((eq id :display) :display)
          (transport (if (member (transport-credential transport) (list nil credential))
                         (values :own transport)
                         :anothers))
          ((not known-p) (values :new nil id (not this-run-p)))
          (this-run-p :foreign)
          (t (values :new nil nil nil)))))

(defun paired-credential (connection code)
  "The token and the credential of a view that said CODE, a PAIRING-CODE. When the random
source fails the hello is refused, and NIL is returned: the run was not asked yet, so nothing
is attached and nothing is in the store. The code stays spent."
  (let ((issued-p nil))
    (unwind-protect
         (handler-case
             (multiple-value-prog1
                 (issue-credential (wire-endpoint-credentials (connection-endpoint connection))
                                   (code-name code)
                                   :principal (code-principal code) :life (code-life code))
               (setf issued-p t))
           ((or wire-credential-error secrets-protocol:secrets-error) () nil))
      (unless issued-p (refuse connection :denied)))))

(defun attach-paired (connection code attach)
  "Call ATTACH, which attaches the view of CONNECTION or refuses it, with the credential that
a view which said CODE is given. Its token goes to the welcome (see PAIRED-TOKEN) and nowhere
else. The credential stays only when a welcome told the token and the hello was not refused
after it. Whatever else happens, the store has no such credential, and it is dead."
  (multiple-value-bind (token credential) (paired-credential connection code)
    (when credential
      (setf (connection-credential connection) credential)
      (let ((told-p nil)
            (welcomed-p nil))
        (unwind-protect
             (progn
               (handler-bind ((welcome-wanted
                                (lambda (condition)
                                  ;; A program may pump another connection meanwhile.
                                  (when (eq (welcome-wanted-connection condition) connection)
                                    (setf told-p t)
                                    (use-value token condition)))))
                 (funcall attach))
               ;; A welcome that could not be written left by a condition. REFUSE takes the
               ;; credential away.
               (setf welcomed-p (and told-p
                                     (eq (connection-credential connection) credential))))
          (unless welcomed-p
            (drop-credential (wire-endpoint-credentials (connection-endpoint connection))
                             credential)))))))

(defun take-channel (connection transport hello)
  "TRANSPORT speaks over CONNECTION from now on."
  (let ((endpoint (connection-endpoint connection)))
    ;; WIRE-CONNECTION-CLOSE on another thread may have taken it off the list while its
    ;; hello was handled. It has a view now, and its end is still to be read.
    (bordeaux-threads:with-lock-held ((endpoint-lock endpoint))
      (pushnew connection (endpoint-connections endpoint))))
  (setf (connection-capabilities connection) (getf hello :capabilities)
        (connection-transport connection) transport
        (transport-connection transport) connection
        (transport-greeting transport) t))

(defun leave-channel (connection transport)
  "Undo TAKE-CHANNEL: the run did not take the view."
  (setf (connection-capabilities connection) '()
        (connection-transport connection) nil
        (transport-connection transport) nil
        (transport-greeting transport) nil))

(defun record-of (connection)
  "The whole record the run holds for the view of CONNECTION."
  (ui-protocol:ui-restoration (connection-run connection) (wire-connection-view connection)
                              :secrets t))

(defun say-restoration (connection)
  "Send the record the run holds for the view of CONNECTION, when it holds one and the
session is not over already."
  (when (and (listening-p connection) (not (session-over connection)))
    (let ((entries (ui-protocol:ui-restoration (connection-run connection)
                                               (wire-connection-view connection)))
          (transport (connection-transport connection)))
      (when entries
        (setf (connection-told connection) t
              (transport-told transport) (cons (or (transport-handed transport) 0)
                                               (record-of connection)))
        (say connection (list :type :restoration :entries entries))))))

(defun attach-new (connection hello principal id any-id-p)
  "A new view. ID: the one it asks for, or NIL. ANY-ID-P: another one will do when the run
gave ID up."
  (let* ((endpoint (connection-endpoint connection))
         (run (wire-endpoint-run endpoint))
         (transport (make-instance 'wire-transport
                                   :endpoint endpoint
                                   :claimed (and principal t)
                                   :peer (or principal (connection-credential connection))
                                   :credential (connection-credential connection))))
    (take-channel connection transport hello)
    (flet ((deny (reason &optional text)
             (leave-channel connection transport)
             (refuse connection reason :text text)))
      (handler-case
          (let ((view (apply #'ui-protocol:ui-attach-view run
                             :id id
                             :class (getf hello :class :full)
                             :root (getf hello :root)
                             :transport transport
                             (and principal (list :principal principal)))))
            (setf (transport-view transport) view)
            (remember transport)
            (say-restoration connection))
        (ui-protocol:ui-view-denied () (deny :denied))
        (ui-protocol:ui-unknown-view ()
          (if any-id-p
              (progn (leave-channel connection transport)
                (attach-new connection hello principal nil nil))
              (deny :denied "the run gave the view up, and its id is not used again")))
        ;; An id, a root or a principal that is none.
        (type-error () (deny :malformed "the hello asks for a view that cannot be"))))))

(defun owner-p (transport run principal)
  "True when PRINCIPAL, NIL for the run's default, is whom the view was attached for."
  (if (and principal (transport-claimed transport))
      (equal principal (ui-protocol:ui-view-principal run (transport-view transport)))
      (and (null principal) (not (transport-claimed transport)))))

(defconstant +no-commit+ -1
  "What UI-VIEW-BACK is told of a view that has no commit: no run made this one, so the answer is
the tree. Without a commit it would count from the last frame it handed over.")

(defun bring-back (connection transport hello)
  "The view of TRANSPORT returns on CONNECTION; a channel it still has is closed. It has the
commit it says, or else the one it acknowledged last. With neither it has nothing: what was
handed to it may never have been read."
  (let ((run (connection-run connection))
        (view (transport-view transport))
        (old (transport-connection transport))
        (commit (or (getf hello :commit) (transport-acked-commit transport))))
    (when (getf hello :commit) (note-told connection transport (getf hello :commit)))
    (when old (shut old))
    (when (eq (ui-protocol:ui-view-link run view) :connected)
      (ui-protocol:ui-view-away run view))
    (take-channel connection transport hello)
    (setf (transport-handed transport) commit)
    (handler-case (progn (ui-protocol:ui-view-back run view :commit (or commit +no-commit+))
                    (say-restoration connection))
      (ui-protocol:ui-view-denied ()
        (leave-channel connection transport)
        (refuse connection :denied)))))

;;; ---- The other messages ----

(defun refused-as-acked (event)
  (list :id (getf event :id) :status :refused :reason :acked))

(defun misplaced-p (transport event)
  "True when EVENT names a source that is no node its view was sent. The first judgement of an
event stays: the node of one that was applied may be gone when it is sent again."
  (let ((id (getf event :id))
        (source (getf event :source))
        (judged (transport-misplaced transport)))
    (multiple-value-bind (misplaced judged-p) (gethash id judged)
      (cond (judged-p misplaced)
            (source (setf (gethash id judged)
                          (not (gethash source (transport-nodes transport)))))))))

(defun refused-as-misplaced (event)
  (list :id (getf event :id) :status :refused :reason :gone
        :text "gone: the source is no node of this view"))

(defun without-source (event)
  "EVENT as an end before 1.2 says it, which has no such key."
  (loop for (key value) on event by #'cddr
        unless (eq key :source)
          collect key and collect value))

(defun explained (run view result)
  "RESULT with the run's explanation when it is a refusal. A current value with no wire form
is left out: NIL would say that the value is NIL."
  (if (eq (getf result :status) :refused)
      (append result
              (loop for (key value) on (ui-protocol:ui-explain run view (getf result :id))
                      by #'cddr
                    when (or (eq key :text) (and (eq key :current) (wire-form-p value)))
                      append (list key value)))
      result))

(defmethod handle-message ((connection wire-connection) (type (eql :events)) message)
  (let* ((run (connection-run connection))
         (transport (connection-transport connection))
         (view (transport-view transport))
         (events (if (speaks-minor-p connection 2)
                     (getf message :events)
                     (mapcar #'without-source (getf message :events))))
         ;; What the wire answers itself: (event . result).
         (answered (loop for event in events
                         for result = (cond ((<= (getf event :id) (transport-acked-results transport))
                                             (refused-as-acked event))
                                            ((misplaced-p transport event)
                                             (refused-as-misplaced event)))
                         when result
                           collect (cons event result))))
    (let ((results (let ((before (record-of connection)))
                     (prog1 (ui-protocol:ui-deliver
                             run view (remove-if (lambda (event) (assoc event answered :test #'eq)) events))
                       (note-own-writes connection before)))))
      (setf (transport-seen transport)
            (reduce #'max events :key (lambda (event) (getf event :id))
                                 :initial-value (transport-seen transport)))
      (say connection
           (list :type :results
                 :results (loop for event in events
                                collect (or (cdr (assoc event answered :test #'eq))
                                            (explained run view (pop results)))))))))

(defmethod handle-message ((connection wire-connection) (type (eql :ack)) message)
  (let ((transport (connection-transport connection))
        (commit (getf message :commit))
        (results (getf message :results)))
    ;; A commit the view was never handed is no acknowledgement.
    (when (and commit (transport-handed transport))
      (setf (transport-acked-commit transport)
            (max (or (transport-acked-commit transport) 0)
                 (min commit (transport-handed transport)))))
    (when (shiftf (connection-returning connection) nil)
      (note-bare connection))
    (when (transport-acked-commit transport)
      (note-told connection transport (transport-acked-commit transport)))
    (when results
      (setf (transport-acked-results transport)
            (max (transport-acked-results transport) results))
      (loop with judged = (transport-misplaced transport)
            for id being the hash-keys of judged
            when (<= id results)
              do (remhash id judged)))))

(defmethod handle-message ((connection wire-connection) (type (eql :resync)) message)
  (let ((run (connection-run connection))
        (transport (connection-transport connection))
        (commit (getf message :commit)))
    (multiple-value-bind (kind ops current)
        (ui-protocol:ui-resync run commit :view (transport-view transport))
      (hand-over transport run (transport-view transport) kind ops current commit))
    (note-bare connection)))

(defmacro peer-data ((connection message) &body body)
  "BODY gives the run what a peer sent. What the run rejects is answered, not signalled."
  `(handler-case (progn ,@body)
     ((or ui-protocol:ui-error type-error) ()
       (say ,connection (notice :malformed ,message)))))

(defun refuse-excess (connection message why)
  "Answer MESSAGE, of which something was not taken because of a limit: WHY."
  (let ((answer (notice :malformed message)))
    (setf (getf answer :text) why)
    (say connection answer)))

;;; ---- Facts ----

(defun refused-fact (connection name value)
  "Why the fact NAME with VALUE is not taken from the view of CONNECTION, or NIL. One may
always go."
  (let* ((endpoint (connection-endpoint connection))
         (facts (transport-facts (connection-transport connection)))
         (most (endpoint-max-facts endpoint))
         (size (endpoint-max-fact-size endpoint)))
    (cond ((null value) nil)
          ((and most (>= (hash-table-count facts) most)
                (not (nth-value 1 (gethash name facts))))
           (format nil "a view may have ~D facts" most))
          ((and size (> (length (json-protocol:encode (wire-value (list name value)))) size))
           (format nil "a fact may have ~D characters" size)))))

(defmethod handle-message ((connection wire-connection) (type (eql :facts)) message)
  (loop with run = (connection-run connection)
        with view = (wire-connection-view connection)
        with facts = (transport-facts (connection-transport connection))
        with why-not = nil
        for (name value) in (getf message :facts)
        for refusal = (refused-fact connection name value)
        do (cond (refusal (setf why-not refusal))
                 ;; A return says every fact again: what the run has costs it nothing.
                 ((and (connection-returning connection)
                       value (equal value (gethash name facts))))
                 (t (peer-data (connection message)
                      (ui-protocol:ui-set-view-fact run view name value)
                      (if value
                          (setf (gethash name facts) value)
                          (remhash name facts)))))
        finally (when why-not (refuse-excess connection message why-not))))

;;; ---- Restoration ----
;;;
;;; A view says its notes again on each return, so a note may be older than what the run holds:
;;; a hand-off or the program may have written the entry meanwhile. The run tells by what it
;;; took from the view last. Where another wrote, the run's entry stays and the view is told.

(defun noted-state (key-path entries)
  "The state of KEY-PATH in ENTRIES, or NIL."
  (cdr (assoc key-path entries :test #'equal)))

(defun others-entries (transport record)
  "The entries of RECORD that are not as the view of TRANSPORT left them."
  (remove-if (lambda (entry)
               (equal (rest entry) (cdr (gethash (first entry) (transport-taken transport)))))
             record))

(defun note-own-writes (connection before)
  "The events of the view changed its record, which was BEFORE: the new states are its own,
except where another had written."
  (loop with transport = (connection-transport connection)
        with others = (others-entries transport before)
        for (key-path . state) in (record-of connection)
        unless (or (assoc key-path others :test #'equal)
                   (equal state (noted-state key-path before)))
          do (setf (gethash key-path (transport-taken transport)) (cons state state))))

(defun note-told (connection transport commit)
  "The view has COMMIT. When that is of a frame after the record it was told last, it has that
record too: what it says of an entry nobody wrote since is newer."
  (destructuring-bind (&optional told-commit . told) (transport-told transport)
    (when (and told-commit (> commit told-commit))
      (setf (transport-told transport) nil)
      (loop with record = (ui-protocol:ui-restoration (connection-run connection)
                                                      (transport-view transport) :secrets t)
            for (key-path . state) in told
            when (equal state (noted-state key-path record))
              do (setf (gethash key-path (transport-taken transport)) (cons state state))))))

(defun sent-key-paths (connection)
  "The key paths of the nodes the view of CONNECTION has, reversed, as the keys of a table."
  (let* ((run (connection-run connection))
         (nodes (transport-nodes (connection-transport connection)))
         (above (rest (reverse (ui-protocol:ui-view-root run (wire-connection-view connection)))))
         (known (make-hash-table))
         (paths (make-hash-table :test #'equal)))
    (labels ((path (handle)
               (if (eql handle 0)
                   above
                   (or (gethash handle known)
                       (setf (gethash handle known)
                             (cons (ui-protocol:ui-handle-key run handle)
                                   (path (gethash handle nodes 0))))))))
      (loop for handle being the hash-keys of nodes
            do (setf (gethash (path handle) paths) t)))
    paths))

(defun within-limits (connection entries record)
  "What of ENTRIES, which the view said, goes into RECORD; the key paths of RECORD that make
room for it; and why the rest does not, or NIL. An entry RECORD has may always change or go. A
new one beyond the limit takes the place of the first whose node the view does not have. On a
return one that has no node itself takes no place and is no news: view and run may have
forgotten different ones."
  (let* ((endpoint (connection-endpoint connection))
         (most (endpoint-max-notes endpoint))
         (size (endpoint-max-note-size endpoint))
         ;; The keys are reversed: EQUAL's hash reads the first few elements of a list only.
         (held (make-hash-table :test #'equal))
         (named (make-hash-table :test #'equal))
         (nodes nil)
         (gone :unknown)
         (freed '())
         (why nil))
    (loop for (key-path) in record do (setf (gethash (reverse key-path) held) t))
    (loop for (key-path) in entries do (setf (gethash (reverse key-path) named) t))
    (labels ((there-p (path)
               (gethash path (or nodes (setf nodes (sent-key-paths connection)))))
             (free-one ()
               (when (eq gone :unknown)
                 (setf gone (loop for (key-path) in record
                                  for path = (reverse key-path)
                                  unless (or (gethash path named) (there-p path))
                                    collect key-path)))
               (when gone
                 (remhash (reverse (first gone)) held)
                 (push (pop gone) freed)))
             (taken-p (key-path state)
               (let ((path (reverse key-path)))
                 (cond ((null state) (remhash path held) t)
                       ((and size (> (length (json-protocol:encode (wire-value (cons key-path state))))
                                     size))
                        (setf why (format nil "a note may have ~D characters" size))
                        nil)
                       ((or (null most)
                            (gethash path held)
                            (< (hash-table-count held) most)
                            (and (or (there-p path) (not (connection-returning connection)))
                                 (free-one)))
                        (setf (gethash path held) t))
                       ((or (there-p path) (not (connection-returning connection)))
                        (setf why (format nil "a view may have ~D notes" most))
                        nil)))))
      (values (loop for entry in entries
                    when (taken-p (first entry) (rest entry))
                      collect entry)
              freed
              why))))

(defun trim-taken (transport record most)
  "Forget what the run took of entries RECORD has no more, when that is much: a view may name
new key paths without end."
  (let ((taken (transport-taken transport)))
    (when (and most (> (hash-table-count taken) (* 2 most)))
      (let ((held (make-hash-table :test #'equal)))
        (loop for (key-path) in record do (setf (gethash key-path held) t))
        (loop for key-path being the hash-keys of taken
              unless (gethash key-path held)
                do (remhash key-path taken))))))

(defun take-entries (connection entries replace &optional others)
  "Put ENTRIES, which the view said, into its record, as far as the limits of the endpoint let
them. OTHERS stay when REPLACE drops the rest. Returns why something was left out, or NIL."
  (multiple-value-bind (entries freed why)
      (within-limits connection entries (if replace others (record-of connection)))
    (ui-protocol:ui-report-restoration
     (connection-run connection) (wire-connection-view connection)
     (if replace
         (append entries
                 (remove-if (lambda (entry) (member (first entry) freed :test #'equal)) others))
         (append (mapcar #'list freed) entries))
     :replace replace)
    (let* ((transport (connection-transport connection))
           (taken (transport-taken transport))
           (record (record-of connection)))
      (dolist (key-path freed) (remhash key-path taken))
      (loop for (key-path . said) in entries
            do (if said
                   (setf (gethash key-path taken) (cons said (noted-state key-path record)))
                   (remhash key-path taken)))
      (trim-taken transport record (endpoint-max-notes (connection-endpoint connection))))
    why))

(defun take-on-return (connection entries replace)
  "TAKE-ENTRIES of what is news, with its value. The run's entry stays where another wrote it
since the view spoke last; a view that says otherwise is sent the record again. What the run
took once and holds no more stays gone."
  (let* ((transport (connection-transport connection))
         (record (record-of connection))
         (others (others-entries transport record)))
    (flet ((late-p (entry)
             (assoc (first entry) others :test #'equal))
           (gone-p (entry)
             (destructuring-bind (key-path . said) entry
               (and said
                    (null (noted-state key-path record))
                    (equal said (car (gethash key-path (transport-taken transport))))))))
      (prog1 (take-entries connection
                           (remove-if (lambda (entry) (or (late-p entry) (gone-p entry))) entries)
                           replace others)
        (when (some (lambda (entry)
                      (and (late-p entry)
                           (not (equal (rest entry) (noted-state (first entry) record)))))
                    entries)
          ;; The first record on a channel may have been written before the view spoke; a view
          ;; gives its notes up for a later one only.
          (unless (connection-told connection) (say-restoration connection))
          (say-restoration connection))))))

(defmethod handle-message ((connection wire-connection) (type (eql :restoration)) message)
  (destructuring-bind (&key entries replace &allow-other-keys) message
    (peer-data (connection message)
      (let ((why (if (connection-returning connection)
                     (take-on-return connection entries replace)
                     (take-entries connection entries replace))))
        (when why (refuse-excess connection message why))))))

;;; ---- Rectangles (wire 1.3) ----
;;;
;;; A view that reads slowly must not get rectangles that newer ones have replaced: one LAYOUT
;;; is on its way at a time, with a PING behind it. What comes until its PONG is merged.

(defun rectangles-p (object)
  "True for a list of (HANDLE LEFT TOP WIDTH HEIGHT), integers."
  (and (proper-list-p object)
       (every (lambda (row)
                (and (proper-list-p row) (= (length row) 5)
                     (every #'exactp row)
                     (destructuring-bind (handle left top width height) row
                       (declare (ignore left top))
                       (and (countp handle) (countp width) (countp height)))))
              object)))

(defun merged-rectangles (old new)
  "OLD without the rows of the handles in NEW, and then NEW."
  (if (null old)
      new
      (let ((replaced (make-hash-table)))
        (dolist (row new) (setf (gethash (first row) replaced) t))
        (append (remove-if (lambda (row) (gethash (first row) replaced)) old) new))))

(defun say-layout (connection)
  "Send the rectangles that wait, unless the peer has not read the last ones yet. A node the
view does not have any more needs none."
  (when (= (connection-layouts connection) (connection-layouts-read connection))
    (destructuring-bind (&optional commit . rows) (shiftf (connection-layout connection) nil)
      (let* ((nodes (transport-nodes (connection-transport connection)))
             (rectangles (loop for (handle . rectangle) in rows
                               when (gethash handle nodes) collect (list handle rectangle))))
        (when rectangles
          (say connection (list :type :layout :commit commit :rectangles rectangles))
          (say connection (list :type :ping :n (incf (connection-layouts connection)))))))))

(defun wire-send-layout (endpoint view commit rectangles)
  "UI thread: tell VIEW, a view id of ENDPOINT, where nodes go. RECTANGLES is a list of (HANDLE
LEFT TOP WIDTH HEIGHT), integers, relative to the node's container; COMMIT is that of the tree
they are for, which VIEW has been handed. Returns true when VIEW will be told. While it has not
read the last ones these wait, and a newer rectangle of a handle replaces the older one.

NIL when it will not: VIEW is away, is an end before wire 1.3, or has not yet said what it
reports on this channel. Then it is among the views AFTER-TURN is told of once it can be told,
and it needs every rectangle, not only those that are new."
  (check-type commit (integer 0))
  (check-type rectangles (satisfies rectangles-p) "a list of (handle left top width height)")
  (let* ((transport (view-transport endpoint view))
         (connection (and transport (transport-connection transport))))
    (when (and connection
               (listening-p connection)
               (not (connection-broken connection))
               (not (connection-returning connection))
               (speaks-minor-p connection 3)
               (not (session-over connection)))
      (setf (connection-layout connection)
            (cons commit (merged-rectangles (rest (connection-layout connection)) rectangles)))
      (say-layout connection)
      t)))

(defmethod handle-message ((connection wire-connection) (type (eql :bye)) message)
  (declare (ignore message))
  (setf (transport-parting (connection-transport connection)) t)
  (ui-protocol:ui-detach-view (connection-run connection) (wire-connection-view connection))
  (finish connection))

(defun pong (ping)
  (list :type :pong :n (getf ping :n)))

(defmethod handle-message ((connection wire-connection) (type (eql :ping)) message)
  (say connection (pong message)))

(defmethod handle-message ((connection wire-connection) (type (eql :pong)) message)
  "The answer to the ping behind a LAYOUT says that the peer has read that far."
  (when (and (equal (getf message :n) (connection-layouts connection))
             (plusp (connection-layouts connection)))
    (setf (connection-layouts-read connection) (connection-layouts connection))
    (say-layout connection)))

(defmethod handle-message ((connection wire-connection) (type (eql :error)) message)
  (declare (ignore message)))

;;; ---- Reading ----

(defun hear (channel &optional (timeout 0))
  "The next text of CHANNEL, NIL or :EOF. A channel that fails to read is at its end."
  (with-link (channel channel-receive :eof)
    (channel-receive channel :timeout timeout)))

(defun listening-p (connection)
  (not (or (eq (connection-state connection) :closed) (connection-closing connection))))

(defun take-text (connection text)
  "UI thread: handle TEXT, or :EOF, and answer."
  (when (listening-p connection)
    (if (eq text :eof)
        (lost connection)
        (progn (unless (end-session connection)
                 (let ((*answering* t)) (handle-text connection text)))
          (note-turn connection)
          (flush connection)))))

(defun drain (connection)
  "Handle every text that is there. Returns how many."
  (loop while (listening-p connection)
        for text = (hear (connection-channel connection))
        while text
        do (take-text connection text)
        count (stringp text)))

(defun refuse-orphan (connection)
  "The run is over: a connection that never said hello is told."
  (when (and (listening-p connection)
             (eq (connection-state connection) :handshake)
             (not (ui-protocol:ui-run-live-p (connection-run connection))))
    (refuse connection :ended)))

(defun wire-pump (connection)
  "UI thread. Send what CONNECTION has to say, handle every message that is there, send
the answers. Returns the number of messages handled. Nothing a peer sends signals."
  (end-session connection)
  (flush connection)
  (let ((count (drain connection)))
    (refuse-orphan connection)
    (end-turn (connection-endpoint connection))
    (flush connection)
    ;; A send that failed ended the channel: read it to its end.
    (if (connection-broken connection)
        (+ count (drain connection))
        count)))

(defun give-to-run (connection function)
  "Have the run of CONNECTION call FUNCTION on its own thread. False when the run is over. The
value of UI-RUN-ENQUEUE-CALL does not tell: it is NIL on a live run too."
  (let ((run (connection-run connection)))
    (when (ui-protocol:ui-run-live-p run)
      (ui-protocol:ui-run-enqueue-call run function)
      t)))

(defconstant +max-handed+ 64
  "The texts of one connection that may wait in the run's queue.")

(defconstant +max-handed-size+ 1048576
  "The characters after which no other text of a connection goes into the run's queue.")

(defun note-handed (connection count size)
  (bordeaux-threads:with-lock-held ((connection-lock connection))
    (incf (connection-handed connection) count)
    (incf (connection-handed-size connection) size)))

(defun run-has-room-p (connection)
  (bordeaux-threads:with-lock-held ((connection-lock connection))
    (and (< (connection-handed connection) +max-handed+)
         (< (connection-handed-size connection) +max-handed-size+))))

(defun hand-to-run (connection text)
  "Have the run handle TEXT, or :EOF. False when it is over. While the run is behind with
what CONNECTION said, this waits, and the channel holds the peer back."
  (let ((size (if (stringp text) (length text) 0)))
    (loop until (or (run-has-room-p connection)
                    (not (ui-protocol:ui-run-live-p (connection-run connection))))
          do (sleep 1/50))
    (note-handed connection 1 size)
    (give-to-run connection (lambda ()
                              (unwind-protect (take-text connection text)
                                (note-handed connection -1 (- size)))))))

(defun await-close (connection)
  "Return when the run's thread has closed CONNECTION, or when the run is over: it may end
with the call still in its queue."
  (loop until (or (eq (connection-state connection) :closed)
                  (not (ui-protocol:ui-run-live-p (connection-run connection))))
        do (sleep 1/20)))

(defun serve (connection)
  "The reader thread of CONNECTION. While the run lives its thread alone closes the
connection; afterwards nobody else uses it, and this thread does. Four times a second it
looks whether the session is over: a peer that says nothing would not make anybody ask."
  (loop until (eq (connection-state connection) :closed)
        do (let ((text (hear (connection-channel connection) 1/4)))
             (cond ((null text)
                    (if (and (session-over connection)
                             (give-to-run connection (lambda () (end-session connection))))
                        (await-close connection)
                        (refuse-orphan connection)))
                   ((hand-to-run connection text)
                    (when (eq text :eof) (await-close connection)))
                   ((eq text :eof) (shut connection))
                   (t (refuse-orphan connection))))))

(defun wire-serve (connection)
  "Start a thread that reads CONNECTION and hands each message to the run with
UI-RUN-ENQUEUE-CALL. What the run sends is written when it is made. For a run with a
loop; do not pump the connection too. A connection that is served already keeps its one
thread. Returns CONNECTION."
  (unless (bordeaux-threads:with-lock-held ((connection-lock connection))
            (shiftf (connection-served connection) t))
    (bordeaux-threads:make-thread (lambda () (serve connection)) :name "ui-wire reader"))
  connection)
