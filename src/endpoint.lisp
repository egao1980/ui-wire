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

(defgeneric wire-connection-state (connection)
  (:documentation "The state of CONNECTION: :HANDSHAKE, :ATTACHED or :CLOSED."))

(defgeneric wire-connection-capabilities (connection)
  (:documentation "The capabilities of the hello on CONNECTION: a plist with keyword keys in
name order."))

(defclass wire-endpoint ()
  ((run :initarg :run :reader wire-endpoint-run :documentation "The run it stands in front of.")
   (run-id :initarg :run-id :reader wire-endpoint-run-id
           :documentation "The run id, a string: what WELCOME tells and a returning view repeats.")
   (authenticate :initarg :authenticate :reader endpoint-authenticate)
   (versions :initarg :versions :reader endpoint-versions :documentation "The majors it speaks.")
   (program :initarg :program :reader endpoint-program)
   (max-message-size :initarg :max-message-size :reader endpoint-max-message-size
                     :documentation "The characters an inbound message may have, or NIL.")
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
           :documentation "True when a thread serves it: what is said is sent at once."))
  (:documentation "One channel to an endpoint, made by WIRE-ACCEPT."))

(defclass wire-transport (ui-protocol:ui-transport)
  ((endpoint :initarg :endpoint :reader transport-endpoint)
   (claimed :initarg :claimed :reader transport-claimed
            :documentation "False when the view was attached with no principal: the run's default.")
   (view :initform nil :accessor transport-view)
   (connection :initform nil :accessor transport-connection
               :documentation "The channel the view has now, or NIL.")
   (greeting :initform nil :accessor transport-greeting
             :documentation "True until WELCOME is said on the connection.")
   (handed :initform nil :accessor transport-handed
           :documentation "The commit of the last frame handed to the view: the next FROM.")
   (seen :initform 0 :accessor transport-seen :documentation "The highest event id judged.")
   (rules :initform :none :accessor transport-rules
          :documentation "The offline table the view was sent last.")
   (acked-commit :initform nil :accessor transport-acked-commit)
   (acked-results :initform 0 :accessor transport-acked-results)
   (parting :initform nil :accessor transport-parting
            :documentation "True when the view is told no more: it said bye, or the run ended."))
  (:documentation "The ui-protocol transport of one view on the wire. One per view id, kept
across channels."))

;;; ---- Making ----

(defun fresh-run-id ()
  "A run id no other run has, in this process or in another."
  (format nil "run-~(~36R~)" (random (expt 2 96) (make-random-state t))))

(defun make-wire-endpoint (run &key run-id authenticate (versions '(1))
                                 (admission-rules (wire-admission-rules))
                                 (max-message-size *max-message-size*))
  "The run end of the wire for RUN.

RUN-ID: a string that names this run to a view that returns; the default is unique.
AUTHENTICATE: a function of the hello's plist. It returns a principal (kind name), a
name (a person), T (accepted, the run's default principal) or NIL (refused, reason
token). Without it the hello's own claim is taken: right in one process or on
loopback, never on a network. VERSIONS: the majors it speaks. ADMISSION-RULES: see
WIRE-ADMISSION-RULES. MAX-MESSAGE-SIZE: the characters an inbound message may have, NIL
for any number; a longer one is malformed and is not decoded."
  (check-type run-id (or null string))
  (check-type max-message-size size-limit)
  (make-instance 'wire-endpoint :run run
                                :run-id (or run-id (fresh-run-id))
                                :authenticate authenticate
                                :versions versions
                                :program (admission-program :run admission-rules)
                                :max-message-size max-message-size))

(defun wire-endpoint-authenticated-p (endpoint)
  "True when ENDPOINT was made with :AUTHENTICATE, so that no hello is taken at its own
word. A listener that others can reach asks this."
  (and (endpoint-authenticate endpoint) t))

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
  (endpoint-max-message-size (connection-endpoint connection)))

(defun hang-up (channel)
  "Close CHANNEL. A channel that fails to close is as good as closed."
  (handler-case (channel-close channel)
    (error () nil))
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

(defun send-outbox (connection)
  "Send what waits, in order. False when a send failed."
  (bordeaux-threads:with-lock-held ((connection-lock connection))
    (let ((texts (reverse (connection-outbox connection))))
      (setf (connection-outbox connection) '())
      (handler-case (dolist (text texts t)
                      (channel-send (connection-channel connection) text))
        (error () nil)))))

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

(defparameter *refusals*
  '((:version . "no version in common")
    (:denied . "the run does not admit this view")
    (:token . "not accepted")
    (:ended . "the run has ended")
    (:malformed . "no message")
    (:not-attached . "say hello first"))
  "The text of each reason of a refusal. None repeats what the peer sent.")

(defun refuse (connection reason &key versions text)
  "Answer with REFUSED and close CONNECTION."
  (say connection
       (list :type :refused :reason reason :versions versions
             :text (format nil "~A: ~A" (wire-name reason)
                           (or text (cdr (assoc reason *refusals*)) "refused"))))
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

(defun greet (transport run view)
  "Say WELCOME, once per channel, before anything else of VIEW."
  (when (shiftf (transport-greeting transport) nil)
    (let ((connection (transport-connection transport)))
      (setf (transport-view transport) view
            (connection-state connection) :attached)
      (say connection
           (list :type :welcome
                 :version (connection-version connection)
                 :run (wire-endpoint-run-id (transport-endpoint transport))
                 :view view
                 :class (getf (attached-view run view) :class)
                 :commit (ui-protocol:ui-run-commit run)
                 :root (ui-protocol:ui-view-root run view))))))

(defun frame-keys (run ops)
  "(handle key) for each create of OPS, in order."
  (loop for (kind handle) in ops
        when (eq kind :create)
          collect (list handle (ui-protocol:ui-handle-key run handle))))

(defun hand-over (transport run view kind ops commit &optional (from (transport-handed transport)))
  "Put the frame (KIND OPS COMMIT) of VIEW, whose ops start after the commit FROM, on its
channel. HANDED and RULES change only when the frame is really on its way, so a frame that
has no wire form leaves a gap the view sees."
  (let ((connection (transport-connection transport))
        (table (if (eq kind :end) nil (ui-protocol:ui-view-offline-rules run view))))
    (when (and connection (not (connection-broken connection)))
      (say connection
           (append (list :type :frame :kind kind :commit commit :ops ops
                         :seen (transport-seen transport)
                         :from (if (eq kind :tree) nil from)
                         :keys (frame-keys run ops))
                   (when (or (eq kind :tree)
                             (and (eq kind :ops) (not (equal table (transport-rules transport)))))
                     (list :rules table))))
      (setf (transport-handed transport) commit)
      (unless (eq kind :end) (setf (transport-rules transport) table)))))

(defun part (transport reason)
  "Tell the view it is given up on, unless it knows, close its channel and forget it."
  (let ((connection (transport-connection transport)))
    (unless (shiftf (transport-parting transport) t)
      (when connection
        (say connection (list :type :link :link :detached :reason reason))))
    (forget transport)
    (when connection (finish connection))))

(defmethod ui-protocol:transport-frame ((transport wire-transport) run view kind ops commit)
  (greet transport run view)
  (hand-over transport run view kind ops commit)
  (when (eq kind :end) (part transport :ended)))

(defmethod ui-protocol:transport-link ((transport wire-transport) run view link)
  (ecase link
    (:connected (greet transport run view))
    (:away nil)
    (:detached (part transport :closed))))

;;; ---- Hello ----

(defun common-version (endpoint majors)
  "The highest version both ends speak, (major minor), or NIL."
  (let ((common (intersection majors (endpoint-versions endpoint))))
    (when common
      (let ((major (reduce #'max common)))
        (or (find major (wire-versions) :key #'first) (list major 0))))))

(defun authenticated (endpoint hello)
  "The principal of HELLO, (kind name) or NIL for the run's default, and whether HELLO is
accepted, as two values."
  (let* ((authenticate (endpoint-authenticate endpoint))
         (answer (if authenticate
                     (funcall authenticate hello)
                     (getf hello :principal t))))
    (values (cond ((eq answer t) nil)
                  ((stringp answer) (list :person answer))
                  (t answer))
            (and answer t))))

(defmethod handle-message ((connection wire-connection) (type (eql :hello)) message)
  (let* ((endpoint (connection-endpoint connection))
         (version (common-version endpoint (getf message :versions))))
    (multiple-value-bind (principal accepted-p)
        (if version (authenticated endpoint message) (values nil nil))
      (cond ((null version)
             (refuse connection :version
                     :versions (endpoint-versions endpoint)
                     :text (format nil "this run speaks ~{~D~^, ~}" (endpoint-versions endpoint))))
            ((not accepted-p) (refuse connection :token))
            ((not (ui-protocol:ui-run-live-p (connection-run connection)))
             (refuse connection :ended))
            ;; Nobody is there to be answered any more. The view may be back on a newer
            ;; channel already, and must not lose it to this one.
            ((not (channel-open-p (connection-channel connection))) (lost connection))
            ;; The run names its own display so, though UI-VIEWS does not list it. A peer
            ;; with that id would read and write the display's restoration record.
            ((eq (getf message :view) :display)
             (refuse connection :denied :text "the view is not one of this wire"))
            (t (setf (connection-version connection) version)
               (admit connection message principal))))))

(defun admit (connection hello principal)
  "Attach the view of an accepted HELLO, or bring it back."
  (let* ((endpoint (connection-endpoint connection))
         (run (wire-endpoint-run endpoint))
         (id (getf hello :view))
         (this-run-p (member (getf hello :run) (list nil (wire-endpoint-run-id endpoint))
                             :test #'equal))
         (known-p (and id (attached-view run id)))
         (transport (and this-run-p known-p (view-transport endpoint id))))
    (cond (transport (bring-back connection transport hello principal))
          ((not known-p) (attach-new connection hello principal id (not this-run-p)))
          (this-run-p (refuse connection :denied :text "the view is not one of this wire"))
          (t (attach-new connection hello principal nil nil)))))

(defun take-channel (connection transport hello)
  "TRANSPORT speaks over CONNECTION from now on."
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

(defun say-restoration (connection)
  "Send the record the run holds for the view of CONNECTION, when it holds one."
  (let ((entries (ui-protocol:ui-restoration (connection-run connection)
                                             (wire-connection-view connection))))
    (when entries (say connection (list :type :restoration :entries entries)))))

(defun attach-new (connection hello principal id any-id-p)
  "A new view. ID: the one it asks for, or NIL. ANY-ID-P: another one will do when the run
gave ID up."
  (let* ((endpoint (connection-endpoint connection))
         (run (wire-endpoint-run endpoint))
         (transport (make-instance 'wire-transport :endpoint endpoint
                                                   :claimed (and principal t))))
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

(defun bring-back (connection transport hello principal)
  "The view of TRANSPORT returns on CONNECTION; a channel it still has is closed."
  (let ((run (connection-run connection))
        (view (transport-view transport)))
    (if (not (owner-p transport run principal))
        (refuse connection :denied :text "the view belongs to another principal")
        (let ((old (transport-connection transport))
              (commit (or (getf hello :commit)
                          (transport-acked-commit transport)
                          (transport-handed transport))))
          (when old (shut old))
          (when (eq (ui-protocol:ui-view-link run view) :connected)
            (ui-protocol:ui-view-away run view))
          (take-channel connection transport hello)
          (setf (transport-handed transport) commit)
          (handler-case (progn (ui-protocol:ui-view-back run view :commit commit)
                               (say-restoration connection))
            (ui-protocol:ui-view-denied ()
              (leave-channel connection transport)
              (refuse connection :denied)))))))

;;; ---- The other messages ----

(defun refused-as-acked (event)
  (list :id (getf event :id) :status :refused :reason :acked))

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
         (events (getf message :events)))
    (flet ((acked-p (event)
             (<= (getf event :id) (transport-acked-results transport))))
      (let ((results (ui-protocol:ui-deliver run view (remove-if #'acked-p events))))
        (setf (transport-seen transport)
              (reduce #'max events :key (lambda (event) (getf event :id))
                                   :initial-value (transport-seen transport)))
        (say connection
             (list :type :results
                   :results (loop for event in events
                                  collect (if (acked-p event)
                                              (refused-as-acked event)
                                              (explained run view (pop results))))))))))

(defmethod handle-message ((connection wire-connection) (type (eql :ack)) message)
  (let ((transport (connection-transport connection))
        (commit (getf message :commit))
        (results (getf message :results)))
    ;; A commit the view was never handed is no acknowledgement.
    (when (and commit (transport-handed transport))
      (setf (transport-acked-commit transport)
            (max (or (transport-acked-commit transport) 0)
                 (min commit (transport-handed transport)))))
    (when results
      (setf (transport-acked-results transport)
            (max (transport-acked-results transport) results)))))

(defmethod handle-message ((connection wire-connection) (type (eql :resync)) message)
  (let ((run (connection-run connection))
        (transport (connection-transport connection))
        (commit (getf message :commit)))
    (multiple-value-bind (kind ops current)
        (ui-protocol:ui-resync run commit :view (transport-view transport))
      (hand-over transport run (transport-view transport) kind ops current commit))))

(defmacro peer-data ((connection message) &body body)
  "BODY gives the run what a peer sent. What the run rejects is answered, not signalled."
  `(handler-case (progn ,@body)
     ((or ui-protocol:ui-error type-error) ()
       (say ,connection (notice :malformed ,message)))))

(defmethod handle-message ((connection wire-connection) (type (eql :facts)) message)
  (loop with run = (connection-run connection)
        with view = (wire-connection-view connection)
        for (name value) in (getf message :facts)
        do (peer-data (connection message)
             (ui-protocol:ui-set-view-fact run view name value))))

(defmethod handle-message ((connection wire-connection) (type (eql :restoration)) message)
  (peer-data (connection message)
    (ui-protocol:ui-report-restoration (connection-run connection)
                                       (wire-connection-view connection)
                                       (getf message :entries)
                                       :replace (getf message :replace))))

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
  (declare (ignore message)))

(defmethod handle-message ((connection wire-connection) (type (eql :error)) message)
  (declare (ignore message)))

;;; ---- Reading ----

(defun hear (channel &optional (timeout 0))
  "The next text of CHANNEL, NIL or :EOF. A channel that fails to read is at its end."
  (handler-case (channel-receive channel :timeout timeout)
    (error () :eof)))

(defun listening-p (connection)
  (not (or (eq (connection-state connection) :closed) (connection-closing connection))))

(defun take-text (connection text)
  "UI thread: handle TEXT, or :EOF, and answer."
  (when (listening-p connection)
    (if (eq text :eof)
        (lost connection)
        (progn (let ((*answering* t)) (handle-text connection text))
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
  (flush connection)
  (let ((count (drain connection)))
    (refuse-orphan connection)
    (flush connection)
    ;; A send that failed ended the channel: read it to its end.
    (if (connection-broken connection)
        (+ count (drain connection))
        count)))

(defun give-to-run (connection text)
  "Have the run handle TEXT, or :EOF, on its own thread. False when the run is over. The
value of UI-RUN-ENQUEUE-CALL does not tell: it is NIL on a live run too."
  (let ((run (connection-run connection)))
    (when (ui-protocol:ui-run-live-p run)
      (ui-protocol:ui-run-enqueue-call run (lambda () (take-text connection text)))
      t)))

(defun await-close (connection)
  "Return when the run's thread has closed CONNECTION, or when the run is over: it may end
with the call still in its queue."
  (loop until (or (eq (connection-state connection) :closed)
                  (not (ui-protocol:ui-run-live-p (connection-run connection))))
        do (sleep 1/20)))

(defun serve (connection)
  "The reader thread of CONNECTION. While the run lives its thread alone closes the
connection; afterwards nobody else uses it, and this thread does."
  (loop until (eq (connection-state connection) :closed)
        do (let ((text (hear (connection-channel connection) 1/4)))
             (cond ((null text) (refuse-orphan connection))
                   ((give-to-run connection text)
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
