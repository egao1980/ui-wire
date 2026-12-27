(in-package #:ui-wire)

;;; The view end: the reference view, written once in Lisp. It uses the wire only.
;;; The ten rules it follows are in the UW contract, The view end; a comment names
;;; the rule where it is kept.

(defstruct (event (:constructor make-event (id commit handle name payload prop path class)))
  "An event the user made. PROP: the prop whose value it reports, or NIL. PATH and CLASS
are its node's when it was made: a new run finds the node by them. SOURCE: the handle of the
node a drop drags, or NIL, with its path and class."
  id commit handle name payload prop path class source source-path source-class
  (status :sent :type (member :sent :waiting :answered))
  (queued nil))

(defgeneric wire-view-id (view)
  (:documentation "The id of VIEW: the one it asked for, then the one the run gave; or NIL."))

(defgeneric wire-view-link (view)
  (:documentation "The link of VIEW: :AWAY, :CONNECTING, :CONNECTED or :DETACHED."))

(defgeneric wire-view-commit (view)
  (:documentation "The commit of the last frame VIEW applied, or NIL."))

(defgeneric wire-view-run-id (view)
  (:documentation "The run id of the last WELCOME, or NIL."))

(defgeneric wire-view-version (view)
  (:documentation "The version (major minor) of the last WELCOME, or NIL."))

(defgeneric wire-view-restoration (view)
  (:documentation "The restoration record the run sent last, ((key-path . state) ...), or NIL."))

(defgeneric wire-view-refusal (view)
  (:documentation "The last REFUSED message as a plist, or NIL."))

(defgeneric wire-view-credential-life (view)
  (:documentation "The seconds the credential of a pairing lives, counted from the WELCOME that
gave it; NIL when none did, or when it does not expire."))

(defgeneric wire-view-detach-reason (view)
  (:documentation "The reason of the LINK DETACHED that ended the last session, a keyword
such as :CLOSED, :EXPIRED or :REVOKED; or NIL."))

(defgeneric wire-view-assets (view)
  (:documentation "The assets the last WELCOME told, (name . url) each. An entry whose URL is
not http or https with a host, or has a user, a query, a fragment or a step up, is left out."))

;;; ---- What a view does not tell ----

(defstruct (secret (:constructor hide (text)) (:copier nil) (:predicate nil))
  "A token or a pairing code. No printer shows its text."
  (text "" :type string :read-only t))

(defmethod print-object ((secret secret) stream)
  (print-unreadable-object (secret stream :type t)))

(defun secret-of (datum)
  "DATUM, a string or NIL, kept as a SECRET or NIL. The report does not repeat it."
  (loop until (typep datum '(or null string))
        do (setf datum (restart-case (error 'wire-credential-error
                                            :reason :not-a-string
                                            :text "a token and a pairing code are strings")
                         (use-value (other)
                           :report "Use a string, or NIL for none."
                           other)))
        finally (return (and datum (hide datum)))))

(defclass wire-view ()
  ((id :initarg :id :accessor view-id :reader wire-view-id
       :documentation "The view id: the one asked for, then the one the run gave.")
   (class :initarg :class :reader view-class)
   (root :initarg :root :reader view-root)
   (principal :initarg :principal :reader view-principal)
   (token :initarg :token :accessor view-token
          :documentation "The token of the next hello, a SECRET, or NIL.")
   (minor :initarg :minor :reader view-minor
          :documentation "The minor its hello says; 0 is not said.")
   (code :initarg :code :accessor view-code
         :documentation "The pairing code, a SECRET, until it is answered or its channel is gone.")
   (asked-to-pair :initform nil :accessor view-asked-to-pair
                  :documentation "True from a hello with a code to its answer.")
   (credential-life :initform nil :accessor view-credential-life :reader wire-view-credential-life)
   (detach-reason :initform nil :accessor view-detach-reason :reader wire-view-detach-reason)
   (assets :initform '() :accessor view-assets :reader wire-view-assets)
   (ancestors :initform (make-hash-table :test #'equal) :reader view-ancestors
              :documentation "The ancestors of each class a frame told them of; all are strings.")
   (versions :initarg :versions :accessor view-versions)
   (capabilities :initarg :capabilities :reader view-capabilities)
   (reports :initarg :reports :reader view-reports)
   (program :initarg :program :reader end-program)
   (max-message-size :initarg :max-message-size :reader end-limit
                     :documentation "The characters an inbound message may have, or NIL.")
   (channel :initform nil :accessor view-channel)
   (link :initform :away :accessor view-link :reader wire-view-link :reader end-state
         :documentation ":AWAY, :CONNECTING, :CONNECTED or :DETACHED.")
   (commit :initform nil :accessor view-commit :reader wire-view-commit
           :documentation "The commit of the last frame applied, or NIL.")
   (run-id :initform nil :accessor view-run-id :reader wire-view-run-id
           :documentation "The run id of the last WELCOME, or NIL.")
   (version :initform nil :accessor view-version :reader wire-view-version
            :documentation "The version (major minor) of the last WELCOME, or NIL.")
   (tree :initform (make-instance 'view-tree) :accessor view-tree)
   (rules :initform '() :accessor view-rules)
   (frames :initform '() :accessor view-frames :documentation "Newest first.")
   (events :initform '() :accessor view-events
           :documentation "The events without a result, newest first.")
   (history :initform (make-hash-table) :reader view-history
            :documentation "Every event by its id: one can be sent again after its result.")
   (results :initform '() :accessor view-results :documentation "Newest first.")
   (settled :initform 0 :accessor view-settled
            :documentation "Every event up to this id has a result.")
   (facts :initform '() :accessor view-facts
          :documentation "(name value serial), the last report of each name; the value of a
withdrawn fact is NIL.")
   (max-facts :initarg :max-facts :reader view-max-facts
              :documentation "The names FACTS may have, or NIL.")
   (reported :initform 0 :accessor view-reported
             :documentation "The serial of the last fact or note.")
   (notes :initform '() :accessor view-notes
          :documentation "(key-path state serial), the last note of each key path.")
   (max-notes :initarg :max-notes :reader view-max-notes
              :documentation "The key paths NOTES may have, or NIL.")
   (replayed :initform 0 :accessor view-replayed
             :documentation "The serial of the last report that REPLAY said on this channel.")
   (told :initform nil :accessor view-told
         :documentation "True once the run sent a restoration record on this channel.")
   (restoration :initform '() :accessor view-restoration :reader wire-view-restoration
                :documentation "The restoration record the run sent last.")
   (refusal :initform nil :accessor view-refusal :reader wire-view-refusal
            :documentation "The last REFUSED message, a plist, or NIL.")
   (synced :initform nil :accessor view-synced
           :documentation "True once a frame was applied on this channel: what waited is sent.")
   (moved :initform nil :accessor view-moved
          :documentation "True from the WELCOME of a new run to its first tree.")
   (asked :initform nil :accessor view-asked :documentation "True while a RESYNC is not answered.")
   (news :initform nil :accessor view-news :documentation "True when there is something to ack.")
   (refused :initform nil :accessor view-refused
            :documentation "True until the refusal is signalled."))
  (:documentation "The view end of the wire, made by MAKE-WIRE-VIEW."))

(defmethod print-object ((view wire-view) stream)
  (print-unreadable-object (view stream :type t :identity t)
    (format stream "~S ~(~A~)" (wire-view-id view) (wire-view-link view))))

(defun make-wire-view (&key id (class :full) root principal token pairing
                         (minor (if pairing 1 0)) (versions '(1)) capabilities
                         reports (admission-rules (wire-admission-rules))
                         (max-message-size *max-message-size*)
                         (max-facts 1024)
                         (max-notes 1024))
  "A view that speaks the wire, link :AWAY until WIRE-VIEW-CONNECT.

ID, CLASS, ROOT, PRINCIPAL, TOKEN, VERSIONS (majors) and CAPABILITIES (a plist) go into
its hello. REPORTS: which prop an event reports the new value of, so that the view shows it
at once. T: what ui-protocol says of the node's class (UI-REPORTED-PROPS), as every backend
does. A list of rows, the first that fits: (CLASS EVENT PROP) for the nodes of one class,
(EVENT . PROP) for those of any, as (:CHANGE . :VALUE). A function of the class and the event
that returns the prop or NIL. NIL, the default: none. The tree then holds what the user
entered, in a secret field too: it is the user's side. ADMISSION-RULES: see
WIRE-ADMISSION-RULES.
MAX-MESSAGE-SIZE: the characters an inbound message may have, NIL for any number; a longer
one is malformed and is not decoded.
MAX-FACTS, MAX-NOTES: the facts (WIRE-VIEW-SET-FACT) and the notes (WIRE-VIEW-NOTE) it keeps
to say again on a return, NIL for any number. Beyond that the one reported longest ago is no
longer kept: it is lost when the link broke before the run read it.

MINOR: 0, the default without PAIRING, makes it an end of wire 1.0. 1: one of 1.1, which is
told that its credential is :EXPIRED or :REVOKED. 2: one of 1.2, which is told the assets
(WIRE-VIEW-ASSET-URL), says the source of a drop (WIRE-VIEW-DROP) and, when CAPABILITIES
have a :CATALOG, a list of the classes it knows as \"ui-protocol:button\", is told what any
other class is a kind of (WIRE-VIEW-CLASS-ANCESTORS). 3: one of 1.3, which is told where the
run puts nodes (WIRE-VIEW-RECTANGLE).

PAIRING: a pairing code as the person typed it; the minor is 1 at least. The first hello says
it and names no ID and no TOKEN; the credential of the welcome is the view's token from then
on (WIRE-VIEW-TOKEN). A code is said on one channel only: a view whose channel drops before
the answer has neither code nor token.

A TOKEN or a PAIRING that is no string signals WIRE-CREDENTIAL-ERROR, reason :NOT-A-STRING,
with the restart USE-VALUE."
  (check-type max-message-size size-limit)
  (check-type max-facts size-limit)
  (check-type max-notes size-limit)
  (check-type minor (integer 0 3))
  (check-type reports (satisfies reports-p)
              "T, a function, or a list of (CLASS EVENT PROP) and (EVENT . PROP) rows")
  (let ((code (secret-of pairing)))
    (make-instance 'wire-view :id id :class class :root root :principal principal
                              :token (secret-of token) :code code
                              :minor (if code (max minor 1) minor)
                              :versions versions :capabilities capabilities :reports reports
                              :program (admission-program :view admission-rules)
                              :max-message-size max-message-size
                              :max-facts max-facts :max-notes max-notes)))

(defun wire-view-token (view)
  "The token the next hello of VIEW says, or NIL: the one it was made with, or the credential
of its pairing. It is the program's to keep: not on a command line, in a URL or in a log."
  (let ((token (view-token view)))
    (and token (secret-text token))))

;;; ---- What the view shows ----

(defun wire-view-tree (view)
  "The view's own tree, ((class key props children) ...), as STACK-UI-HEADLESS:UI-SNAPSHOT."
  (snapshot (tree-root (view-tree view))))

(defun wire-view-rules (view)
  "The offline table the run sent last, ((handle event rule) ...)."
  (copy-tree (view-rules view)))

(defun wire-view-asset-url (view name)
  "The URL of the asset NAME, or NIL: the run told none, and there is nowhere else to ask."
  (cdr (assoc name (wire-view-assets view) :test #'equal)))

(defun wire-view-class-ancestors (view class)
  "The classes above CLASS, a class name or its wire name \"package:name\", nearest first, as
the run told them, strings; and whether it told them. It does for a class it has sent that is
not in the :CATALOG of the view's capabilities."
  (multiple-value-bind (ancestors told-p)
      (gethash (if (stringp class) class (symbol-text class)) (view-ancestors view))
    (values (copy-list ancestors) told-p)))

(defun wire-view-rectangle (view key-path)
  "Where the run puts the node at KEY-PATH in its container, (left top width height), or NIL:
nobody said, or VIEW has no such node. A fresh list of integers."
  (let ((node (node-at (view-tree view) key-path)))
    (and node (copy-list (node-rectangle node)))))

(defun wire-view-frames (view &key clear)
  "The frames applied, oldest first, (kind ops commit) each. CLEAR: and forget them."
  (prog1 (reverse (view-frames view))
    (when clear (setf (view-frames view) '()))))

(defun wire-view-results (view &key clear)
  "The results taken, oldest first, a plist each. CLEAR: and forget them."
  (prog1 (reverse (view-results view))
    (when clear (setf (view-results view) '()))))

(defun events-of-status (view &rest statuses)
  "The events of VIEW without a result in one of STATUSES, in the order of their ids."
  (reverse (remove-if-not (lambda (event) (member (event-status event) statuses))
                          (view-events view))))

(defun told-minor-p (view minor)
  "True when the last WELCOME of VIEW was of MINOR of wire 1 or of a later one."
  (>= (or (second (wire-view-version view)) 0) minor))

(defun event-message (view event)
  "EVENT as the plist that goes on the wire. A run before 1.2 is told no source."
  (append (list :id (event-id event))
          (when (event-commit event) (list :commit (event-commit event)))
          (list :handle (event-handle event) :event (event-name event))
          (when (event-payload event) (list :payload (event-payload event)))
          (when (event-queued event) (list :queued t))
          (when (and (event-source event) (told-minor-p view 2)) (list :source (event-source event)))))

(defun wire-view-outbox (view)
  "The events that wait for the link, in order, a plist each."
  (mapcar (lambda (event) (event-message view event)) (events-of-status view :waiting)))

;;; ---- Sending ----

(defun send-text (view text)
  "True when TEXT went out. A send that fails ends the channel."
  (let ((channel (view-channel view)))
    (and channel
         (or (with-link (channel channel-send nil)
               (channel-send channel text)
               t)
             (hang-up channel)))))

(defmethod say ((view wire-view) message)
  (send-text view (encode-message message)))

(defun go-away (view)
  "The channel is gone (rule 5). The tree stays. A detached view stays detached."
  (let ((channel (shiftf (view-channel view) nil)))
    (when channel (hang-up channel)))
  (unless (eq (wire-view-link view) :detached)
    (setf (view-link view) :away))
  (setf (view-synced view) nil
        (view-asked view) nil))

(defun live-p (view)
  "True when what the user does can be sent now. A channel found closed: the view is away."
  (let ((channel (view-channel view)))
    (when (and channel (not (channel-open-p channel))) (go-away view))
    (and (eq (wire-view-link view) :connected) (view-synced view))))

(defun say-now (view text)
  "Send TEXT when VIEW is live. False, and away, when it could not be sent."
  (and (live-p view)
       (or (send-text view text)
           (progn (go-away view) nil))))

(defun check-attached (view)
  (when (eq (wire-view-link view) :detached)
    (error 'wire-error :reason :detached :text "the view is given up on")))

(defun say-hello (view)
  "A hello with a code names no token, view, run or commit: the code decides alone."
  (let ((code (view-code view)))
    (setf (view-link view) :connecting
          (view-detach-reason view) nil
          (view-asked-to-pair view) (and code t))
    (when code (setf (view-token view) nil))
    (unless (say view (append (list :type :hello
                                    :versions (view-versions view)
                                    :class (view-class view)
                                    :root (view-root view)
                                    :principal (view-principal view)
                                    :capabilities (view-capabilities view)
                                    :minor (and (plusp (view-minor view)) (view-minor view)))
                              (if code
                                  (list :pairing (secret-text code))
                                  (list :view (wire-view-id view)
                                        :commit (wire-view-commit view)
                                        :run (wire-view-run-id view)
                                        :token (wire-view-token view)))))
      (go-away view))))

(defun forget-code (view)
  "The code of VIEW is answered, or was said on a channel that is gone: it may be spent."
  (setf (view-code view) nil
        (view-asked-to-pair view) nil))

(defun wire-view-connect (view channel)
  "Say hello on CHANNEL, with the id, the commit and the run id VIEW has; link :CONNECTING.
A channel it still had is closed. A detached view signals WIRE-ERROR, reason :DETACHED.
The pairing code of a view goes on its first channel only."
  (check-attached view)
  (go-away view)
  (when (view-asked-to-pair view) (forget-code view))
  (setf (view-channel view) channel
        (view-told view) nil)
  (say-hello view)
  view)

;;; ---- The user ----

(defun offline-rule (view handle event)
  "What the table says of EVENT on HANDLE while the view is away; no row: :QUEUE."
  (or (third (find-if (lambda (row) (and (eql (first row) handle) (eq (second row) event)))
                      (view-rules view)))
      :queue))

(defun keep-event (view node event status)
  "EVENT has its id: VIEW shows the value it reports."
  (setf (event-status event) status
        (gethash (event-id event) (view-history view)) event)
  (push event (view-events view))
  (when (event-prop event)
    (set-prop node (event-prop event) (first (event-payload event))))
  (list :id (event-id event) :status (if (eq status :waiting) :queued status)))

(defun reports-p (object)
  "True when OBJECT is a :REPORTS of MAKE-WIRE-VIEW."
  (flet ((row-p (row)
           (and (consp row)
                (symbolp (car row))
                (if (consp (cdr row))
                    (and (null (cdr (last row))) (= (length row) 3) (every #'symbolp row))
                    (and (cdr row) (symbolp (cdr row)))))))
    (or (eq object t)
        (functionp object)
        (and (listp object) (null (cdr (last object))) (every #'row-p object)))))

(defun reported-prop (view class event)
  "The prop whose new value EVENT of a node of CLASS reports, or NIL."
  (let ((reports (view-reports view)))
    (cond ((eq reports t) (second (assoc event (ui-protocol:ui-reported-props class))))
          ((functionp reports) (funcall reports class event))
          (t (loop for (first . rest) in reports
                   when (if (consp rest)
                            (and (eq first class) (eq (first rest) event))
                            (eq first event))
                     return (if (consp rest) (second rest) rest))))))

(defun node-there (view key-path)
  "The node at KEY-PATH, or a WIRE-ERROR of reason :MISSING."
  (or (node-at (view-tree view) key-path)
      (error 'wire-error :reason :missing :text (format nil "no node at ~S" key-path))))

(defun fire (view key-path event payload &optional source-path)
  "See WIRE-VIEW-FIRE. SOURCE-PATH: the key path of the node a drop drags, or NIL."
  (check-attached view)
  (let* ((node (node-there view key-path))
         (source (and source-path (node-there view source-path)))
         (new (make-event (1+ (hash-table-count (view-history view))) (wire-view-commit view)
                          (node-handle node) event payload
                          (and payload (reported-prop view (node-class node) event))
                          key-path (node-class node))))
    (when source
      (setf (event-source new) (node-handle source)
            (event-source-path new) source-path
            (event-source-class new) (node-class source)))
    (if (say-now view (encode-message (list :type :events
                                            :events (list (event-message view new)))))
        (keep-event view node new :sent)
        (ecase (offline-rule view (node-handle node) event)
          (:queue (keep-event view node new :waiting))
          (:drop (list :status :dropped))
          (:block (list :status :blocked))))))

(defun wire-view-fire (view key-path event &rest payload)
  "The user makes EVENT with PAYLOAD on the node at KEY-PATH (rule 3). Connected: it is
sent, (:id N :status :sent). Away, the offline table decides: (:id N :status :queued),
(:status :dropped) or (:status :blocked). No such node: WIRE-ERROR, reason :MISSING; a
detached view: reason :DETACHED."
  (fire view key-path event payload))

(defun wire-view-drop (view source-path key-path payload &optional (position :on) key)
  "The user drops the node at SOURCE-PATH on the one at KEY-PATH: WIRE-VIEW-FIRE of :DROP with
PAYLOAD, the :DRAG of the source, POSITION (:BEFORE, :AFTER or :ON) and KEY, the child the
position is of. A run of 1.2 is told the source, so that its rules judge the drop by it; an
earlier one is not."
  (fire view key-path :drop (list payload position key) source-path))

(defun wire-view-resend (view id)
  "Send the event ID again, as it was sent: (:id ID :status :sent). While the view is away
it goes out on return: (:id ID :status :queued). An id it never gave: WIRE-ERROR."
  (check-attached view)
  (let ((event (or (gethash id (view-history view))
                   (error 'wire-error :reason :missing :text (format nil "no event ~S" id)))))
    (list :id id
          :status (if (and (not (eq (event-status event) :waiting))
                           (say-now view (encode-message
                                          (list :type :events
                                                :events (list (event-message view event))))))
                      :sent
                      :queued))))

(defun wire-view-note (view key-path state)
  "Note STATE, a plist of restoration state, for the node at KEY-PATH. Sent at once, or on
return. Every return says the last state of each key path again. When another wrote the entry
in the run's record meanwhile, that stays, and is the view's state from then on."
  (check-attached view)
  (let ((text (encode-message (list :type :restoration :entries (list (cons key-path state))))))
    (setf (view-notes view)
          (keep-last view key-path state (view-notes view) (view-max-notes view)))
    (say-now view text))
  view)

(defun keep-last (view key datum entries limit)
  "ENTRIES, (key datum serial) each, with DATUM as what VIEW reported last of KEY, in the place
of what it reported before. Beyond LIMIT keys the one reported longest ago goes."
  (let* ((entry (list key datum (incf (view-reported view))))
         (old (assoc key entries :test #'equal))
         (kept (if old
                   (substitute entry old entries :test #'eq)
                   (append entries (list entry)))))
    (if (and limit (> (length kept) limit))
        (remove (reduce #'min kept :key #'third) kept :key #'third)
        kept)))

(defun wire-view-set-fact (view name value)
  "Report the view fact NAME; NIL retracts it. Sent at once, or on return. Every return says the
last value of each name again: what was sent on a link that broke may never have been read."
  (check-attached view)
  (let ((text (encode-message (list :type :facts :facts (list (list name value))))))
    (setf (view-facts view)
          (keep-last view name value (view-facts view) (view-max-facts view)))
    (say-now view text))
  view)

(defun wire-view-close (view)
  "Close VIEW on purpose: bye when it has a channel; link :DETACHED."
  (unless (eq (wire-view-link view) :detached)
    (say view (list :type :bye))
    (setf (view-link view) :detached))
  (go-away view)
  view)

;;; ---- Results ----

(defun take-result (view result)
  "Take RESULT once (rule 4: what waited behind the event is dropped or shown)."
  (let ((event (find (getf result :id) (view-events view) :key #'event-id)))
    (when event
      (setf (event-status event) :answered
            (view-events view) (remove event (view-events view))
            (view-news view) t)
      (push result (view-results view))
      (loop for next = (gethash (1+ (view-settled view)) (view-history view))
            while (and next (eq (event-status next) :answered))
            do (incf (view-settled view)))
      (let ((node (gethash (event-handle event) (tree-nodes (view-tree view))))
            (prop (event-prop event)))
        (when (and node prop)
          (cond ((not (eq (getf result :status) :refused)) (release-older node prop (event-id event)))
                ;; Newer input of the same prop is still on its way.
                ((unanswered-p view (event-handle event) prop 0))
                (t (release node prop t))))))))

(defun unanswered-p (view handle prop seen)
  "True when an event above SEEN that reported PROP of HANDLE has no result."
  (find-if (lambda (event)
             (and (eql (event-handle event) handle) (eq (event-prop event) prop)
                  (> (event-id event) seen)))
           (view-events view)))

(defun take-gone (view event)
  "The local result of an event of a run that is gone (rule 7)."
  (take-result view (list :id (event-id event) :status :refused :reason :gone)))

;;; ---- Frames ----

(defun address-again (view)
  "The tree of a new run is here (rule 7): an event that was sent is gone with the old run;
one that waits goes to the node of the same class at its key path, and so does its source."
  (mapc (lambda (event) (take-gone view event)) (events-of-status view :sent))
  (flet ((successor (path class)
           (let ((node (node-at (view-tree view) path)))
             (and node (eq (node-class node) class) node))))
    (dolist (event (events-of-status view :waiting))
      (let ((node (successor (event-path event) (event-class event)))
            (source (and (event-source event)
                         (successor (event-source-path event) (event-source-class event)))))
        (cond ((and node (or source (not (event-source event))))
               (setf (event-handle event) (node-handle node)
                     (event-commit event) nil)
               (when source (setf (event-source event) (node-handle source))))
              (t (take-gone view event))))))
  (setf (view-moved view) nil))

(defun show-input (view seen)
  "Over a fresh tree, show the input the run had not judged when it made the frame."
  (dolist (event (events-of-status view :sent :waiting))
    (let* ((prop (event-prop event))
           (node (gethash (event-handle event) (tree-nodes (view-tree view))))
           (shown (and node prop (assoc prop (node-props node)))))
      (when (and shown (> (event-id event) seen))
        (unless (assoc prop (node-held node)) (hold node prop (cdr shown) seen))
        (set-prop node prop (first (event-payload event)))))))

(defgeneric take-frame (view kind frame)
  (:documentation "Apply FRAME of KIND to the tree of VIEW.")
  (:method (view (kind (eql :tree)) frame)
    (setf (view-tree view)
          (apply-ops (make-instance 'view-tree) (getf frame :ops) (getf frame :keys)))
    (when (view-moved view) (address-again view))
    (show-input view (getf frame :seen)))
  (:method (view (kind (eql :ops)) frame)
    (apply-ops (view-tree view) (getf frame :ops) (getf frame :keys)
               (lambda (handle prop)
                 (and (unanswered-p view handle prop (getf frame :seen)) (getf frame :seen)))))
  ;; The ops of the last frame empty the tree, whatever the view missed before.
  (:method (view (kind (eql :end)) frame)
    (declare (ignore frame))
    (setf (view-tree view) (make-instance 'view-tree)
          (view-link view) :detached)))

(defun replay (view)
  "The first frame on this channel is applied: say every fact and note again, then send the
events that waited (rule 6). What the channel does not take waits for the next."
  (setf (view-synced view) t)
  (setf (view-replayed view) (view-reported view))
  (when (view-facts view)
    (say view (list :type :facts
                    :facts (loop for (name value) in (view-facts view) collect (list name value)))))
  (when (view-notes view)
    (say view (list :type :restoration
                    :entries (loop for (key-path state) in (view-notes view)
                                   collect (cons key-path state)))))
  (let ((events (events-of-status view :sent)))
    (dolist (event (events-of-status view :waiting))
      (setf (event-status event) :sent
            (event-queued event) t
            events (append events (list event))))
    (when events
      (say view (list :type :events :events (mapcar (lambda (event) (event-message view event)) events))))))

(defun ask-again (view commit)
  "Ask for the frame from COMMIT, or for the tree, once until a frame applies."
  (unless (shiftf (view-asked view) t)
    (say view (list :type :resync :commit commit))))

(defun apply-frame (view frame)
  "FRAME fits: the view has its commit from now on."
  (destructuring-bind (&key kind ops commit classes (rules nil rules-p) &allow-other-keys) frame
    (take-frame view kind frame)
    (push (list kind ops commit) (view-frames view))
    (loop for (class ancestors) in classes
          do (setf (gethash class (view-ancestors view)) ancestors))
    (when (or rules-p (not (eq kind :ops))) (setf (view-rules view) rules))
    (setf (view-commit view) commit
          (view-asked view) nil
          (view-news view) t)
    (unless (or (view-synced view) (eq kind :end)) (replay view))))

(defun fits-p (view frame)
  "Rule 1. A tree and the last frame always fit; ops do after the view's own commit."
  (or (not (eq (getf frame :kind) :ops))
      (and (wire-view-commit view) (eql (getf frame :from) (wire-view-commit view)))))

(defmethod handle-message ((view wire-view) (type (eql :frame)) message)
  (let ((commit (wire-view-commit view)))
    (cond ((fits-p view message)
           ;; Ops on a node that is not there: the tree is not the run's any more.
           (handler-case (apply-frame view message)
             (wire-decode-error ()
               (say view (notice :malformed message))
               (ask-again view nil))))
          ((and commit (<= (getf message :commit) commit)) nil)
          (t (ask-again view commit)))))

;;; ---- The other messages ----

(defmethod handle-message ((view wire-view) (type (eql :welcome)) message)
  (destructuring-bind (&key run ((:view id)) version credential expires assets &allow-other-keys)
      message
    ;; A credential that answers no code is none of the view's.
    (when (view-asked-to-pair view)
      (when credential
        (setf (view-token view) (hide credential)
              (view-credential-life view) expires))
      (forget-code view))
    (when (and (wire-view-run-id view) (string/= run (wire-view-run-id view)))
      (setf (view-moved view) t
            (view-commit view) nil))
    (setf (view-id view) id
          (view-run-id view) run
          (view-version view) version
          (view-assets view) (and (told-minor-p view 2)
                                  (loop for (name url) in assets
                                        when (asset-url-p url)
                                          collect (cons name url)))
          (view-link view) :connected)))

(defun repeats-secret-p (view text)
  "True when TEXT has the token or the code of VIEW in it, a code in any spelling."
  (flet ((holds-p (part whole) (and (plusp (length part)) (search part whole) t)))
    (let ((token (view-token view))
          (code (view-code view)))
      (or (and token (holds-p (secret-text token) text))
          (and code (holds-p (folded-code (secret-text code)) (folded-code text)))))))

(defmethod handle-message ((view wire-view) (type (eql :refused)) message)
  ;; The text goes into a condition, and from there into a log: not with a secret in it.
  (let ((text (getf message :text)))
    (when (and text (repeats-secret-p view text))
      (setf message (copy-list message))
      (remf message :text)))
  ;; A run that refuses the version has judged nothing: the code is not spent.
  (unless (eq (getf message :reason) :version) (forget-code view))
  (setf (view-link view) :detached
        (view-refusal view) message
        (view-refused view) t))

(defmethod handle-message ((view wire-view) (type (eql :results)) message)
  (dolist (result (getf message :results)) (take-result view result)))

(defmethod handle-message ((view wire-view) (type (eql :link)) message)
  (setf (view-link view) :detached
        (view-detach-reason view) (getf message :reason)))

(defmethod handle-message ((view wire-view) (type (eql :restoration)) message)
  "The first record on a channel is what the run held when the view came. A later one says that
an entry another wrote stays: what REPLAY said of it is given up."
  (let ((record (getf message :entries)))
    (setf (view-restoration view) record)
    (if (view-told view)
        (setf (view-notes view)
              (loop for note in (view-notes view)
                    for told = (assoc (first note) record :test #'equal)
                    collect (if (and told (<= (third note) (view-replayed view)))
                                (list (first note) (rest told) (third note))
                                note)))
        (setf (view-told view) t))))

(defmethod handle-message ((view wire-view) (type (eql :layout)) message)
  "Rectangles, a handle and (left top width height) each. Those of a node VIEW does not have
are ignored, and so is a message for a tree it does not have yet: it asks for that frame, and
the run says every rectangle again."
  (cond ((not (told-minor-p view 3))
         (say view (notice :unknown-message message)))
        ((<= (getf message :commit) (or (wire-view-commit view) -1))
         (loop with nodes = (tree-nodes (view-tree view))
               for (handle rectangle) in (getf message :rectangles)
               for node = (gethash handle nodes)
               when node do (setf (node-rectangle node) rectangle)))))

(defmethod handle-message ((view wire-view) (type (eql :ping)) message)
  (say view (pong message)))

(defmethod handle-message ((view wire-view) (type (eql :pong)) message)
  (declare (ignore message)))

(defmethod handle-message ((view wire-view) (type (eql :error)) message)
  (declare (ignore message)))

(defmethod turn-away ((view wire-view) reason message)
  (say view (notice reason message))
  (go-away view))

;;; ---- Pumping ----

(defun signal-refusal (view)
  "Rule 8. VIEW is detached already, so a caller that lets the error go has it whole."
  (let ((refusal (wire-view-refusal view)))
    (restart-case (error 'wire-refused :reason (getf refusal :reason) :text (getf refusal :text)
                                       :versions (getf refusal :versions))
      (continue ()
        :report "Leave the view detached.")
      (use-value (majors)
        :report "Say hello again with other versions."
        :interactive (lambda ()
                       (format *query-io* "~&A list of majors: ")
                       (list (read *query-io*)))
        (setf (view-versions view) majors
              (view-link view) :away)
        (if (and (view-channel view) (channel-open-p (view-channel view)))
            (say-hello view)
            (go-away view))))))

(defun acknowledge (view)
  "Rule 9: one ack for what was handled together."
  (when (and (shiftf (view-news view) nil) (eq (wire-view-link view) :connected))
    (unless (say view (list :type :ack :commit (wire-view-commit view)
                                       :results (view-settled view)))
      (go-away view))))

(defun wire-view-pump (view)
  "Handle every message that is there; returns how many. A frame applied or a result taken
is acknowledged once, at the end. A refusal signals WIRE-REFUSED, with the restarts
CONTINUE and USE-VALUE (other majors: hello again)."
  (let ((count (loop while (view-channel view)
                     for text = (hear (view-channel view))
                     while text
                     do (if (eq text :eof) (go-away view) (handle-text view text))
                     count (stringp text))))
    (acknowledge view)
    (when (shiftf (view-refused view) nil) (signal-refusal view))
    count))
