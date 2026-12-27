(in-package #:ui-wire.ws)

;;; A wire channel on one ws-protocol connection. The connection's handlers run on its
;;; reader thread and only fill the inbox or end the channel. CLOSED goes from NIL to T
;;; once, under LOCK, and nothing enters a queue after it: a receiver reads what came
;;; before, then :EOF for ever.
;;;
;;; Both queues are bounded. A full inbox holds the reader thread back, and so, through the
;;; socket, the peer. A full outbox ends the channel: whoever sends is often the thread of a
;;; run that has other views, and never waits for this one.
;;;
;;; Texts are written by a thread of the channel, which begins with the first of them, and
;;; that thread says the goodbye after the last one, because a connection does not keep two
;;; senders apart. A channel that has no writer closes on the thread that asks. LOCK guards
;;; the state and is never held around a call into ws-protocol.

(defconstant +close-patience+ 1
  "The seconds a close waits for a writer that has something left to write.")

(defconstant +text-overhead+ 64
  "What a text counts in a queue besides its characters, so that empty ones fill it too.")

(defparameter +wire-subprotocol+ "ui-wire.1"
  "The WebSocket subprotocol of the wire: its major version.")

;;; ---- Bounded queues ----

(defstruct (text-queue (:constructor make-text-queue (limit)))
  "Texts, oldest first. LIMIT: the size at which it is full, or NIL."
  (head '() :type list)
  (tail '() :type list)
  (size 0 :type (integer 0))
  (limit nil :type (or null (integer 1)) :read-only t))

(defun text-cost (text)
  (+ (length text) +text-overhead+))

(defun queue-full-p (queue)
  (let ((limit (text-queue-limit queue)))
    (and limit (>= (text-queue-size queue) limit))))

(defun queue-add (queue text)
  (let ((cell (list text)))
    (if (text-queue-head queue)
        (setf (cdr (text-queue-tail queue)) cell)
        (setf (text-queue-head queue) cell))
    (setf (text-queue-tail queue) cell)
    (incf (text-queue-size queue) (text-cost text))))

(defun queue-drop (queue)
  "Forget the texts of QUEUE that nobody has taken."
  (setf (text-queue-head queue) '()
        (text-queue-size queue) 0))

;;; ---- The channel ----

(defclass ws-channel (wire:wire-channel)
  ((connection :initarg :connection :reader ws-channel-connection
               :documentation "The ws-protocol connection.")
   (lock :initform (bt2:make-lock :name "ui-wire ws channel") :reader channel-lock)
   (changed :initform (bt2:make-condition-variable :name "ui-wire ws channel")
            :reader channel-changed
            :documentation "Told of every change that somebody may wait for.")
   (inbox :initarg :inbox :reader channel-inbox)
   (outbox :initarg :outbox :reader channel-outbox
           :documentation "Its size counts the text that is being written.")
   (closed :initform nil :accessor channel-closed)
   (goodbye :initform nil :accessor channel-goodbye
            :documentation "The close code and reason, once this end has hung up.")
   (farewell :initform nil :accessor channel-farewell
             :documentation "NIL, :BEGUN by the one thread that closes the connection, :SAID.")
   (writer :initform nil :accessor channel-writer
           :documentation "NIL, or what the writer thread does: :WAITS or :WRITES.")
   (lingers :initform nil :initarg :lingers :reader channel-lingers-p
            :documentation "True when CHANNEL-CLOSE waits for the last texts to be written.")
   (born :initform (get-internal-real-time) :reader channel-born)
   (heard :initform nil :accessor channel-heard
          :documentation "True once the peer has said something.")
   (wire :initform nil :accessor channel-wire
         :documentation "The wire connection a listener gave this channel to."))
  (:documentation "A WIRE-CHANNEL on one WebSocket, at either end, made by MAKE-WS-CHANNEL or WIRE-DIAL.
Any thread may use it. CHANNEL-SEND never waits for the peer: the text goes into a bounded
outbox, and when that is full the channel is closed."))

(defmacro with-channel ((channel) &body body)
  `(bt2:with-lock-held ((channel-lock ,channel)) ,@body))

(defun tell-change (channel)
  (bt2:condition-broadcast (channel-changed channel)))

(defun wait-until (channel seconds predicate)
  "Wait until PREDICATE is true, for SECONDS at most, or for ever when that is NIL. CHANNEL's
lock is held. Returns what PREDICATE returned last."
  (let ((deadline (and seconds (+ (get-internal-real-time)
                                  (* seconds internal-time-units-per-second)))))
    (loop
      (let ((value (funcall predicate))
            (left (and deadline (/ (- deadline (get-internal-real-time))
                                   internal-time-units-per-second))))
        (when (or value (and left (<= left 0)))
          (return value))
        (if left
            (bt2:condition-wait (channel-changed channel) (channel-lock channel) :timeout left)
            (bt2:condition-wait (channel-changed channel) (channel-lock channel)))))))

(defun mark-closed (channel)
  "The connection is over: nothing more goes in or out."
  (with-channel (channel)
    (setf (channel-closed channel) t)
    (queue-drop (channel-outbox channel))
    (tell-change channel)))

;;; ---- Closing ----

(defun say-goodbye (channel)
  "Close the connection of CHANNEL, unless another thread does."
  (unless (with-channel (channel) (shiftf (channel-farewell channel)
                                          (or (channel-farewell channel) :begun)))
    (destructuring-bind (code reason) (channel-goodbye channel)
      (unwind-protect
           ;; A goodbye that cannot be written changes nothing: the channel is over.
           (handler-case (ws:close (ws-channel-connection channel) :code code :reason reason)
             ((or ws-protocol:ws-error stream-error) () nil))
        (with-channel (channel)
          (setf (channel-farewell channel) :said)
          (tell-change channel))))))

(defun call-guarded (function)
  "Call FUNCTION on a thread of a channel. What it signals is a warning: nobody is there to
handle it, and the channel is over anyway."
  (handler-case (funcall function)
    (error (condition) (warn "ui-wire: closing a channel failed: ~A" condition))))

(defun cut-off-later (channel)
  "Close the connection under a writer that is not done after +CLOSE-PATIENCE+."
  (bt2:make-thread
   (lambda ()
     (unless (with-channel (channel)
               (wait-until channel +close-patience+ (lambda () (channel-farewell channel))))
       (call-guarded (lambda () (say-goodbye channel)))))
   :name "ui-wire ws close"))

(defun hang-up (channel &key (code 1000) (reason ""))
  "End CHANNEL and close its connection, once. What was sent before is still written, for
+CLOSE-PATIENCE+ at most, by the writer. This does not wait for it."
  (let ((action (with-channel (channel)
                  (setf (channel-closed channel) t)
                  (tell-change channel)
                  (unless (channel-goodbye channel)
                    (setf (channel-goodbye channel) (list code reason))
                    (cond ((null (channel-writer channel)) :here)
                          ((or (eq (channel-writer channel) :writes)
                               (text-queue-head (channel-outbox channel)))
                           :cut-off))))))
    (ecase action
      (:here (say-goodbye channel))
      (:cut-off (cut-off-later channel))
      ((nil) nil)))
  nil)

(defun await-goodbye (channel seconds)
  "Wait until the connection of CHANNEL is closed, for SECONDS at most."
  (with-channel (channel)
    (wait-until channel seconds (lambda () (eq (channel-farewell channel) :said)))))

;;; ---- Writing ----

(defun next-text (channel)
  "Writer thread: the next text to write; NIL when there will be none, and CHANNEL has no
writer then."
  (with-channel (channel)
    (let ((outbox (channel-outbox channel)))
      (setf (channel-writer channel) :waits)
      (wait-until channel nil (lambda () (or (text-queue-head outbox) (channel-closed channel))))
      (setf (channel-writer channel) (and (text-queue-head outbox) :writes))
      (pop (text-queue-head outbox)))))

(defun note-written (channel text)
  (with-channel (channel)
    (let ((outbox (channel-outbox channel)))
      ;; It may have been emptied meanwhile.
      (setf (text-queue-size outbox) (max 0 (- (text-queue-size outbox) (text-cost text)))))))

(defun write-texts (channel)
  "The writer thread of CHANNEL."
  (loop for text = (next-text channel)
        while text
        do (handler-case (ws:send (ws-channel-connection channel) text)
             (error (condition)
               (unless (typep condition '(or ws-protocol:ws-error stream-error))
                 (warn "ui-wire: a channel failed to send: ~A" condition))
               (mark-closed channel)
               (with-channel (channel)
                 (unless (channel-goodbye channel)
                   (setf (channel-goodbye channel) (list 1000 ""))))))
           (note-written channel text))
  (when (with-channel (channel) (channel-goodbye channel))
    (call-guarded (lambda () (say-goodbye channel)))))

(defun enqueue-outbound (channel text)
  "Give TEXT to the writer. NIL, or a string that says why not."
  (with-channel (channel)
    (let ((outbox (channel-outbox channel)))
      (cond ((channel-closed channel) "the channel is closed")
            ((queue-full-p outbox)
             (setf (channel-closed channel) t) ; now: no later text may follow the gap
             (queue-drop outbox)
             (format nil "the peer reads too slowly: ~D characters were waiting for it"
                     (text-queue-limit outbox)))
            (t (queue-add outbox text)
               (unless (channel-writer channel)
                 (setf (channel-writer channel) :waits)
                 (bt2:make-thread (lambda () (write-texts channel)) :name "ui-wire ws writer"))
               (tell-change channel)
               nil)))))

(defmethod wire:channel-send ((channel ws-channel) text)
  (check-type text string)
  (let ((failure (enqueue-outbound channel text)))
    (when failure
      (hang-up channel)
      (error 'wire:wire-channel-closed :reason :closed :channel channel :text failure))
    text))

;;; ---- Reading ----

(defun enqueue-inbound (channel text)
  "Reader thread: put TEXT into the inbox, when there is room for it."
  (with-channel (channel)
    (let ((inbox (channel-inbox channel)))
      (setf (channel-heard channel) t)
      (wait-until channel nil (lambda ()
                                (or (channel-closed channel) (not (queue-full-p inbox)))))
      (unless (channel-closed channel)
        (queue-add inbox text)
        (tell-change channel)))))

(defun deliver (channel message)
  "Reader thread: MESSAGE arrived. Only text is a wire message."
  (if (stringp message)
      (enqueue-inbound channel message)
      (hang-up channel :code 1003 :reason "the wire is text")))

(defun take-text (channel)
  "The oldest text of the inbox, or NIL. CHANNEL's lock is held."
  (let ((inbox (channel-inbox channel)))
    (when (text-queue-head inbox)
      (let ((text (pop (text-queue-head inbox))))
        (when (queue-full-p inbox)
          (tell-change channel))
        (decf (text-queue-size inbox) (text-cost text))
        text))))

(defmethod wire:channel-receive ((channel ws-channel) &key (timeout 0))
  (with-channel (channel)
    (wait-until channel timeout (lambda ()
                                  (or (take-text channel)
                                      (and (channel-closed channel) :eof))))))

(defmethod wire:channel-open-p ((channel ws-channel))
  (with-channel (channel)
    (not (channel-closed channel))))

(defmethod wire:channel-close ((channel ws-channel))
  (hang-up channel)
  (when (channel-lingers-p channel)
    (await-goodbye channel +close-patience+))
  nil)

;;; ---- Making one ----

(defconstant +default-max-inbox-size+ 1048576)

(defconstant +default-max-outbox-size+ 8388608)

(deftype queue-limit ()
  "The characters at which a queue of a channel is full, or NIL for no limit."
  '(or null (integer 1)))

(defun open-channel (connection &key lingers (max-inbox-size +default-max-inbox-size+)
                                  (max-outbox-size +default-max-outbox-size+))
  "MAKE-WS-CHANNEL. LINGERS: CHANNEL-CLOSE waits a moment for the last texts to be written."
  (check-type max-inbox-size queue-limit)
  (check-type max-outbox-size queue-limit)
  (let ((channel (make-instance 'ws-channel :connection connection :lingers lingers
                                            :inbox (make-text-queue max-inbox-size)
                                            :outbox (make-text-queue max-outbox-size))))
    ;; :CLOSE comes more than once, and :ERROR may come inside our own WS:SEND, so neither
    ;; does more than end the channel.
    (ws:on connection :close (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (mark-closed channel)))
    (ws:on connection :error (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (mark-closed channel)))
    (ws:on connection :message (lambda (message) (deliver channel message)))
    ;; A close before the handlers were there told nobody.
    (when (member (ws-protocol:ready-state connection) '(:closing :closed))
      (mark-closed channel))
    channel))

(defun make-ws-channel (connection &key (max-inbox-size +default-max-inbox-size+)
                                     (max-outbox-size +default-max-outbox-size+))
  "The WS-CHANNEL on CONNECTION, a ws-protocol connection whose :MESSAGE, :CLOSE and
:ERROR handlers it sets. Call it before CONNECTION can deliver a message: in :ON-CONNECT
on a server.

MAX-INBOX-SIZE, MAX-OUTBOX-SIZE: the characters at which a queue is full, each text counting
64 more than it has, or NIL for no limit; a text is accepted whole while the queue is below
it. A full inbox (default 1048576) stops the reading of the socket until CHANNEL-RECEIVE
makes room. A full outbox (default 8388608) means that the peer does not read: the channel
is closed, and CHANNEL-SEND signals WIRE-CHANNEL-CLOSED."
  (open-channel connection :max-inbox-size max-inbox-size :max-outbox-size max-outbox-size))
