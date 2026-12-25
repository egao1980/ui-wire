(in-package #:ui-wire.ws)

;;; A wire channel on one ws-protocol connection. The connection's handlers run on its
;;; reader thread and only fill the queue or end the channel. CLOSED goes from NIL to T
;;; once, under LOCK, and nothing enters the queue after it: a receiver reads what came
;;; before, then :EOF for ever.
;;;
;;; LOCK guards the state and is never held around a call into ws-protocol. SEND-LOCK is
;;; held around WS:SEND, because the connection does not keep two senders apart. A thread
;;; may take LOCK while it holds SEND-LOCK, never the other way round.

(defconstant +close-patience+ 1
  "The seconds a close waits for a sender that is still writing.")

(defparameter +wire-subprotocol+ "ui-wire.1"
  "The WebSocket subprotocol of the wire: its major version.")

(defclass ws-channel (wire:wire-channel)
  ((connection :initarg :connection :reader ws-channel-connection
               :documentation "The ws-protocol connection.")
   (lock :initform (bt2:make-lock :name "ui-wire ws channel") :reader channel-lock)
   (changed :initform (bt2:make-condition-variable :name "ui-wire ws channel")
            :reader channel-changed)
   (send-lock :initform (bt2:make-lock :name "ui-wire ws send") :reader channel-send-lock)
   (head :initform '() :accessor channel-head :documentation "The texts not read yet, oldest first.")
   (tail :initform '() :accessor channel-tail :documentation "The last cons of HEAD.")
   (closed :initform nil :accessor channel-closed)
   (hung-up :initform nil :accessor channel-hung-up
            :documentation "True once this end has closed the connection."))
  (:documentation "A WIRE-CHANNEL on one WebSocket, at either end, made by MAKE-WS-CHANNEL or WIRE-DIAL.
Any thread may use it. CHANNEL-SEND writes to the socket before it returns."))

(defun enqueue (channel text)
  (bt2:with-lock-held ((channel-lock channel))
    (unless (channel-closed channel)
      (let ((cell (list text)))
        (if (channel-head channel)
            (setf (cdr (channel-tail channel)) cell)
            (setf (channel-head channel) cell))
        (setf (channel-tail channel) cell))
      (bt2:condition-broadcast (channel-changed channel)))))

(defun mark-closed (channel)
  (bt2:with-lock-held ((channel-lock channel))
    (setf (channel-closed channel) t)
    (bt2:condition-broadcast (channel-changed channel))))

(defun hang-up (channel &key (code 1000) (reason ""))
  "End CHANNEL and close its connection, once. A sender that is stuck in a write does not
hold the close up for longer than +CLOSE-PATIENCE+."
  (mark-closed channel)
  (unless (bt2:with-lock-held ((channel-lock channel))
            (shiftf (channel-hung-up channel) t))
    (let* ((lock (channel-send-lock channel))
           (held (bt2:acquire-lock lock :timeout +close-patience+)))
      (unwind-protect
           ;; A goodbye that cannot be written changes nothing: the channel is over.
           (handler-case (ws:close (ws-channel-connection channel) :code code :reason reason)
             ((or ws-protocol:ws-error stream-error) () nil))
        (when held (bt2:release-lock lock)))))
  nil)

(defun deliver (channel message)
  "Reader thread: MESSAGE arrived. Only text is a wire message."
  (if (stringp message)
      (enqueue channel message)
      (hang-up channel :code 1003 :reason "the wire is text")))

(defun make-ws-channel (connection)
  "The WS-CHANNEL on CONNECTION, a ws-protocol connection whose :MESSAGE, :CLOSE and
:ERROR handlers it sets. Call it before CONNECTION can deliver a message: in :ON-CONNECT
on a server."
  (let ((channel (make-instance 'ws-channel :connection connection)))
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

(defmethod wire:channel-open-p ((channel ws-channel))
  (bt2:with-lock-held ((channel-lock channel))
    (not (channel-closed channel))))

(defmethod wire:channel-send ((channel ws-channel) text)
  (check-type text string)
  (let ((failure
          (bt2:with-lock-held ((channel-send-lock channel))
            (if (wire:channel-open-p channel)
                (handler-case (progn (ws:send (ws-channel-connection channel) text) nil)
                  ((or ws-protocol:ws-error stream-error) (condition) condition))
                "the channel is closed"))))
    (when failure
      (hang-up channel)
      (error 'wire:wire-channel-closed :reason :closed :channel channel
                                       :text (princ-to-string failure)))
    text))

(defmethod wire:channel-receive ((channel ws-channel) &key (timeout 0))
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (bt2:with-lock-held ((channel-lock channel))
      (loop
        (let ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
          (cond ((channel-head channel) (return (pop (channel-head channel))))
                ((channel-closed channel) (return :eof))
                ((<= left 0) (return nil))
                (t (bt2:condition-wait (channel-changed channel) (channel-lock channel)
                                       :timeout left))))))))

(defmethod wire:channel-close ((channel ws-channel))
  (hang-up channel))
