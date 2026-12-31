(in-package #:ui-wire)

;;; A channel with no socket and no thread of its own (ui-wire#47): one end of a message
;;; port, as a web worker has it. CHANNEL-SEND calls a function of the host with the text;
;;; the host's message event gives each text that came to POST-CHANNEL-DELIVER, and then
;;; lets the end work (WIRE-PUMP, a step of the run, WIRE-PUMP). Nothing here waits for
;;; another thread, so it runs where there is none.

(defconstant +default-post-inbox-size+ 4194304
  "The characters a post channel holds for its reader by default.")

(defclass post-channel (wire-channel)
  ((post :initarg :post :reader post-channel-post)
   (on-close :initarg :on-close :initform nil :reader post-channel-on-close)
   (limit :initarg :limit :initform +default-post-inbox-size+ :reader post-channel-limit)
   (lock :initform (bt2:make-lock :name "ui-wire post channel") :reader post-channel-lock)
   (arrived :initform (bt2:make-condition-variable) :reader post-channel-arrived)
   ;; A queue: HEAD is the list of the texts, oldest first, TAIL its last cons.
   (head :initform '() :accessor post-channel-head)
   (tail :initform '() :accessor post-channel-tail)
   (size :initform 0 :accessor post-channel-size)
   (closed :initform nil :accessor post-channel-closed))
  (:documentation "A WIRE-CHANNEL whose texts leave through a function and arrive by
POST-CHANNEL-DELIVER, made by MAKE-POST-CHANNEL. It starts no thread."))

(defun make-post-channel (post &key on-close (max-inbox-size +default-post-inbox-size+))
  "A channel for an end whose host carries the messages, such as a web worker.

POST: a function of one string. CHANNEL-SEND calls it with each text, at once and on the
calling thread: the host posts it to the other side. What it signals ends the channel as
any channel error does.
The other direction: the host calls POST-CHANNEL-DELIVER with each text that came, then
WIRE-PUMP (or WIRE-VIEW-PUMP) for the end to handle it.
ON-CLOSE: a function of no arguments, called once when the channel is closed from this
end, for the host to close its port.
MAX-INBOX-SIZE: the characters that may wait to be read, NIL for any number. A text that
does not fit is not taken."
  (check-type post (or function symbol))
  (check-type on-close (or null function symbol))
  (check-type max-inbox-size (or null (integer 0)))
  (when (and (symbolp post) (not (fboundp post)))
    (error 'type-error :datum post :expected-type 'function))
  (make-instance 'post-channel :post post :on-close on-close :limit max-inbox-size))

(defun post-channel-deliver (channel text)
  "TEXT, one message, came for CHANNEL: its reader gets it from CHANNEL-RECEIVE. Any
thread. True when it was taken; NIL when the channel is closed or its inbox is full."
  (check-type channel post-channel)
  (check-type text string)
  (bt2:with-lock-held ((post-channel-lock channel))
    (let ((limit (post-channel-limit channel))
          (size (+ (post-channel-size channel) (length text))))
      (unless (or (post-channel-closed channel) (and limit (> size limit)))
        (let ((cell (list text)))
          (if (post-channel-head channel)
              (setf (cdr (post-channel-tail channel)) cell)
              (setf (post-channel-head channel) cell))
          (setf (post-channel-tail channel) cell
                (post-channel-size channel) size))
        (bt2:condition-notify (post-channel-arrived channel))
        t))))

(defmethod channel-send ((channel post-channel) text)
  (when (bt2:with-lock-held ((post-channel-lock channel)) (post-channel-closed channel))
    (error 'wire-channel-closed :reason :closed :channel channel
                                :text "the channel is closed"))
  (funcall (post-channel-post channel) text)
  text)

(defmethod channel-receive ((channel post-channel) &key (timeout 0))
  (let ((deadline (deadline-after timeout)))
    (bt2:with-lock-held ((post-channel-lock channel))
      (loop
        (let ((left (seconds-until deadline)))
          (cond ((post-channel-head channel)
                 (let ((text (pop (post-channel-head channel))))
                   (decf (post-channel-size channel) (length text))
                   (return text)))
                ((post-channel-closed channel) (return :eof))
                ((<= left 0) (return nil))
                (t (bt2:condition-wait (post-channel-arrived channel)
                                       (post-channel-lock channel)
                                       :timeout left))))))))

(defmethod channel-close ((channel post-channel))
  (let ((first (bt2:with-lock-held ((post-channel-lock channel))
                 (prog1 (not (post-channel-closed channel))
                   (setf (post-channel-closed channel) t)
                   (bt2:condition-broadcast (post-channel-arrived channel))))))
    (when (and first (post-channel-on-close channel))
      (funcall (post-channel-on-close channel))))
  nil)

(defmethod channel-open-p ((channel post-channel))
  (bt2:with-lock-held ((post-channel-lock channel))
    (not (post-channel-closed channel))))
