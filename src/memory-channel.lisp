(in-package #:ui-wire)

;;; A pair of channels in one image. Both ends share one lock and one closed flag;
;;; each direction has its queue and its condition variable.

(defstruct (lane (:constructor make-lane ()))
  "One direction of a pair."
  (texts '() :type list)                ; newest first
  (ready '() :type list)                ; oldest first
  (arrived (bordeaux-threads:make-condition-variable)))

(defstruct (pair (:constructor make-pair ()))
  (lock (bordeaux-threads:make-lock "ui-wire memory channel"))
  (closed nil))

(defclass memory-channel (wire-channel)
  ((pair :initarg :pair :reader channel-pair)
   (inbound :initarg :inbound :reader channel-inbound)
   (outbound :initarg :outbound :reader channel-outbound))
  (:documentation "One end of a pair of channels in one image."))

(defun make-memory-channel-pair ()
  "Two ends of a new channel in this image, as two values. Any thread may use them."
  (let ((pair (make-pair)) (one (make-lane)) (two (make-lane)))
    (values (make-instance 'memory-channel :pair pair :inbound one :outbound two)
            (make-instance 'memory-channel :pair pair :inbound two :outbound one))))

(defmethod channel-send ((channel memory-channel) text)
  (let ((pair (channel-pair channel)) (lane (channel-outbound channel)))
    (bordeaux-threads:with-lock-held ((pair-lock pair))
      (unless (pair-closed pair)
        (push text (lane-texts lane))
        (bordeaux-threads:condition-notify (lane-arrived lane))
        (return-from channel-send text)))
    (error 'wire-channel-closed :reason :closed :channel channel
                                :text "the channel is closed")))

(defun lane-take (lane)
  "The oldest text of LANE, or NIL. The pair's lock is held."
  (unless (lane-ready lane)
    (setf (lane-ready lane) (nreverse (shiftf (lane-texts lane) '()))))
  (pop (lane-ready lane)))

(defun seconds-until (deadline)
  (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))

(defun deadline-after (seconds)
  (+ (get-internal-real-time) (ceiling (* (or seconds 0) internal-time-units-per-second))))

(defmethod channel-receive ((channel memory-channel) &key (timeout 0))
  (let ((pair (channel-pair channel))
        (lane (channel-inbound channel))
        (deadline (deadline-after timeout)))
    (bordeaux-threads:with-lock-held ((pair-lock pair))
      (loop
        (let ((text (lane-take lane)) (left (seconds-until deadline)))
          (cond (text (return text))
                ((pair-closed pair) (return :eof))
                ((<= left 0) (return nil))
                (t (bordeaux-threads:condition-wait (lane-arrived lane) (pair-lock pair)
                                                    :timeout left))))))))

(defmethod channel-close ((channel memory-channel))
  (let ((pair (channel-pair channel)))
    (bordeaux-threads:with-lock-held ((pair-lock pair))
      (setf (pair-closed pair) t)
      (bordeaux-threads:condition-notify (lane-arrived (channel-inbound channel)))
      (bordeaux-threads:condition-notify (lane-arrived (channel-outbound channel)))))
  nil)

(defmethod channel-open-p ((channel memory-channel))
  (not (pair-closed (channel-pair channel))))
