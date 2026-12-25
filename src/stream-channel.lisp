(in-package #:ui-wire)

;;; JSON Lines over character streams: one document per line. JSON escapes a newline
;;; inside a string, so a line is a message.

(defclass stream-channel (wire-channel)
  ((input :initarg :input :reader channel-input)
   (output :initarg :output :reader channel-output)
   (open :initform t :accessor stream-channel-open)
   (ended :initform nil :accessor channel-ended
          :documentation "True once INPUT has no more to read.")
   (line :initform (make-line) :accessor channel-line
         :documentation "What came of a line that is not complete yet.")
   (write-lock :initform (bordeaux-threads:make-lock "ui-wire stream channel")
               :reader channel-write-lock))
  (:documentation "A channel of one JSON document per line over two character streams."))

(defun make-line ()
  (make-array 256 :element-type 'character :adjustable t :fill-pointer 0))

(defun make-stream-channel (input output)
  "A channel that reads one JSON document per line from the character stream INPUT and
writes one per line to OUTPUT. The end of INPUT is :EOF. The channel owns both streams:
CHANNEL-CLOSE closes them."
  (make-instance 'stream-channel :input input :output output))

(defmethod channel-send ((channel stream-channel) text)
  (bordeaux-threads:with-lock-held ((channel-write-lock channel))
    (when (stream-channel-open channel)
      (write-line text (channel-output channel))
      (finish-output (channel-output channel))
      (return-from channel-send text)))
  (error 'wire-channel-closed :reason :closed :channel channel
                              :text "the channel is closed"))

(defun take-line (channel)
  "The line collected so far, without the white space around it, or NIL for an empty one."
  (let ((line (string-trim '(#\Space #\Tab #\Return) (channel-line channel))))
    (setf (channel-line channel) (make-line))
    (if (string= line "") nil (coerce line 'simple-string))))

(defun read-available (channel)
  "The next line, when INPUT has the whole of it now; :EOF; or NIL. Never blocks."
  (loop
    (let ((char (if (channel-ended channel)
                    :eof
                    (handler-case (read-char-no-hang (channel-input channel) nil :eof)
                      (stream-error () :eof)))))
      (case char
        ((nil) (return nil))
        (:eof (setf (channel-ended channel) t)
         (return (or (take-line channel) :eof)))
        (#\Newline (let ((line (take-line channel)))
                     (when line (return line))))
        (t (vector-push-extend char (channel-line channel)))))))

(defmethod channel-receive ((channel stream-channel) &key (timeout 0))
  (loop with deadline = (deadline-after timeout)
        for text = (if (stream-channel-open channel) (read-available channel) :eof)
        when text return text
        when (<= (seconds-until deadline) 0) return nil
        do (sleep (max 0 (min 0.01 (seconds-until deadline))))))

(defmethod channel-close ((channel stream-channel))
  (bordeaux-threads:with-lock-held ((channel-write-lock channel))
    (when (shiftf (stream-channel-open channel) nil)
      ;; The peer may be gone already: there is nobody left to tell.
      (dolist (stream (list (channel-output channel) (channel-input channel)))
        (handler-case (close stream)
          (stream-error () nil)))))
  nil)

(defmethod channel-open-p ((channel stream-channel))
  (and (stream-channel-open channel) (not (channel-ended channel))))
