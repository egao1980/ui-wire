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
   (max-line-length :initarg :max-line-length :reader channel-max-line-length
                    :documentation "The characters a line may have, or NIL.")
   (skipping :initform nil :accessor channel-skipping
             :documentation "True from the character too many of a line to its end.")
   (write-lock :initform (bordeaux-threads:make-lock "ui-wire stream channel")
               :reader channel-write-lock))
  (:documentation "A channel of one JSON document per line over two character streams."))

(defun make-line ()
  (make-array 256 :element-type 'character :adjustable t :fill-pointer 0))

(defun make-stream-channel (input output &key (max-line-length *max-message-size*))
  "A channel that reads one JSON document per line from the character stream INPUT and
writes one per line to OUTPUT. The end of INPUT is :EOF. The channel owns both streams:
CHANNEL-CLOSE closes them.

MAX-LINE-LENGTH: the characters a line of INPUT may have, NIL for any number. What is
read of a longer line is a text that is no JSON, so the end answers it as malformed; the
line itself is not kept, and the next line is read as usual."
  (check-type max-line-length size-limit)
  (make-instance 'stream-channel :input input :output output
                                 :max-line-length max-line-length))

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

(defun add-to-line (channel char)
  "Add CHAR to the line. The text that stands for the line when CHAR is the one too many,
else NIL. The rest of such a line is skipped."
  (let ((line (channel-line channel))
        (limit (channel-max-line-length channel)))
    (cond ((channel-skipping channel) nil)
          ((and limit (>= (length line) limit))
           (setf (channel-skipping channel) t
                 (channel-line channel) (make-line))
           (format nil "a line of more than ~D characters" limit))
          (t (vector-push-extend char line) nil))))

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
        (#\Newline (setf (channel-skipping channel) nil)
         (let ((line (take-line channel)))
           (when line (return line))))
        (t (let ((text (add-to-line channel char)))
             (when text (return text))))))))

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
