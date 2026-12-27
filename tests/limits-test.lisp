(in-package #:ui-wire/tests)

;;; 0.10.0: a connection that any thread can close (#7), what waits in a run's queue (#8),
;;; and the props an event reports, by class (#11).

(defun within (seconds predicate)
  "Call PREDICATE every 10 ms until it is true or SECONDS passed. Its value."
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        for value = (funcall predicate)
        when value return value
        when (> (get-internal-real-time) deadline) return nil
        do (sleep 0.01)))

(deftest closing-a-memory-channel-wakes-every-receiver
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (let ((receivers (loop for channel in (list ours ours ours theirs theirs)
                           collect (let ((channel channel))
                                     (bt:make-thread
                                      (lambda ()
                                        (let ((start (get-internal-real-time)))
                                          (list (wire:channel-receive channel :timeout 4)
                                                (< (- (get-internal-real-time) start)
                                                   (* 2 internal-time-units-per-second)))))
                                      :name "ui-wire/tests receiver")))))
      (sleep 0.3)
      (wire:channel-close ours)
      (ok (equal (mapcar #'bt:join-thread receivers)
                 '((:eof t) (:eof t) (:eof t) (:eof t) (:eof t)))))))

;;; ---- WIRE-CONNECTION-CLOSE ----

(defun on-another-thread (function)
  (bt:join-thread (bt:make-thread function :name "ui-wire/tests other")))

(deftest closing-a-connection-that-nobody-serves
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (dial endpoint)
      (ok (eq (on-another-thread (lambda () (wire:wire-connection-close connection)))
              connection))
      (ok (eq (hear peer) :eof))
      (ok (null (wire:wire-endpoint-connections endpoint)) "the endpoint has forgotten it")
      (ok (eq (wire:wire-connection-state connection) :closed))
      (ok (eql (wire:wire-pump connection) 0) "a pump is harmless")
      (ok (eq (wire:wire-connection-close connection) connection) "and so is a second close"))))

(deftest closing-the-connection-of-a-view
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (attach run endpoint)
      (on-another-thread (lambda () (wire:wire-connection-close connection)))
      (ok (eq (hear peer) :eof))
      (turn run connection)
      (ok (eq (wire:wire-connection-state connection) :closed))
      (ok (null (wire:wire-endpoint-connections endpoint)))
      (ok (eq (ui:ui-view-link run 1) :away) "the view may return")
      (multiple-value-bind (again peer messages)
          (attach run endpoint :view 1 :run "run-1" :commit 1)
        (declare (ignore again peer))
        (ok (eq (first (types messages)) :welcome))))))

(deftest closing-a-served-connection
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (dial endpoint)
      (wire:wire-serve connection)
      (wire:wire-connection-close connection)
      (ok (eq (hear peer) :eof))
      (ok (within 5 (lambda ()
                      (hl:ui-step run)
                      (eq (wire:wire-connection-state connection) :closed))))
      (ok (null (wire:wire-endpoint-connections endpoint))))))

;;; ---- What waits in the run's queue ----

(defclass eager-channel (wire:wire-channel)
  ((text :initarg :text :reader eager-text)
   (read :initform 0 :accessor eager-read :documentation "How many texts were taken.")
   (open :initform t :accessor eager-open))
  (:documentation "A peer that has always one text more."))

(defmethod wire:channel-send ((channel eager-channel) text) text)
(defmethod wire:channel-open-p ((channel eager-channel)) (eager-open channel))
(defmethod wire:channel-close ((channel eager-channel)) (setf (eager-open channel) nil))

(defmethod wire:channel-receive ((channel eager-channel) &key timeout)
  (declare (ignore timeout))
  (cond ((eager-open channel) (incf (eager-read channel)) (eager-text channel))
        (t :eof)))

(deftest-parametrize a-busy-run-is-not-flooded
    ((size most)
     :ids ("many-small" "few-large")
     (1 100)
     (300000 8))
  (with-run (run endpoint)
    (let ((channel (make-instance 'eager-channel
                                  :text (make-string size :initial-element #\x))))
      ;; The run takes no turn: what the peer says stays with the channel.
      (wire:wire-serve (wire:wire-accept endpoint channel))
      (sleep 0.5)
      (let ((read (eager-read channel)))
        (ok (<= 1 read most))
        (sleep 0.2)
        (ok (= (eager-read channel) read) "and it waits"))
      (hl:ui-step run)
      (ok (within 5 (lambda ()
                      (hl:ui-step run)
                      (not (eager-open channel))))
          "the run goes on: no hello, so the peer is turned away"))))

;;; ---- The props an event reports ----

(defun value-after-change (reports)
  "The value a view with REPORTS shows in its field after the user's change."
  (multiple-value-bind (view peer) (connected-view :reports reports)
    (declare (ignorable peer))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (prop (wire:wire-view-tree view) '("w" "name") :value)))

(deftest-parametrize reports-by-class
    ((reports value)
     :ids ("nothing" "event" "class" "another-class" "another-event" "first-row" "protocol"
                     "function")
     (nil "")
     ('((:change . :value)) "Ada")
     ('((ui:text-input :change :value)) "Ada")
     ('((ui:button :change :value)) "")
     ('((ui:text-input :toggle :value)) "")
     ('((ui:button :change :label) (ui:text-input :change :value)) "Ada")
     (t "Ada")
     ((lambda (class event) (and (eq class 'ui:text-input) (eq event :change) :value)) "Ada"))
  (ok (equal (value-after-change reports) value)))

(deftest reports-that-are-no-table-are-refused
  (dolist (reports '(:value ((:change)) ((ui:button :change)) (:change . :value)))
    (ok (signals (setf *sink* (wire:make-wire-view :reports reports)) 'type-error)
        (format nil "~S" reports))))
