(in-package #:ui-wire/tests)

;;; 0.5.0 (ui-protocol#65): the value of a secret node crosses the wire from the
;;; view it is typed in to the run, and never back. Every text the run end
;;; sends is kept and searched, and so is what the image logged.

(defclass tape (wire:wire-channel)
  ((inner :initarg :inner :reader tape-inner)
   (log :initarg :log :reader tape-log))
  (:documentation "The run's end of a channel. Each text sent is put on LOG, a vector."))

(defmethod wire:channel-send ((channel tape) text)
  (vector-push-extend text (tape-log channel))
  (wire:channel-send (tape-inner channel) text))

(defmethod wire:channel-receive ((channel tape) &key (timeout 0))
  (wire:channel-receive (tape-inner channel) :timeout timeout))

(defmethod wire:channel-close ((channel tape))
  (wire:channel-close (tape-inner channel)))

(defmethod wire:channel-open-p ((channel tape))
  (wire:channel-open-p (tape-inner channel)))

(defclass kept-log ()
  ((records :initform '() :accessor kept-records)))

(defmethod log-protocol:backend-log ((backend kept-log) level logger-name message &rest rest)
  (push (list* level logger-name message rest) (kept-records backend)))

(defclass login () ())

(defmethod ui:ui-init ((program login))
  '(:password "s3cret-0" :note ""))

(defmethod ui:ui-update ((program login) model message)
  (destructuring-bind (kind value) message
    (list* kind value model)))

(defmethod ui:ui-view ((program login) model)
  (ui:window (list (ui:text-input "p" :label "Password" :value (getf model :password)
                                      :on-change '(:password) :a11y '(:secret t) :key "p")
                   (ui:text-input "o" :label "PIN" :initial-value "s3cret-pin"
                                      :a11y '(:secret t) :key "o")
                   (ui:text-input "n" :label "Note" :value (getf model :note)
                                      :on-change '(:note) :key "n"))
             :key "w"))

(defun join-taped (run endpoint view log)
  "JOIN with the run's end on a TAPE that writes LOG."
  (multiple-value-bind (run-end view-end) (wire:make-memory-channel-pair)
    (let ((connection (wire:wire-accept endpoint (make-instance 'tape :inner run-end :log log))))
      (wire:wire-view-connect view view-end)
      (settle run connection view)
      (values connection view-end))))

(deftest no-byte-of-a-secret-leaves-the-run
  (let* ((run (hl:make-headless-ui (make-instance 'login) :agent-access :act))
         (endpoint (wire:make-wire-endpoint run))
         (sent (make-array 0 :adjustable t :fill-pointer t))
         (logged (make-instance 'kept-log))
         (ada (wire:make-wire-view :principal "Ada" :reports '((:change . :value))))
         (bo (wire:make-wire-view :principal "Bo" :reports '((:change . :value))))
         (stack-connections '()))
    (flet ((all ()
             (loop repeat 3
                   do (loop for (connection . view) in stack-connections
                            do (settle run connection view))))
           (password () (getf (ui:ui-model run) :password)))
      (unwind-protect
           (let ((log-protocol:*log-backend* logged)
                 (log-protocol:*log-async* nil)
                 (log-protocol:*log-level* :trace)
                 (log-protocol:*log-filters* nil)
                 (log-protocol:*log-context* nil))
             (multiple-value-bind (connection channel) (join-taped run endpoint ada sent)
               (push (cons connection ada) stack-connections)
               (push (cons (join-taped run endpoint bo sent) bo) stack-connections)
               (ok (null (prop (wire:wire-view-tree bo) '("w" "p") :value)) "an empty field")
               (wire:wire-view-fire ada '("w" "p") :change "s3cret-1")
               (wire:wire-view-fire ada '("w" "o") :change "s3cret-pin-1")
               (wire:wire-view-note ada '("w" "p") '(:value "s3cret-1" :caret 8))
               (all)
               (ok (equal "s3cret-1" (password)) "the program has it")
               (hl:ui-fire run '("w" "p") :change "s3cret-2")
               (all)
               (ui:ui-send '(:password "s3cret-3") run)
               (all)
               (ui:ui-act '("w" "p") :change :value "s3cret-agent" :run run)
               (all)
               (testing "the link drops, the program changes the value, the view returns"
                 (wire:channel-close channel)
                 (settle run connection ada)
                 (wire:wire-view-fire ada '("w" "p") :change "s3cret-late")
                 (ui:ui-send '(:password "s3cret-4") run)
                 (settle run (car (first stack-connections)) bo)
                 (setf stack-connections
                       (list (cons (join-taped run endpoint ada sent) ada)
                             (first stack-connections)))
                 (all)
                 (ok (eq :refused (getf (first (last (wire:wire-view-results ada))) :status))
                     "the queued change is stale; the answer names no value")
                 (ok (equal "s3cret-4" (password))))
               (testing "a new view shows an empty field and changes nothing"
                 (let ((cy (wire:make-wire-view :principal "Cy" :reports '((:change . :value)))))
                   (push (cons (join-taped run endpoint cy sent) cy) stack-connections)
                   (ok (null (prop (wire:wire-view-tree cy) '("w" "p") :value)))
                   (wire:wire-view-fire cy '("w" "n") :change "hello")
                   (all)
                   (ok (equal "s3cret-4" (password)))
                   (ui:ui-hand-off run (wire:wire-view-id ada) (wire:wire-view-id cy))
                   (all)))
               (testing "the program clears the field"
                 (ui:ui-send '(:note "no secret") run)
                 (ui:ui-send '(:password "") run)
                 (all)
                 (ok (equal "" (prop (wire:wire-view-tree ada) '("w" "p") :value)))
                 (ok (equal "" (prop (wire:wire-view-tree bo) '("w" "p") :value))))))
        (stop run))
      (ok (plusp (length sent)))
      (ok (find-if (lambda (text) (search "no secret" text)) sent) "the search finds what is sent")
      (let ((leaks (remove-if-not (lambda (text) (search "s3cret" text)) sent)))
        (ok (zerop (length leaks)) (format nil "~D of ~D texts: ~{~A~^ ~}" (length leaks) (length sent)
                                           (coerce leaks 'list))))
      (ok (kept-records logged) "the agent's change is logged")
      (ok (not (search "s3cret" (prin1-to-string (kept-records logged))))))))

;;; ---- below a secret container (0.6.0, #20) ----

(defclass vault () ()
  (:documentation "The model is where the things are: :OPEN, in clear; :HIDDEN, two levels
below a secret container; :UNMARKED, there, with the mark gone."))

(defmethod ui:ui-init ((program vault)) :open)

(defmethod ui:ui-update ((program vault) model message)
  (if (member message '(:open :hidden :unmarked)) message model))

(defmethod ui:ui-view ((program vault) place)
  (let* ((s "s3cret")
         (things (list (ui:text s :key (ui:run-key "t"))
                       (ui:button s :on-click (list :pressed s) :key (ui:run-key "b"))
                       (ui:kv-list (list (cons s s)) :key (ui:run-key "k"))
                       (ui:card (ui:heading s :key "h") :title s :footer s :key (ui:run-key "c"))
                       (ui:text-input "p" :label s :value s :placeholder s :on-change :typed
                                          :key (ui:run-key "p"))
                       (ui:radio-group "r" (list (cons "a" s) (cons "b" "B")) :legend s :value "a"
                                                                              :on-change :picked :key (ui:run-key "r"))
                       (ui:checkbox "x" :label "X" :checked t :on-change :ticked
                                        :key (ui:run-key "x")))))
    (ui:window (list (ui:stack (and (eq place :open) things) :key "open")
                     (ui:stack (ui:stack (and (not (eq place :open)) things) :key "i")
                               :key "v" :a11y (and (not (eq place :unmarked)) '(:secret t))))
               :key "w")))

(deftest no-byte-below-a-secret-container-leaves-the-run
  (let* ((run (hl:make-headless-ui (make-instance 'vault)))
         (endpoint (wire:make-wire-endpoint run))
         (sent (make-array 0 :adjustable t :fill-pointer t))
         (ada (wire:make-wire-view :principal "Ada" :reports '((:change . :value))))
         (bo (wire:make-wire-view :principal "Bo" :reports '((:change . :value))))
         (links '()))
    (flet ((all ()
             (loop repeat 3
                   do (loop for (connection . view) in links do (settle run connection view))))
           (join (view)
             (multiple-value-bind (connection channel) (join-taped run endpoint view sent)
               (push (cons connection view) links)
               channel))
           (inside (name) (list "w" "v" "i" (ui:run-key name)))
           (leaks () (count-if (lambda (text) (search "s3cret" text)) sent)))
      (unwind-protect
           (let ((channel (join ada)))
             (join bo)
             (all)
             (ok (plusp (leaks)) "in the open it is sent")
             (testing "the nodes move while a view is away"
               (wire:channel-close channel)
               (settle run (car (second links)) ada)
               (setf links (list (first links))
                     (fill-pointer sent) 0)
               (ui:ui-send :hidden run)
               (all)
               (ok (plusp (length sent)))
               (ok (zerop (leaks)) "the frame of the move")
               (join ada)
               (all)
               (ok (zerop (leaks)) "the frames of the return")
               (dolist (view (list ada bo))
                 (ok (not (search "s3cret" (prin1-to-string (wire:wire-view-tree view))))
                     "what the view had is gone")
                 (ok (null (prop (wire:wire-view-tree view) (inside "x") :checked)))))
             (testing "typed and picked below it"
               (wire:wire-view-fire ada (inside "p") :change "s3cret-1")
               (wire:wire-view-fire ada (inside "r") :change "b")
               (wire:wire-view-note ada (inside "p") '(:value "s3cret-1"))
               (all)
               (ok (every (lambda (result) (eq :applied (getf result :status)))
                          (wire:wire-view-results ada))))
             (testing "a new view, and the hand-off to it"
               (let ((cy (wire:make-wire-view :principal "Cy" :reports '((:change . :value)))))
                 (join cy)
                 (ui:ui-hand-off run (wire:wire-view-id ada) (wire:wire-view-id cy))
                 (all)))
             (ok (zerop (leaks)))
             (ui:ui-send :unmarked run)
             (all)
             (ok (equal "s3cret" (prop (wire:wire-view-tree bo) (inside "t") :string))
                 "told again when the mark goes")
             (setf (fill-pointer sent) 0)
             (ui:ui-send :hidden run)
             (all)
             (ok (plusp (length sent)))
             (ok (zerop (leaks)) "the mark comes back, on a container"))
        (stop run)))))
