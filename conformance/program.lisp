(in-package #:ui-wire.conformance)

;;; The conformance program (UW contract): the one program every implementation of
;;; the run end has behind it when the run scripts are played.

(defclass conformance-program () ()
  (:documentation "The program the run scripts are written against: a name, a count, an alert."))

(defstruct (model (:copier copy-model))
  (name "" :type string)
  (count 0 :type integer)
  (asking nil)
  (swapped nil))

(defmethod ui-protocol:ui-init ((program conformance-program))
  (values (make-model) nil))

(defun changed (model &rest changes)
  "A copy of MODEL with CHANGES, a plist of :NAME, :COUNT, :ASKING and :SWAPPED."
  (let ((new (copy-model model)))
    (loop for (key value) on changes by #'cddr
          do (ecase key
               (:name (setf (model-name new) value))
               (:count (setf (model-count new) value))
               (:asking (setf (model-asking new) value))
               (:swapped (setf (model-swapped new) value))))
    new))

(defmethod ui-protocol:ui-update ((program conformance-program) model message)
  (destructuring-bind (kind &optional argument &rest more)
      (if (consp message) message (list message))
    (declare (ignore more))
    (case kind
      ((:name :rename) (values (changed model :name argument) nil))
      ((:save :save-again :bump) (values (changed model :count (1+ (model-count model))) nil))
      (:swap (values (changed model :swapped (not (model-swapped model))) nil))
      (:ask (values (changed model :asking t) nil))
      (:answered (values (changed model :asking nil) nil))
      (:quit (values model :quit))
      (t (values model nil)))))

(defmethod ui-protocol:ui-view ((program conformance-program) model)
  (ui-protocol:window
   (list* (ui-protocol:text-input "name" :key "name" :value (model-name model)
                                         :on-change '(:name))
          (ui-protocol:button "Save" :key "save"
                                     :on-click (if (model-swapped model) :save-again :save)
                                     :enabled (plusp (length (model-name model))))
          (ui-protocol:text (format nil "~D" (model-count model)) :key "count")
          (ui-protocol:button "Ask" :key "ask" :on-click :ask)
          (when (model-asking model)
            (list (ui-protocol:alert "Sure?" :key "alert" :on-close '(:answered)))))
   :key "w" :title "Conformance"))

(defparameter *offline-rules*
  '((:block :event :click :key-path ("w" "save")))
  "The offline rules of a conformance run.")

(defun make-conformance-run (&rest options
                             &key run-id authenticate (versions '(1)) admission-rules assets
                               after-turn
                             &allow-other-keys)
  "A headless run of the conformance program and its WIRE-ENDPOINT, as two values.
RUN-ID, AUTHENTICATE, VERSIONS, ADMISSION-RULES, ASSETS and AFTER-TURN are
MAKE-WIRE-ENDPOINT's; the other OPTIONS are MAKE-HEADLESS-UI's. The caller ends the run with
UI-STOP."
  (let ((run-options (copy-list options)))
    (dolist (key '(:run-id :authenticate :versions :admission-rules :assets :after-turn))
      (loop while (remf run-options key)))
    (let ((run (apply #'stack-ui-headless:make-headless-ui (make-instance 'conformance-program)
                      (append run-options (list :offline-rules (copy-tree *offline-rules*))))))
      (values run
              (ui-wire:make-wire-endpoint
               run :run-id run-id :authenticate authenticate :versions versions :assets assets
               :admission-rules (or admission-rules (ui-wire:wire-admission-rules))
               :after-turn after-turn)))))
