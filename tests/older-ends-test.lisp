(in-package #:ui-wire/tests)

;;; What an end of 1.0 and one of 1.1 are sent and send, to the character: older-ends.txt was
;;; recorded with ui-wire 0.8.0, before wire 1.2.

(defclass panel (ui:stack) ()
  (:documentation "A class of the program's own, which no view end knows."))

(defclass desk () ()
  (:documentation "A program with a class of its own, a list to drag in and an image by name."))

(defmethod ui:ui-init ((program desk)) (list :name "" :order '("a" "b")))

(defmethod ui:ui-update ((program desk) model message)
  (case (first message)
    (:name (list* :name (second message) model))
    (:dropped (list* :order (reverse (getf model :order)) model))
    (:only-a (list* :order '("a") model))
    (t model)))

(defun make-panel (children &rest props)
  (apply #'make-instance 'panel :children children props))

(defmethod ui:ui-view ((program desk) model)
  (ui:window
   (list (ui:text-input "name" :key "name" :value (getf model :name) :on-change '(:name))
         (ui:image "logo" :key "logo" :alt "The logo")
         (make-panel (loop for key in (getf model :order)
                           collect (ui:text key :key key :drag (list :item key)))
                     :key "panel" :on-drop '(:dropped) :drag '(:panel)))
   :key "w" :title "Desk"))

(defun carry (from to who note)
  "Every text of the channel FROM to the channel TO, each told to NOTE. True when there was one."
  (loop with some = nil
        for text = (wire:channel-receive from)
        while (stringp text)
        do (setf some t)
           (funcall note who text)
           (ignore-errors (wire:channel-send to text))
        finally (return some)))

(defun desk-texts (view-options &key endpoint-options (drop #'wire:wire-view-fire))
  "The texts of a session of the desk, `view: TEXT` and `run: TEXT` lines. A view made with
VIEW-OPTIONS, a function of the credential store, types, drops, loses its link, returns with
what waited, and has its credential revoked. DROP makes the drop: see WIRE-VIEW-FIRE."
  (let* ((run (hl:make-headless-ui (make-instance 'desk) :name "desk"))
         (store (wire:make-credential-store
                 :clock (constantly 1000)
                 :random (lambda (count)
                           (let ((octets (make-array count :element-type '(unsigned-byte 8))))
                             (dotimes (i count octets) (setf (aref octets i) (* 3 i)))))))
         (endpoint (apply #'wire:make-wire-endpoint run :run-id "desk-1" :credentials store
                                                        endpoint-options))
         (view (apply #'wire:make-wire-view :reports '((:change . :value))
                                            (funcall view-options store)))
         (lines '()))
    (unwind-protect
         (labels ((note (who text) (push (format nil "~A: ~A" who text) lines))
                  (session (body)
                    (multiple-value-bind (run-end run-side) (wire:make-memory-channel-pair)
                      (multiple-value-bind (view-end view-side) (wire:make-memory-channel-pair)
                        (let ((connection (wire:wire-accept endpoint run-end)))
                          (flet ((settle ()
                                   (loop while (progn
                                                 (ignore-errors (wire:wire-view-pump view))
                                                 (let ((there (carry view-side run-side "view" #'note)))
                                                   (wire:wire-pump connection)
                                                   (ui:ui-run-step run)
                                                   (wire:wire-pump connection)
                                                   (or (carry run-side view-side "run" #'note)
                                                       there))))))
                            (wire:wire-view-connect view view-end)
                            (settle)
                            (funcall body #'settle)
                            (settle)
                            (wire:channel-close view-end)
                            (wire:channel-close run-side)
                            (wire:wire-view-pump view)
                            (wire:wire-pump connection)))))))
           (session (lambda (settle)
                      (wire:wire-view-fire view '("w" "name") :change "Ada")
                      (funcall settle)
                      (funcall drop view '("w" "panel") :drop '(:item "a") :after "b")))
           (funcall drop view '("w" "panel") :drop '(:item "b") :on nil)
           (ui:ui-send '(:name "Bo") run)
           (ui:ui-run-step run)
           (session (lambda (settle)
                      (declare (ignore settle))
                      (dolist (credential (wire:list-credentials store))
                        (wire:revoke-credential store credential)))))
      (ui:ui-stop run))
    (nreverse lines)))

(defparameter *older-views*
  (list (list "1.0" (lambda (store) (list :token (wire:issue-credential store "old"))))
        (list "1.1" (lambda (store)
                      (list :token (wire:issue-credential store "laptop") :minor 1
                            :capabilities '(:catalog ("ui-protocol:window")))))
        (list "1.1, pairing" (lambda (store)
                               (list :pairing (wire:issue-pairing-code store "phone")))))
  "(name options): the views whose sessions are in older-ends.txt.")

(defun older-ends-text (&rest options)
  "The text of older-ends.txt, played now. OPTIONS: DESK-TEXTS's."
  (format nil "~{== ~A ==~%~{~A~%~}~}"
          (loop for (name view-options) in *older-views*
                append (list name (apply #'desk-texts view-options options)))))

(defun older-ends-pathname ()
  (asdf:system-relative-pathname "ui-wire" "tests/older-ends.txt"))

(deftest an-older-end-is-sent-and-sends-the-same-texts
  (ok (equal (older-ends-text) (file-text (older-ends-pathname)))))
