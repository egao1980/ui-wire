(in-package #:ui-wire/ws/tests)

;;; 0.12.0 (#30): what a view reported before the link broke is said again.

(defun reported (run view name)
  "The value of the fact NAME that RUN has of VIEW."
  (fourth (find name (ui:ui-view-facts run (wire:wire-view-id view)) :key #'third)))

(defun mentions-p (texts name)
  (some (lambda (text) (search name text)) texts))

(deftest a-fact-in-the-outbox-when-the-link-breaks
  (with-session (run endpoint box listener)
    (let* ((view (wire:make-wire-view :principal "Ada"))
           (connection (played-connection :open t))
           (channel (wws:make-ws-channel connection)))
      ;; The first link has a run the test plays, so that the write can be held.
      (wire:wire-view-connect view channel)
      (dolist (message '((:type :welcome :version (1 0) :run "run-0" :view 1 :class :full :commit 1)
                         (:type :frame :kind :tree :commit 1
                          :ops ((:create 1 ui:window ()) (:insert 0 1 0))
                          :seen 0 :keys ((1 "w")))))
        (arrive connection (wire:encode-message message)))
      (ok (eventually (lambda ()
                        (wire:wire-view-pump view)
                        (eq (wire:wire-view-link view) :connected))))
      (wire:wire-view-set-fact view :width 800)
      (ok (eventually (lambda () (mentions-p (box-list (sent connection)) "800"))))
      (setf (gate connection) nil)
      (wire:wire-view-set-fact view :width 640)
      (box-add (closes connection) 1006)
      (wire:channel-close channel)
      (wire:wire-view-pump view)
      (ok (eq (wire:wire-view-link view) :away))
      (join run endpoint box listener view)
      (ok (not (mentions-p (box-list (sent connection)) "640")) "it never left")
      (ok (eql (reported run view :width) 640))
      (wire:wire-view-close view))))

(deftest what-was-reported-as-the-socket-closed
  (with-session (run endpoint box listener)
    (let* ((view (wire:make-wire-view :principal "Ada"))
           (channel (join run endpoint box listener view)))
      (wire:wire-view-set-fact view :width 800)
      (settle run endpoint box view)
      (ok (eql (reported run view :width) 800))
      (wire:wire-view-set-fact view :width 640)
      (wire:wire-view-note view '("w" "name") '(:caret 2))
      (wire:channel-close channel)
      (settle run endpoint box view)
      (join run endpoint box listener view)
      (ok (eql (reported run view :width) 640))
      (ok (equal (ui:ui-restoration run (wire:wire-view-id view))
                 '((("w" "name") :caret 2))))
      (wire:wire-view-close view))))

;;; 0.13.0 (#33): rectangles over a socket. Nobody pumps the endpoint here.

(deftest rectangles-over-a-socket
  (let ((server nil) (width 100))
    (flet ((lay-out (views)
             (dolist (view views)
               (wire:wire-send-layout server view 1 `((2 0 0 ,width 40))))))
      (with-session (run endpoint box listener :after-turn #'lay-out)
        (setf server endpoint)
        (let* ((view (wire:make-wire-view :principal "Ada" :minor 3))
               (channel (join run endpoint box listener view)))
          (ok (equal (wire:wire-view-rectangle view '("w" "name")) '(0 0 100 40)))
          (dotimes (i 20)
            (setf width (+ 200 i))
            (lay-out '(1)))
          (settle run endpoint box view)
          (ok (equal (wire:wire-view-rectangle view '("w" "name")) '(0 0 219 40)) "the last one")
          (wire:channel-close channel)
          (settle run endpoint box view)
          (setf width 300)
          (join run endpoint box listener view)
          (ok (equal (wire:wire-view-rectangle view '("w" "name")) '(0 0 300 40)) "after a return")
          (wire:wire-view-close view))))))
