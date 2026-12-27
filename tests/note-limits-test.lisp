(in-package #:ui-wire/tests)

;;; 0.14.0 (#36): the notes one view may have at the run end, and the size of one.

(defclass shelf () ()
  (:documentation "A window of boxes. Its model is a list of the names of the boxes; a message
is a new one."))

(defmethod ui:ui-init ((program shelf)) (loop for i below 4 collect (format nil "box-~D" i)))

(defmethod ui:ui-update ((program shelf) model message)
  (declare (ignore model))
  message)

(defmethod ui:ui-view ((program shelf) model)
  (ui:window (loop for name in model collect (ui:stack (list (ui:text name :key "label")) :key name))
             :key "w"))

(defun call-with-shelf (function endpoint-options &rest run-options)
  "FUNCTION on a run of a SHELF and an endpoint made with ENDPOINT-OPTIONS."
  (let ((run (apply #'hl:make-headless-ui (make-instance 'shelf) run-options)))
    (unwind-protect
         (funcall function run
                  (apply #'wire:make-wire-endpoint run :run-id "run-1" endpoint-options))
      (stop run))))

(defmacro with-shelf ((run endpoint &rest endpoint-options) &body body)
  `(call-with-shelf (lambda (,run ,endpoint) ,@body) (list ,@endpoint-options)))

(defun box (i)
  "The key path of the box I."
  (list "w" (format nil "box-~D" i)))

(defun box-notes (from below &optional (caret 1))
  (loop for i from from below below collect (list (box i) :caret caret)))

(defun notes-of (run view)
  "The key paths of the record RUN holds for VIEW."
  (mapcar #'first (ui:ui-restoration run view)))

(defun attach-read (run endpoint &rest hello)
  "ATTACH a peer that has acknowledged the tree: what it says from now on is news."
  (multiple-value-bind (connection peer) (apply #'attach run endpoint hello)
    (say peer (list :type :ack :commit (ui:ui-run-commit run) :results 0))
    (turn run connection)
    (values connection peer)))

(defun say-notes (run connection peer entries &rest keys)
  "The peer says ENTRIES in one message. Returns the reason and the text of each answer."
  (say peer (list* :type :restoration :entries entries keys))
  (turn run connection)
  (loop for message in (hear-all peer)
        collect (list (getf message :type) (getf message :reason) (getf message :of)
                      (getf message :text))))

(defparameter *three-notes* '((:error :malformed "restoration" "a view may have 3 notes")))

(deftest a-view-has-a-bounded-number-of-notes
  (with-shelf (run endpoint :max-notes 3)
    (multiple-value-bind (connection peer) (attach-read run endpoint)
      (let ((view (wire:wire-connection-view connection)))
        (flet ((say-them (entries &rest keys) (apply #'say-notes run connection peer entries keys)))
          (ok (equal (say-them (append (box-notes 0 4) (list (list '("w") :caret 1)))) *three-notes*)
              "one answer to the message")
          (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2)))
              "those before the limit are taken")
          (ok (null (say-them (box-notes 1 2 7))) "one it has may change")
          (ok (equal (rest (assoc (box 1) (ui:ui-restoration run view) :test #'equal)) '(:caret 7)))
          (ok (equal (say-them (box-notes 3 4)) *three-notes*))
          (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2))) "what is kept stays")
          (ok (null (say-them (list (list (box 0)) (list (box 3) :caret 1))))
              "or go, and another comes")
          (ok (equal (notes-of run view) (list (box 1) (box 2) (box 3))))
          (testing "a whole new record"
            (ok (equal (say-them (box-notes 0 4) :replace t) *three-notes*))
            (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2)))))
          (testing "a message the run rejects has one answer too"
            (ok (equal (say-them (cons '(() :caret 1) (box-notes 0 4)) :replace t)
                       '((:error :malformed "restoration" "malformed"))))
            (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2)))))
          (ok (eq (wire:wire-connection-state connection) :attached) "the session goes on"))))))

(deftest a-node-that-is-gone-frees-its-place
  (with-shelf (run endpoint :max-notes 3)
    (multiple-value-bind (connection peer) (attach-read run endpoint)
      (let ((view (wire:wire-connection-view connection)))
        (flet ((say-them (entries) (say-notes run connection peer entries)))
          (say-them (box-notes 0 3))
          (ui:ui-send '("box-0" "box-2" "box-3") run)
          (turn run connection)
          (hear-all peer)
          (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2)))
              "a node may come back: its note stays while there is room")
          (ok (null (say-them (box-notes 3 4))))
          (ok (equal (notes-of run view) (list (box 0) (box 2) (box 3))))
          (ok (equal (say-them (list (list (append (box 0) '("label")) :caret 1))) *three-notes*)
              "no other is gone")
          (testing "a node that never was has no more right to one"
            (ok (null (say-them (list (list (box 0))))))
            (ok (null (say-them '((("no" 1) :caret 1)))))
            (ok (null (say-them '((("no" 2) :caret 1)))))
            (ok (equal (notes-of run view) (list (box 2) (box 3) '("no" 2))))
            (ok (null (say-them (box-notes 0 1))))
            (ok (equal (notes-of run view) (list (box 2) (box 3) (box 0))))
            (ok (equal (say-them '((("no" 3) :caret 1))) *three-notes*))))))))

(deftest a-view-of-a-part-has-the-key-paths-of-the-whole
  (with-shelf (run endpoint :max-notes 1)
    (multiple-value-bind (connection peer) (attach-read run endpoint :root (box 1))
      (let ((label (append (box 1) '("label"))))
        (ok (null (say-notes run connection peer (list (list label :caret 1)))))
        (ok (equal (say-notes run connection peer (box-notes 1 2))
                   '((:error :malformed "restoration" "a view may have 1 notes")))
            "the label is there")
        (ok (equal (notes-of run (wire:wire-connection-view connection)) (list label)))))))

(deftest a-greedy-view-costs-no-other-its-notes
  (with-shelf (run endpoint :max-notes 3)
    (multiple-value-bind (connection peer) (attach-read run endpoint)
      (multiple-value-bind (other greedy) (attach-read run endpoint)
        (let ((view (wire:wire-connection-view connection)))
          (say-notes run connection peer (box-notes 0 2))
          (dotimes (i 20) (say-notes run other greedy (list (list (list "no" i) :caret i))))
          (ok (equal (notes-of run (wire:wire-connection-view other))
                     '(("no" 17) ("no" 18) ("no" 19))))
          (ok (equal (say-notes run other greedy (box-notes 0 4)) *three-notes*))
          (ok (equal (notes-of run view) (list (box 0) (box 1))) "the limit is each view's own")
          (ok (null (say-notes run connection peer (box-notes 2 3))) "and so is the room")
          (ok (equal (notes-of run view) (list (box 0) (box 1) (box 2)))))))))

(deftest a-note-has-a-bounded-size
  (with-shelf (run endpoint :max-note-size 60)
    (multiple-value-bind (connection peer) (attach-read run endpoint)
      (let ((view (wire:wire-connection-view connection))
            (long (make-string 60 :initial-element #\x)))
        (ok (null (say-notes run connection peer (box-notes 0 1))))
        (ok (equal (say-notes run connection peer (list (list (box 0) :selected long)
                                                        (list (list long) :caret 1)
                                                        (list (box 1) :caret 1)))
                   '((:error :malformed "restoration" "a note may have 60 characters"))))
        (ok (equal (ui:ui-restoration run view) (append (box-notes 0 1) (box-notes 1 2)))
            "the state the run had stays, and the rest of the message is taken")))))

(deftest the-default-is-the-notes-a-view-keeps
  (with-shelf (run endpoint)
    (ui:ui-send (loop for i below 1025 collect (format nil "box-~D" i)) run)
    (multiple-value-bind (connection peer) (attach run endpoint)
      (turn run connection)
      (hear-all peer)
      (ok (null (say-notes run connection peer (box-notes 0 1024))))
      (ok (equal (say-notes run connection peer (box-notes 1024 1025))
                 '((:error :malformed "restoration" "a view may have 1024 notes"))))))
  (with-shelf (run endpoint :max-notes nil :max-note-size nil)
    (multiple-value-bind (connection peer) (attach run endpoint)
      (hear-all peer)
      (ok (null (say-notes run connection peer
                           (list* (list (box 0) :selected (make-string 70000 :initial-element #\x))
                                  (box-notes 1 1100)))))
      (ok (= (length (notes-of run (wire:wire-connection-view connection))) 1100))))
  (with-run (run endpoint)
    (ok (signals (wire:make-wire-endpoint run :max-notes 0) 'type-error))
    (ok (signals (wire:make-wire-endpoint run :max-note-size "4096") 'type-error))))

(defun said-to-returning-view (run endpoint view notes)
  "What the run says to a peer that returns as VIEW and says NOTES."
  (multiple-value-bind (connection peer)
      (attach run endpoint :principal "Ada" :view (wire:wire-view-id view)
                           :run "run-1" :commit (wire:wire-view-commit view))
    (say peer (list :type :restoration :entries notes))
    (turn run connection)
    (prog1 (hear-all peer)
      (wire:wire-connection-close connection))))

(deftest a-return-with-every-note-stays-within-the-limit
  (with-shelf (run endpoint)
    (let* ((view (wire:make-wire-view :principal "Ada"))
           (connection (link-up run endpoint view))
           (id (wire:wire-view-id view)))
      ;; The view forgets what it noted first, the run what has no node: they differ.
      (loop for (key-path . state) in (box-notes 0 1200)
            do (wire:wire-view-note view key-path state))
      (settle run connection view)
      (ok (= (length (notes-of run id)) 1024))
      (ok (subsetp (box-notes 0 4) (ui:ui-restoration run id) :test #'equal)
          "the notes of nodes that are there stay")
      (break-unread run connection view)
      (let ((before (ui:ui-restoration run id)))
        (ok (null (said-to-returning-view run endpoint view (box-notes 176 1200)))
            "the view is not told off for it")
        (ok (equal (ui:ui-restoration run id) before) "and the run has what it had"))
      (setf connection (link-up run endpoint view))
      (wire:wire-view-note view (box 2) '(:caret 9))
      (settle run connection view)
      (ok (equal (rest (assoc (box 2) (ui:ui-restoration run id) :test #'equal)) '(:caret 9))
          "the person's view goes on"))))

(deftest a-record-from-elsewhere-does-not-lock-a-view-out
  (call-with-shelf
   (lambda (run endpoint)
     (multiple-value-bind (connection peer) (attach-read run endpoint :view "laptop")
       (ok (null (say-notes run connection peer (box-notes 0 2))))
       (ok (equal (notes-of run "laptop")
                  '(("old" 2) ("old" 3) ("old" 4) ("w" "box-0") ("w" "box-1")))
           "two that were there made room for two")))
   '(:max-notes 5)
   :restoration (list (cons "laptop" (loop for i below 5 collect (list (list "old" i) :caret i))))))
