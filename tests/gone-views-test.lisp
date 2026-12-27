(in-package #:ui-wire/tests)

;;; 0.15.0 (#39): the records of the views that were given up. The run keeps the record of a
;;; view that is gone, for a hand-off. The endpoint bounds how many.

(defclass heir (shelf)
  ((gone :initform '() :accessor heir-gone :documentation "The views it heard to be gone, newest first."))
  (:documentation "A SHELF that lays the notes of each view that is gone over its own display's."))

(defmethod ui:ui-subscriptions ((program heir) model)
  (declare (ignore model))
  (list (ui:view-event '(:link))))

(defmethod ui:ui-update ((program heir) model message)
  (cond ((not (eq (first message) :link)) message)
        ((eq (second message) :detach)
         (push (third message) (heir-gone program))
         (values model (ui:hand-off (third message) :display)))
        (t model)))

(defun note-as (run connection peer name)
  (ok (null (say-notes run connection peer (list (list (list "note" name) :caret 1))))))

(defun stay (run endpoint name &rest hello)
  "A peer says HELLO and notes NAME. Returns its view, the connection and the peer's end."
  (multiple-value-bind (connection peer) (apply #'attach-read run endpoint hello)
    (note-as run connection peer name)
    (values (wire:wire-connection-view connection) connection peer)))

(defun leave (run connection peer)
  (say peer '(:type :bye))
  (turn run connection))

(defun visit (run endpoint name &rest hello)
  "A peer says HELLO, notes NAME and says bye. Returns the view it had."
  (multiple-value-bind (view connection peer) (apply #'stay run endpoint name hello)
    (leave run connection peer)
    view))

(defun visits (run endpoint n &rest hello)
  (loop for i below n collect (apply #'visit run endpoint i hello)))

(defun kept (run views)
  "Those of VIEWS whose record RUN has."
  (remove-if-not (lambda (view) (ui:ui-restoration run view)) views))

(defun drop-link (run connection peer)
  (wire:channel-close peer)
  (turn run connection))

(deftest the-records-of-gone-views-are-bounded
  (with-shelf (run endpoint :max-gone-views 3)
    (let ((views (visits run endpoint 10)))
      (ok (equal (kept run views) (last views 3)) "the newest are kept")
      (ok (equal (notes-of run (first (last views))) '(("note" 9)))))))

(deftest the-default-and-no-bound-of-gone-views
  (with-shelf (run endpoint)
    (let ((views (visits run endpoint 70)))
      (ok (equal (kept run views) (last views 64)))))
  (with-shelf (run endpoint :max-gone-views nil)
    (let ((views (visits run endpoint 70)))
      (ok (equal (kept run views) views))))
  (with-shelf (run endpoint)
    (dolist (bound '(0 -1 1.5 "3"))
      (ok (signals (wire:make-wire-endpoint run :max-gone-views bound) 'type-error)))))

(deftest a-view-without-notes-takes-no-place
  (with-shelf (run endpoint :max-gone-views 2)
    (let ((views (visits run endpoint 2)))
      (dotimes (i 5)
        (multiple-value-bind (connection peer) (attach run endpoint)
          (leave run connection peer)))
      (ok (equal (kept run views) views)))))

(deftest views-that-may-come-back-keep-their-records
  (with-shelf (run endpoint :max-gone-views 1)
    (let ((here (stay run endpoint "here")))
      (multiple-value-bind (away connection peer) (stay run endpoint "away")
        (drop-link run connection peer)
        (let ((gone (visits run endpoint 5)))
          (ok (equal (kept run (list* here away gone)) (list* here away (last gone)))))
        (let ((restored (of-type :restoration
                                 (nth-value 2 (attach run endpoint :view away :run "run-1")))))
          (ok (equal (getf (first restored) :entries) '((("note" "away") :caret 1)))
              "the one that was away is told its notes"))))))

;;; ---- The ways a view ends ----

(defun end-by (how run endpoint view connection peer revoke)
  "End VIEW, of CONNECTION and PEER. REVOKE takes its credential back."
  (ecase how
    (:bye (leave run connection peer))
    (:closed (ui:ui-detach-view run view)
     (turn run connection))
    (:closed-while-away (drop-link run connection peer)
     (ui:ui-detach-view run view)
     (turn run))
    (:timeout (drop-link run connection peer)
     (ok (ui:ui-restoration run view) "it may come back")
     (hl:ui-advance run 31)
     (turn run))
    (:revoked (funcall revoke)
     (turn run connection))
    (:revoked-while-away (drop-link run connection peer)
     (funcall revoke)
     (turn run (dial endpoint)))
    (:revoked-before-a-frame (funcall revoke)
     (ui:ui-send '("box-9") run)
     (dotimes (i 3) (hl:ui-step run)))))

(deftest-parametrize the-record-of-a-view-counts-however-it-ended
    ((how) :ids ("bye" "closed by the program" "closed while away" "its time ran out"
                 "revoked" "revoked while away" "revoked before a frame")
     (:bye) (:closed) (:closed-while-away) (:timeout)
     (:revoked) (:revoked-while-away) (:revoked-before-a-frame))
  (let* ((store (clocked-store))
         (first-token (wire:issue-credential store "laptop")))
    (multiple-value-bind (token credential) (wire:issue-credential store "phone")
      (call-with-shelf
       (lambda (run endpoint)
         (let ((before (visit run endpoint "before" :token first-token :minor 1)))
           (multiple-value-bind (view connection peer)
               (stay run endpoint "after" :token token :minor 1)
             (ok (equal (kept run (list before view)) (list before view)))
             (end-by how run endpoint view connection peer
                     (lambda () (wire:revoke-credential store credential)))
             (ok (eq (ui:ui-view-link run view) :detached))
             (ok (equal (kept run (list before view)) (list view))))))
       (list :max-gone-views 1 :credentials store)
       :away-timeout 30))))

(deftest a-view-the-program-gives-up-for-an-error-counts
  ;; What the program commits has no wire form, and it answers with DETACH-VIEW.
  (let* ((run (hl:make-headless-ui (make-instance 'unwritable-program)))
         (endpoint (wire:make-wire-endpoint run :run-id "run-1" :max-gone-views 1)))
    (unwind-protect
         (let ((before (visit run endpoint "before"))
               (view (stay run endpoint "after")))
           (handler-bind ((ui:ui-transport-error (lambda (condition)
                                                   (declare (ignore condition))
                                                   (invoke-restart 'ui:detach-view))))
             (ui:ui-send (list :v (list 1 (make-hash-table))) run)
             (dotimes (i 2) (hl:ui-step run)))
           (ok (eq (ui:ui-view-link run view) :detached))
           (ok (equal (kept run (list before view)) (list view))))
      (stop run))))

(defun saved (&rest views)
  "The :RESTORATION of a run that has a record for each of VIEWS."
  (loop for view in views collect (list view (list (list "note" view) :caret 1))))

(deftest a-refused-attach-gives-no-view-up
  (call-with-shelf
   (lambda (run endpoint)
     (dotimes (i 3)
       (ok (equal (types (nth-value 2 (attach run endpoint :view "laptop"))) '(:refused))))
     (let ((gone (visits run endpoint 3 :token "ann")))
       (ok (equal (kept run (list* "laptop" gone)) (list* "laptop" (last gone)))
           "the saved record waits for its view")))
   (list :max-gone-views 1 :authenticate (lambda (hello) (getf hello :token)))
   :restoration (saved "laptop")))

(deftest a-half-finished-attach
  (flet ((half-attach (run endpoint how)
           (multiple-value-bind (ours peer) (wire:make-memory-channel-pair)
             (let ((connection
                     (wire:wire-accept endpoint
                                       (if (eq how :welcome-lost)
                                           (make-instance 'faulty
                                                          :inner ours :operation :send
                                                          :fault (lambda (text)
                                                                   (declare (ignore text))
                                                                   (error 'wire:wire-channel-closed)))
                                           ours))))
               (say peer '(:type :hello :versions (1) :view "laptop"))
               (when (eq how :gone-before) (wire:channel-close peer))
               (wire:wire-pump connection)
               (wire:channel-close peer)
               (turn run connection)))))
    (testing "a peer that is gone before its hello is judged had no view"
      (call-with-shelf
       (lambda (run endpoint)
         (half-attach run endpoint :gone-before)
         (ok (null (ui:ui-views run)))
         (visits run endpoint 3)
         (ok (kept run '("laptop"))))
       '(:max-gone-views 1) :restoration (saved "laptop") :away-timeout 30))
    (testing "one that never got the welcome is away, and counts when its time has run out"
      (call-with-shelf
       (lambda (run endpoint)
         (half-attach run endpoint :welcome-lost)
         (ok (eq (ui:ui-view-link run "laptop") :away))
         (let ((gone (visits run endpoint 3)))
           (ok (equal (kept run (list* "laptop" gone)) (list* "laptop" (last gone))))
           (hl:ui-advance run 31)
           (turn run)
           (ok (equal (kept run (list* "laptop" gone)) '("laptop")))
           (visit run endpoint "next")
           (ok (null (kept run '("laptop"))))))
       '(:max-gone-views 1) :restoration (saved "laptop") :away-timeout 30))))

(deftest the-end-of-the-run-drops-no-record
  ;; Every view ends with the run. A program that saves the records does it then.
  (with-shelf (run endpoint :max-gone-views 1)
    (let ((views (list (stay run endpoint "a") (stay run endpoint "b") (stay run endpoint "c"))))
      (ui:ui-stop run)
      (hl:ui-step run)
      (ok (not (ui:ui-run-live-p run)))
      (ok (equal (kept run views) views)))))

;;; ---- The hand-off ----

(deftest a-program-that-hears-of-the-end-still-has-the-record
  ;; Three views say bye before the program hears of the first, and one record may stay.
  (let* ((program (make-instance 'heir))
         (run (hl:make-headless-ui program))
         (endpoint (wire:make-wire-endpoint run :run-id "run-1" :max-gone-views 1)))
    (unwind-protect
         (let ((stays (loop for name in '("a" "b" "c")
                            collect (multiple-value-list (stay run endpoint name)))))
           (loop for (nil nil peer) in stays do (say peer '(:type :bye)))
           (apply #'turn run (mapcar #'second stays))
           (ok (equal (reverse (heir-gone program)) (mapcar #'first stays)))
           (ok (equal (notes-of run :display) '(("note" "a") ("note" "b") ("note" "c")))
               "it had the record of each")
           (ok (equal (kept run (mapcar #'first stays)) (last (mapcar #'first stays)))))
      (stop run))))

(deftest the-records-of-the-programs-own-views-are-its-own
  (with-shelf (run endpoint :max-gone-views 1)
    (ui:ui-attach-view run :id "native")
    (ui:ui-report-restoration run "native" '((("note" "native") :caret 1)))
    (ui:ui-report-restoration run :display '((("note" "display") :caret 1)))
    (ui:ui-detach-view run "native")
    (let* ((other (wire:make-wire-endpoint run :run-id "run-1" :max-gone-views 1))
           (others (visit run other "other")))
      (visits run endpoint 5)
      (ok (equal (kept run (list "native" :display others)) (list "native" :display others))
          "nor does one endpoint drop what another left"))))

;;; ---- Several peers ----

(defun crowd-out (run endpoint quiet loud)
  "A peer that says the hello QUIET comes once, then one that says LOUD twenty times. True when
the quiet one's record is there and the rest is the loud one's newest; the second value is true
when the newest of all are there."
  (let* ((first (apply #'visit run endpoint "quiet" quiet))
         (views (apply #'visits run endpoint 20 loud))
         (kept (kept run (list* first views))))
    (values (equal kept (list* first (last views 2)))
            (equal kept (last views 3)))))

(deftest a-peer-pushes-out-its-own-records-first
  (testing "by the principal that AUTHENTICATE says"
    (with-shelf (run endpoint :max-gone-views 3
                              :authenticate (lambda (hello) (getf hello :token)))
      (ok (crowd-out run endpoint '(:token "ann") '(:token "bob")))))
  (testing "by the principal of a credential, whichever credential it is"
    (let* ((store (clocked-store))
           (ann (wire:issue-credential store "laptop" :principal "ann"))
           (bobs (loop for device in '("phone" "tablet")
                       collect (wire:issue-credential store device :principal "bob"))))
      (with-shelf (run endpoint :max-gone-views 3 :credentials store)
        (let ((quiet (visit run endpoint "quiet" :token ann))
              (views (loop for i below 20
                           collect (visit run endpoint i :token (elt bobs (mod i 2))))))
          (ok (equal (kept run (list* quiet views)) (list* quiet (last views 2))))))))
  (testing "by the credential, when it names nobody"
    (let* ((store (clocked-store))
           (laptop (wire:issue-credential store "laptop"))
           (phone (wire:issue-credential store "phone")))
      (with-shelf (run endpoint :max-gone-views 3 :credentials store)
        (ok (crowd-out run endpoint (list :token laptop) (list :token phone))))))
  (testing "those who say no name are one peer beside the others"
    (with-shelf (run endpoint :max-gone-views 3)
      (ok (crowd-out run endpoint '(:principal "ann") '())))))

(deftest peers-that-cannot-be-told-apart
  (testing "nobody says who they are: the newest stay"
    (with-shelf (run endpoint :max-gone-views 3)
      (ok (nth-value 1 (crowd-out run endpoint '() '())))))
  (testing "with one record for each name the oldest goes"
    (with-shelf (run endpoint :max-gone-views 3)
      (let ((views (loop for i below 6
                         collect (visit run endpoint i :principal (format nil "p~D" i)))))
        (ok (equal (kept run views) (last views 3)))))))

(deftest a-quiet-person-whose-connection-dropped
  (call-with-shelf
   (lambda (run endpoint)
     (multiple-value-bind (old connection peer) (stay run endpoint "draft" :token "ann")
       (drop-link run connection peer)
       (visits run endpoint 20 :token "bob")
       (ok (kept run (list old)) "while she may come back")
       (hl:ui-advance run 61)
       (turn run)
       (visits run endpoint 20 :token "bob")
       (ok (eq (ui:ui-view-link run old) :detached))
       (let ((new (wire:wire-connection-view (attach run endpoint :token "ann"))))
         (ok (equal (ui:ui-hand-off run old new) '((("note" "draft") :caret 1)))
             "and when she came too late, for the view she has now"))))
   (list :max-gone-views 3 :authenticate (lambda (hello) (getf hello :token)))
   :away-timeout 60))

(deftest a-record-of-secrets-alone-counts
  ;; UI-RESTORATION does not show what it leaves out. The record is there all the same.
  (let* ((run (hl:make-headless-ui (make-instance 'login)))
         (endpoint (wire:make-wire-endpoint run :run-id "run-1" :max-gone-views 1)))
    (flet ((secret (view) (ui:ui-restoration run view :secrets t)))
      (unwind-protect
           (let ((views (loop for pin in '("1111" "2222" "3333")
                              collect (multiple-value-bind (connection peer) (attach-read run endpoint)
                                        (let ((view (wire:wire-connection-view connection)))
                                          (say-notes run connection peer
                                                     (list (list '("w" "o") :value pin)))
                                          (ok (secret view))
                                          (leave run connection peer)
                                          view)))))
             (ok (equal (remove-if-not #'secret views) (last views))))
        (stop run)))))
