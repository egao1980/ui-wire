(in-package #:ui-wire/tests)

;;; Wire 1.3 (0.13.0, #33): where nodes go, for a view that solves no layout. The scripts of 1.3
;;; have the message at each end; here are both ends together, and ui-layout behind the run.

(deftest every-script-of-1.3-passes
  (dolist (script (conf:conformance-scripts :minor 3))
    (let ((report (conf:run-conformance-script script)))
      (ok (null (conf:conformance-report-failures report))
          (format nil "~A of the ~A end" (pathname-name script)
                  (first (last (pathname-directory script))))))))

(deftest the-scripts-of-1.3-are-apart
  (ok (= (length (conf:conformance-scripts :minor 3)) 10))
  (ok (null (intersection (append (conf:conformance-scripts) (conf:conformance-scripts :minor 2))
                          (conf:conformance-scripts :minor 3) :test #'equal))
      "an end of an older minor does not meet them by asking as before"))

;;; ---- Sending ----

(defun settled-view (run endpoint &rest options)
  "A view of 1.3, or as OPTIONS say, attached to ENDPOINT. Returns it and the connection."
  (let ((view (apply #'wire:make-wire-view (append options '(:minor 3 :principal "Ada")))))
    (values view (link-up run endpoint view))))

(deftest rectangles-go-to-the-view-they-are-for
  (with-run (run endpoint)
    (multiple-value-bind (one connection) (settled-view run endpoint)
      (multiple-value-bind (two other) (settled-view run endpoint)
        (ok (wire:wire-send-layout endpoint (wire:wire-view-id one) 1 '((2 0 0 180 40))))
        (settle run connection one)
        (settle run other two)
        (ok (equal (wire:wire-view-rectangle one '("w" "name")) '(0 0 180 40)))
        (ok (null (wire:wire-view-rectangle one '("w" "save"))) "nobody said")
        (ok (null (wire:wire-view-rectangle one '("w" "none"))) "no such node")
        (ok (null (wire:wire-view-rectangle two '("w" "name"))))
        (ok (eql (ui:ui-run-commit run) 1) "it is no commit")
        (setf (first (wire:wire-view-rectangle one '("w" "name"))) 99)
        (ok (equal (wire:wire-view-rectangle one '("w" "name")) '(0 0 180 40)) "a fresh list")))))

(deftest who-is-not-told
  (with-run (run endpoint)
    (flet ((send (view) (wire:wire-send-layout endpoint view 1 '((2 0 0 180 40)))))
      (ok (null (send 77)) "no such view")
      (testing "an end before 1.3"
        (dolist (minor '(0 1 2))
          (multiple-value-bind (view connection) (settled-view run endpoint :minor minor)
            (ok (null (send (wire:wire-view-id view))))
            (settle run connection view)
            (ok (null (wire:wire-view-rectangle view '("w" "name")))))))
      (testing "a view that has not acknowledged yet, and one that is away"
        (multiple-value-bind (connection peer) (attach run endpoint :minor 3 :principal "Ada")
          (let ((id (wire:wire-connection-view connection)))
            (ok (null (send id)))
            (say peer '(:type :ack :commit 1 :results 0))
            (turn run connection)
            (ok (send id))
            (wire:channel-close peer)
            (turn run connection)
            (ok (null (send id)))))))))

(deftest what-is-no-rectangle
  (with-run (run endpoint)
    (dolist (rectangles '(((2 0 0 1/2 1)) ((2 0 0 -1 1)) ((2 0 0 1)) ((2 0 0 1 1 1)) ((-2 0 0 1 1))
                          ((2 0 0 1 9007199254740993)) (2) ((2 0 0 1 . 1)) "2"))
      (ok (signals (wire:wire-send-layout endpoint 1 1 rectangles) 'type-error)
          (prin1-to-string rectangles)))
    (ok (signals (wire:make-wire-endpoint run :after-turn "solve") 'type-error))))

(deftest a-node-that-goes-while-its-rectangle-waits
  (with-run (run endpoint)
    (multiple-value-bind (connection peer) (attach run endpoint :minor 3 :principal "Ada")
      (say peer '(:type :ack :commit 1 :results 0))
      (send-program run '(:ask) connection)
      (wire:wire-send-layout endpoint 1 2 '((2 0 0 1 1)))
      (wire:wire-send-layout endpoint 1 2 '((2 0 0 2 2) (6 0 0 2 2)))
      (hear-all peer)
      (send-program run '(:answered) connection)
      (hear-all peer)
      (say peer '(:type :pong :n 1))
      (turn run connection)
      (ok (equal (first (hear-all peer))
                 '(:type :layout :commit 2 :rectangles ((2 (0 0 2 2)))))))))

;;; ---- After a turn ----

(deftest what-after-turn-is-told
  (let ((calls '()))
    (with-run (run endpoint :after-turn (lambda (lost) (push lost calls)))
      (flet ((calls () (shiftf calls '())))
        (multiple-value-bind (connection peer) (attach run endpoint :minor 3 :principal "Ada")
          (ok (equal (remove nil (calls)) '()) "a view that came has its facts to say yet")
          (wire:wire-pump connection)
          (ok (null (calls)) "nothing passed")
          (say peer '(:type :facts :facts ((:width 640))))
          (say peer '(:type :ack :commit 1 :results 0))
          (wire:wire-pump connection)
          (ok (equal (calls) '((1))) "once for all that waited")
          (say peer '(:type :facts :facts ((:width 800))))
          (wire:wire-pump connection)
          (ok (equal (calls) '(())))
          (say peer '(:type :resync))
          (wire:wire-pump connection)
          (ok (equal (calls) '((1)))))
        (testing "a view before 1.3 has none to lose"
          (multiple-value-bind (connection peer) (attach run endpoint :minor 2 :principal "Bo")
            (say peer '(:type :ack :commit 1 :results 0))
            (wire:wire-pump connection)
            (ok (null (remove nil (calls))))))))))

(deftest after-turn-may-fail-once
  (let ((lost '()) (failing t))
    (with-run (run endpoint :after-turn (lambda (views)
                                          (when (and views failing) (error "no solution"))
                                          (setf lost views)))
      (multiple-value-bind (connection peer) (attach run endpoint :minor 3 :principal "Ada")
        (say peer '(:type :ack :commit 1 :results 0))
        (ok (signals (wire:wire-pump connection) 'error))
        (setf failing nil)
        (say peer '(:type :ping))
        (wire:wire-pump connection)
        (ok (equal lost '(1)) "the view is still without its rectangles")))))

;;; ---- ui-layout behind the run ----

(defmacro with-workbench ((run endpoint) &body body)
  "BODY with the workbench of ui-layout's gallery, laid out for each view after each turn."
  (let ((layouts (gensym)))
    `(let* ((,run (hl:make-headless-ui (ui-layout/gallery:gallery-program :workbench)))
            (,layouts nil)
            (,endpoint (wire:make-wire-endpoint
                        ,run :run-id "run-1"
                        :after-turn (lambda (lost)
                                      (dolist (view lost)
                                        (ui-layout:repeat-view-layouts ,layouts view))
                                      (ui-layout:update-view-layouts ,layouts)))))
       (setf ,layouts (ui-layout:make-view-layouts
                       ,run (lambda (view commit rectangles)
                              (wire:wire-send-layout ,endpoint view commit rectangles))))
       (unwind-protect (progn ,@body)
         (stop ,run)))))

(defun report-size (view width height)
  (wire:wire-view-set-fact view (ui-layout:layout-fact-name '("main" "work") :width) width)
  (wire:wire-view-set-fact view (ui-layout:layout-fact-name '("main" "work") :height) height))

(defun panels (view)
  (loop for key in '("nav" "editor" "side")
        collect (wire:wire-view-rectangle view (list "main" "work" key))))

(deftest layouts-of-two-views
  (with-workbench (run endpoint)
    (multiple-value-bind (wide connection) (settled-view run endpoint)
      (multiple-value-bind (narrow other) (settled-view run endpoint)
        (flet ((settle-both ()
                 (settle run connection wide)
                 (settle run other narrow)
                 (settle run connection wide)))
          (report-size wide 1000 600)
          (report-size narrow 700 300)
          (settle-both)
          (ok (equal (panels wide) '((0 0 240 600) (248 0 504 600) (760 0 240 600))))
          (ok (equal (panels narrow) '((0 0 142 300) (150 0 400 300) (558 0 142 300))))
          (testing "a drag of one view is a new tree for both, and then its rectangles"
            (wire:wire-view-fire narrow '("main" "tools" "toggle-side") :click)
            (settle-both)
            (ok (equal (panels wide) '((0 0 240 600) (248 0 752 600) nil)))
            (ok (equal (panels narrow) '((0 0 240 300) (248 0 452 300) nil))))
          (testing "a return: the size that was lost with the link counts"
            (report-size wide 900 600)
            (break-unread run connection wide)
            (setf connection (link-up run endpoint wide))
            (ok (equal (panels wide) '((0 0 240 600) (248 0 652 600) nil)))))))))

(deftest a-layout-for-a-connection-that-is-served
  (with-workbench (run endpoint)
    (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
      (let ((view (wire:make-wire-view :minor 3 :principal "Ada"))
            (connection (wire:wire-accept endpoint ours)))
        (wire:wire-serve connection)
        (wire:wire-view-connect view theirs)
        (report-size view 1000 600)
        (flet ((eventually (expected)
                 (wait-until (lambda ()
                               (wire:wire-view-pump view)
                               (equal (panels view) expected))
                             :run run :seconds 5)))
          (ok (eventually '((0 0 240 600) (248 0 504 600) (760 0 240 600))))
          (report-size view 1000 500)
          (ok (eventually '((0 0 240 500) (248 0 504 500) (760 0 240 500)))))
        (wire:wire-view-close view)))))
