(in-package #:ui-wire/tests)

;;; The conformance suite: tests/conformance/ is data any implementation of an
;;; end replays. Here the reference ends of this system replay it.

(defparameter *run-scripts*
  '("ack-watermark" "at-most-once" "attach-tree" "away-timeout" "break-return" "bye"
    "denied" "denied-attach" "empty-frame" "end-frame" "events-results" "facts"
    "malformed" "not-attached" "ops-frames" "other-run" "queued-stale" "restoration"
    "resync" "return-principal" "return-unread" "second-hello" "take-over" "token" "unknown-message"
    "version-refused")
  "The scripts for an implementation of the run end.")

(defparameter *view-scripts*
  '("away-outbox" "connecting-drop" "credential-unasked" "end" "fire-ack" "gap-resync"
    "held-set" "hello" "hello-minor" "link-detached" "new-run" "no-echo" "pairing"
    "pairing-no-credential" "pairing-once" "pairing-refused" "refused-version" "reports"
    "return-expired" "return-replay" "return-report" "return-revoked" "session-expired" "session-revoked"
    "tree-then-ops" "unknown-message")
  "The scripts for an implementation of the view end.")

(defun file-text (pathname)
  "The text of PATHNAME as UTF-8, without CR (a Windows checkout)."
  (with-open-file (in pathname :external-format :utf-8)
    (remove #\Return
            (with-output-to-string (out)
              (loop for line = (read-line in nil)
                    while line
                    do (write-line line out))))))

(defun script-names (pathnames)
  (sort (mapcar #'pathname-name pathnames) #'string<))

(defun script-named (name end)
  (find name (conf:conformance-scripts :end end) :key #'pathname-name :test #'string=))

(defun member-of (object key)
  "The value of KEY in a decoded JSON object."
  (gethash key object))

(deftest the-scripts-are-files-any-language-reads
  (ok (equal (script-names (conf:conformance-scripts :end :run)) *run-scripts*))
  (ok (equal (script-names (conf:conformance-scripts :end :view)) *view-scripts*))
  (ok (= (length (conf:conformance-scripts)) (+ (length *run-scripts*) (length *view-scripts*)))
      "without :end, both")
  (ok (every #'pathnamep (conf:conformance-scripts)))
  (dolist (end '(:run :view))
    (dolist (pathname (conf:conformance-scripts :end end))
      (let ((script (json:decode (file-text pathname))))
        (ok (and (equal (member-of script "name") (pathname-name pathname))
                 (equal (member-of script "end") (wire:wire-name end))
                 (stringp (member-of script "about"))
                 (plusp (length (member-of script "steps"))))
            (format nil "~(~A~)/~A.json has name, end, about and steps" end (pathname-name pathname)))))))

(deftest the-reference-run-end-passes-every-run-script
  (dolist (pathname (conf:conformance-scripts :end :run))
    (let ((report (conf:run-conformance-script pathname)))
      (ok (conf:conformance-report-passed-p report)
          (format nil "run/~A~@[ ~S~]" (pathname-name pathname)
                  (conf:conformance-report-failures report))))))

(deftest the-reference-view-end-passes-every-view-script
  (dolist (pathname (conf:conformance-scripts :end :view))
    (let ((report (conf:run-conformance-script pathname)))
      (ok (conf:conformance-report-passed-p report)
          (format nil "view/~A~@[ ~S~]" (pathname-name pathname)
                  (conf:conformance-report-failures report))))))

(deftest a-report-says-what-ran
  (let ((report (conf:run-conformance-script (script-named "attach-tree" :run))))
    (ok (conf:conformance-report-passed-p report))
    (ok (null (conf:conformance-report-failures report)))
    (ok (equal (conf:conformance-report-script report) "attach-tree"))))

(deftest a-script-leaves-no-run-behind
  (let ((before (length (ui:ui-runs))))
    (conf:run-conformance-script (script-named "events-results" :run))
    (conf:run-conformance-script (script-named "events-results" :run))
    (ok (= (length (ui:ui-runs)) before) "the reference run is stopped after each script")))

;;; ---- An end that is wrong ----

(defclass silent-end ()
  ((peers :initform '() :accessor peers))
  (:documentation "An end under test that takes every message and never answers."))

(defmethod conf:conformance-connect ((harness silent-end))
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (push theirs (peers harness))
    ours))

(defmethod conf:conformance-break ((harness silent-end))
  (mapc #'wire:channel-close (peers harness)))

(defmethod conf:conformance-do ((harness silent-end) op step)
  (declare (ignore op step))
  nil)

(defmethod conf:conformance-settle ((harness silent-end))
  nil)

(deftest the-report-of-a-wrong-end-names-the-failing-step
  (testing "an end that never answers fails at the first expect"
    (let* ((report (conf:run-conformance-script (script-named "attach-tree" :run)
                                                :harness (make-instance 'silent-end)))
           (failure (first (conf:conformance-report-failures report))))
      (ok (not (conf:conformance-report-passed-p report)))
      (ok (= (length (conf:conformance-report-failures report)) 1) "the runner stops at the first failure")
      (ok (eql (getf failure :step) 1) "steps count from 0: the hello is step 0")
      (ok (equal (member-of (getf failure :expected) "type") "welcome") "the pattern it wanted")
      (ok (null (getf failure :got)) "and what it got: nothing")))
  (testing "an expectation the reference end does not meet"
    (let* ((script (json:decode
                    "{\"name\":\"wrong\",\"end\":\"run\",\"about\":\"a wrong expectation\",\"steps\":[{\"send\":{\"type\":\"hello\",\"versions\":[1]}},{\"expect\":{\"type\":\"welcome\",\"view\":1}},{\"expect\":{\"type\":\"frame\",\"kind\":\"ops\"}},{\"expect-none\":true}]}"))
           (report (conf:run-conformance-script script))
           (failure (first (conf:conformance-report-failures report))))
      (ok (not (conf:conformance-report-passed-p report)))
      (ok (equal (conf:conformance-report-script report) "wrong"))
      (ok (eql (getf failure :step) 2))
      (ok (equal (member-of (getf failure :got) "kind") "tree") "got is the message as JSON"))))

(deftest patterns
  (flet ((passes (steps)
           (conf:conformance-report-passed-p
            (conf:run-conformance-script
             (json:decode (format nil "{\"name\":\"p\",\"end\":\"run\",\"about\":\"\",\"steps\":[{\"send\":{\"type\":\"hello\",\"versions\":[1]}},~A]}"
                                  steps))))))
    (ok (passes "{\"expect\":{\"type\":\"welcome\"}}") "keys the pattern leaves out are not compared")
    (ok (not (passes "{\"expect\":{\"type\":\"welcome\",\"view\":2}}")))
    (ok (passes "{\"expect\":{\"type\":\"welcome\",\"view\":{\"$any\":true},\"run\":{\"$any\":true}}}")
        "$any matches anything")
    (ok (passes "{\"expect\":{\"type\":\"welcome\",\"root\":null}}") "null matches a key that is not there")
    (ok (not (passes "{\"expect\":{\"type\":\"welcome\",\"commit\":null}}")))
    (ok (passes "{\"expect\":{\"type\":\"welcome\",\"version\":[1,0]}}"))
    (ok (not (passes "{\"expect\":{\"type\":\"welcome\",\"version\":[1]}}")) "an array matches in full")
    (ok (passes "{\"expect\":{\"type\":\"welcome\",\"commit\":{\"$bind\":\"c\"}}},{\"expect\":{\"type\":\"frame\",\"commit\":{\"$ref\":\"c\"}}}")
        "$bind remembers, $ref is the remembered value")
    (ok (not (passes "{\"expect\":{\"type\":\"welcome\",\"view\":{\"$bind\":\"v\"}}},{\"expect\":{\"type\":\"frame\",\"commit\":7,\"seen\":{\"$ref\":\"v\"}}}")))
    (ok (not (passes "{\"expect-none\":true}")) "expect-none fails when a message waits")
    (ok (not (passes "{\"expect-closed\":true}")))
    (ok (passes "{\"expect\":{\"type\":\"welcome\"}},{\"expect\":{\"type\":\"frame\"}},{\"expect-none\":true},{\"send\":{\"type\":\"bye\"}},{\"expect-closed\":true}"))))

;;; ---- protocol.json ----

(defun protocol ()
  (json:decode
   (file-text (merge-pathnames "../protocol.json" (first (conf:conformance-scripts :end :run))))))

(defun keyword-list (vector)
  (map 'list #'wire:wire-keyword vector))

(deftest protocol-json-is-current
  (let ((protocol (protocol)))
    (ok (equal (member-of protocol "wire") "ui-wire"))
    (ok (equal (coerce (member-of protocol "version") 'list) (first (wire:wire-versions))))
    (ok (equal (map 'list (lambda (entry)
                            (list (wire:wire-keyword (member-of entry "type"))
                                  :direction (wire:wire-keyword (member-of entry "direction"))
                                  :required (keyword-list (member-of entry "required"))
                                  :optional (keyword-list (member-of entry "optional"))))
                    (member-of protocol "messages"))
               (wire:wire-message-types))
        "the message table")
    (ok (equal (keyword-list (member-of protocol "reserved")) (wire:wire-reserved-types)))
    (ok (equal (map 'list (lambda (row)
                            (list (wire:wire-keyword (aref row 0)) (wire:wire-keyword (aref row 1))
                                  (wire:wire-keyword (aref row 2)) (wire:wire-keyword (aref row 3))
                                  (if (stringp (aref row 4)) (wire:wire-keyword (aref row 4)) nil)))
                    (member-of protocol "admission"))
               (wire:wire-admission-table))
        "the admission table")
    (let ((reasons (member-of protocol "reasons")))
      (ok (equal (coerce (member-of reasons "refused") 'list)
                 '("version" "denied" "token" "ended" "malformed" "not-attached")))
      (ok (equal (coerce (member-of reasons "error") 'list) '("unknown-message" "malformed")))
      (ok (equal (coerce (member-of reasons "link") 'list) '("closed" "ended")))
      (ok (equal (coerce (member-of reasons "result") 'list) '("acked"))))))

;;; ---- The conformance program ----

(deftest the-conformance-program
  (with-run (run endpoint)
    (ok (typep (ui:ui-run-program run) 'conf:conformance-program))
    (flet ((shown (key-path name) (prop (hl:ui-snapshot run) key-path name))
           (send (message) (ui:ui-send message run) (hl:ui-step run)))
      (ok (equal (mapcar #'second (fourth (first (hl:ui-snapshot run)))) '("name" "save" "count" "ask"))
          "a window w with name, save, count and ask")
      (ok (equal (shown '("w") :title) "Conformance"))
      (ok (equal (shown '("w" "name") :on-change) '(:name)))
      (ok (eq (shown '("w" "save") :on-click) :save))
      (ok (null (shown '("w" "save") :enabled)) "save is disabled while the name is empty")
      (ok (equal (shown '("w" "count") :string) "0"))
      (ok (eq (shown '("w" "ask") :on-click) :ask))
      (send '(:bump))
      (ok (equal (shown '("w" "count") :string) "1"))
      (send '(:rename "Bo"))
      (ok (equal (shown '("w" "name") :value) "Bo"))
      (ok (eq (shown '("w" "save") :enabled) t))
      (send :save)
      (ok (equal (shown '("w" "count") :string) "2"))
      (send '(:swap))
      (ok (eq (shown '("w" "save") :on-click) :save-again))
      (send :save-again)
      (ok (equal (shown '("w" "count") :string) "3"))
      (send :ask)
      (ok (equal (shown '("w" "alert") :text) "Sure?"))
      (ok (equal (shown '("w" "alert") :on-close) '(:answered)))
      (send '(:answered))
      (ok (null (find-node (hl:ui-snapshot run) '("w" "alert"))))
      (ok (eql (ui:ui-run-commit run) 8) "one commit per message that changed the tree, after the first")
      (send :quit)
      (ok (not (ui:ui-run-live-p run))))))

(deftest the-conformance-run-takes-the-options-of-a-headless-run
  (with-run (run endpoint :name "ui-wire-options" :view-access :read)
    (ok (equal (ui:ui-run-name run) "ui-wire-options"))
    (ok (typep endpoint 'wire:wire-endpoint))
    (ok (eq (wire:wire-endpoint-run endpoint) run))))
