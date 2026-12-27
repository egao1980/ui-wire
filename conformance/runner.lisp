(in-package #:ui-wire.conformance)

;;; The script runner. It plays the peer of the end under test: it sends what the
;;; script says, compares what comes back, and asks the harness for the rest. The end
;;; under test settles after every step that can give it work, so a view acknowledges
;;; each message a script sends on its own.

(defun data-files (&rest path)
  "The pathnames of the files of the module at PATH in the suite's data."
  (mapcar #'asdf:component-pathname
          (asdf:component-children
           (asdf:find-component "ui-wire/conformance" (cons "data" path)))))

(defun conformance-scripts (&key end minor)
  "The pathnames of the scripts, of END (:RUN or :VIEW) or of both: those of wire 1.0 and 1.1,
or with MINOR 2 or 3 those of 1.2 or 1.3. The gallery sessions are not among them: see
CONFORMANCE-GALLERY-SESSIONS."
  (check-type end (member nil :run :view))
  (check-type minor (member nil 2 3))
  (loop for name in (if end (list end) '(:run :view))
        append (apply #'data-files (append (when minor (list (format nil "1.~D" minor)))
                                           (list (string-downcase name))))))

(defun conformance-gallery-sessions ()
  "The pathnames of the gallery sessions: scripts for a view end, each a program of
ui-protocol's gallery run with its script. A view needs more classes for them than for
the scripts of CONFORMANCE-SCRIPTS, and the setup key \"reported\"."
  (data-files "gallery"))

(defun conformance-value-vectors ()
  "The pathname of values.json, the value table as vectors."
  (asdf:component-pathname
   (asdf:find-component "ui-wire/conformance" '("data" "values.json"))))

(defstruct (conformance-report (:constructor make-report (script failures)))
  "What came of a script: its name, and the failures, (:step N :expected E :got G) each."
  script failures)

(setf (documentation 'conformance-report-script 'function) "The name of the script played."
      (documentation 'conformance-report-failures 'function)
      "The failures of the script, (:step N :expected E :got G) each, steps counted from 0.
The runner stops at the first one.")

(defun conformance-report-passed-p (report)
  "True when every step of the script went as it says."
  (null (conformance-report-failures report)))

;;; ---- Patterns ----

(defun directive (tree)
  "The name and the value of a pattern object with the one key $any, $bind or $ref, or
NIL."
  (when (eq (json-protocol:json-kind tree) :object)
    (let ((members (json-protocol:json-members tree)))
      (when (and (= (length members) 1)
                 (member (car (first members)) '("$any" "$bind" "$ref") :test #'string=))
        (values (car (first members)) (cdr (first members)))))))

(defun bound (name bindings)
  (multiple-value-bind (value there-p) (gethash name bindings)
    (if there-p
        value
        (error 'ui-wire:wire-error :reason :malformed
                                   :text (format nil "the script binds no ~S" name)))))

(defun matches-p (pattern tree bindings)
  "True when the JSON TREE fits PATTERN. A key that is not there is null."
  (multiple-value-bind (directive name) (directive pattern)
    (cond ((null directive)
           (let ((kind (json-protocol:json-kind pattern)))
             (and (eq kind (json-protocol:json-kind tree))
                  (ecase kind
                    ((:null :true :false) t)
                    (:string (string= pattern tree))
                    (:number (= pattern tree))
                    (:array (and (= (length pattern) (length tree))
                                 (every (lambda (pattern item) (matches-p pattern item bindings))
                                        pattern tree)))
                    (:object (loop for (key . value) in (json-protocol:json-members pattern)
                                   always (matches-p value (member-value tree key) bindings)))))))
          ((string= directive "$any") t)
          ((string= directive "$bind") (setf (gethash name bindings) tree) t)
          (t (matches-p (bound name bindings) tree bindings)))))

(defun filled-in (tree bindings)
  "TREE with the remembered values in the place of each $ref."
  (multiple-value-bind (directive name) (directive tree)
    (cond ((equal directive "$ref") (bound name bindings))
          (t (case (json-protocol:json-kind tree)
               (:array (map 'vector (lambda (item) (filled-in item bindings)) tree))
               (:object (or (loop for (key . value) in (json-protocol:json-members tree)
                                  collect (cons key (filled-in value bindings)))
                            tree))
               (t tree))))))

;;; ---- The state of a view ----

(defun state-node (tree path)
  "The node at PATH, an array of keys, in the TREE a harness reports, or NIL."
  (loop with node = nil
        for key across path
        do (setf node (find-if (lambda (node)
                                 (equal (ui-wire:wire-datum (member-value node "key"))
                                        (ui-wire:wire-datum key)))
                               tree))
        while node
        do (setf tree (member-value node "children"))
        finally (return node)))

(defun state-prop (node prop)
  "The value of PROP at NODE; null when there is none."
  (loop for (name value) on (and node (coerce (member-value node "props") 'list)) by #'cddr
        when (string= name prop) return value
        finally (return :null)))

(defun state-matches-p (pattern state bindings)
  "True when STATE has what PATTERN names. VALUES and MISSING are looked up in its tree."
  (loop with tree = (member-value state "tree" #())
        for (key . value) in (json-protocol:json-members pattern)
        always (cond ((string= key "values")
                      (every (lambda (entry)
                               (let ((node (state-node tree (elt entry 0))))
                                 (and node
                                      (matches-p (elt entry 2) (state-prop node (elt entry 1))
                                                 bindings))))
                             value))
                     ((string= key "missing")
                      (notany (lambda (path) (state-node tree path)) value))
                     (t (matches-p value (member-value state key) bindings)))))

;;; ---- Steps ----

(defstruct (session (:constructor make-session (harness channel)))
  "A script being played: CHANNEL is the suite's end of the last channel opened."
  harness channel (bindings (make-hash-table :test #'equal)))

(defun next-message (session)
  "What waits on the channel: a JSON tree, a string that is no JSON, NIL or :EOF."
  (let ((text (ui-wire:channel-receive (session-channel session))))
    (if (stringp text)
        (handler-case (json-protocol:decode text)
          (json-protocol:json-error () text))
        text)))

(defgeneric play-step (kind argument step session)
  (:documentation "Play STEP of KIND, whose member of that name is ARGUMENT. Returns NIL, or the
plist (:expected E :got G) of a failure.")
  (:method ((kind (eql :send)) message step session)
    (declare (ignore step))
    (let ((text (if (stringp message)
                    message
                    (json-protocol:encode (filled-in message (session-bindings session))))))
      ;; An end that closed its channel already shows at the next expect.
      (handler-case (ui-wire:channel-send (session-channel session) text)
        (ui-wire:wire-channel-closed () nil)))
    nil)
  (:method ((kind (eql :expect)) pattern step session)
    (declare (ignore step))
    (let ((got (next-message session)))
      (cond ((null got) (list :expected pattern :got nil))
            ((eq got :eof) (list :expected pattern :got :closed))
            ((matches-p pattern got (session-bindings session)) nil)
            (t (list :expected pattern :got got)))))
  (:method ((kind (eql :expect-none)) argument step session)
    (declare (ignore argument))
    (let ((got (next-message session)))
      (if (member got '(nil :eof)) nil (list :expected step :got got))))
  (:method ((kind (eql :expect-closed)) argument step session)
    (declare (ignore argument))
    (let ((got (next-message session)))
      (if (eq got :eof) nil (list :expected step :got got))))
  (:method ((kind (eql :do)) op step session)
    (let ((harness (session-harness session)))
      (cond ((string= op "connect")
             (setf (session-channel session) (conformance-connect harness)))
            ((string= op "break") (conformance-break harness))
            (t (conformance-do harness op step))))
    nil)
  (:method ((kind (eql :state)) pattern step session)
    (declare (ignore step))
    (let ((state (conformance-state (session-harness session))))
      (if (state-matches-p pattern state (session-bindings session))
          nil
          (list :expected pattern :got state)))))

(defparameter *step-kinds*
  '(("send" . :send) ("expect" . :expect) ("expect-none" . :expect-none)
    ("expect-closed" . :expect-closed) ("do" . :do) ("state" . :state)))

(defun step-kind (step)
  "The kind of STEP and its argument, as two values."
  (loop for (name . value) in (json-protocol:json-members step)
        for kind = (cdr (assoc name *step-kinds* :test #'string=))
        when kind return (values kind value)
        finally (error 'ui-wire:wire-error :reason :malformed
                                           :text "a step of no kind the runner knows")))

(defun failure-of (number step function)
  "The failures, one or none, of the step NUMBER: what FUNCTION returns, or the error it
signals. An end that is wrong often shows it by an error in its harness, and the report has
to name the step all the same."
  (let ((failure (handler-case (funcall function)
                   (error (condition)
                     (list :expected step :got (princ-to-string condition))))))
    (and failure (list (list* :step number failure)))))

(defun play-and-settle (step session)
  "Play STEP and let the end under test handle it. Returns NIL or the plist of a failure."
  (let ((harness (session-harness session)))
    (unless (session-channel session)
      (setf (session-channel session) (conformance-connect harness)))
    (multiple-value-bind (kind argument) (step-kind step)
      (or (play-step kind argument step session)
          (progn (conformance-settle harness) nil)))))

(defun play (steps harness)
  "Play STEPS until one fails. Returns the failures. The first channel is opened with the
first step."
  (let ((session (make-session harness nil)))
    (loop for step across steps
          for number from 0
          for failures = (failure-of number step (lambda () (play-and-settle step session)))
          when failures return failures)))

(defun reference-harness (script)
  "The end of this image that SCRIPT is for."
  (let ((end (member-value script "end"))
        (setup (member-value script "setup" nil)))
    (cond ((equal end "run") (make-instance 'run-harness :setup setup))
          ((equal end "view") (make-instance 'view-harness :setup setup))
          (t (error 'ui-wire:wire-error :reason :malformed
                                        :text "a script is for the end run or view")))))

(defun run-conformance-script (script &key harness)
  "Play SCRIPT, a pathname or a decoded script, against the end under test behind HARNESS;
without it against the reference end of this image. Returns a report
(CONFORMANCE-REPORT-PASSED-P, -FAILURES, -SCRIPT). The runner stops at the first step
that fails, and calls CONFORMANCE-CLOSE once, whatever happens.

A failure is (:step N :expected E :got G). G is the message or the state as JSON; for an
EXPECT, NIL when nothing came and :CLOSED when the channel is closed; and the text of the
error, a string, when a method of HARNESS signals or the step is none the runner knows. An
error of CONFORMANCE-CLOSE is a failure of the last step."
  (let* ((script (if (pathnamep script)
                     (json-protocol:decode (uiop:read-file-string script :external-format :utf-8))
                     script))
         (steps (member-value script "steps"))
         (last (1- (length steps)))
         (harness (or harness (reference-harness script)))
         (closed nil))
    (flet ((finish ()
             (unless (shiftf closed t) (conformance-close harness))
             nil))
      (unwind-protect
           (let ((played (play steps harness))
                 (left (failure-of last (and (plusp (length steps)) (elt steps last)) #'finish)))
             (make-report (member-value script "name") (or played left)))
        (finish)))))
