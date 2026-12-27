(in-package #:ui-wire.sessions)

;;; The golden sessions: a gallery program run with its script, a view on the wire, and
;;; every message between them written down as a script of ui-wire's conformance suite. The
;;; generator sits between two memory channels and carries one message at a time, so the
;;; order of the steps is the order in which the messages were delivered.

(defun gallery-session-names ()
  "The names of the sessions, in order: programs of ui-protocol's gallery, then of ui-layout's."
  (list :counter :form :todo :browser :windows :clock :unlabelled :catalog :vocabulary
        :selection :workbench :dialog))

(defun known-session-name (name)
  "NAME, or the one a USE-VALUE gives when it is no session."
  (loop until (member name (gallery-session-names))
        do (setf name (restart-case
                          (error 'gallery-session-unknown
                                 :name name :text (format nil "~S is no gallery session" name))
                        (use-value (other)
                          :report "Use the session of another name."
                          other))))
  name)

(defun gallery-program-of (name)
  "The system whose gallery has the program NAME, then the program, its script and its checks."
  (if (member name (ui-layout/gallery:gallery-names))
      (values "ui-layout"
              (ui-layout/gallery:gallery-program name)
              (ui-layout/gallery:gallery-script name)
              (ui-layout/gallery:gallery-checks name))
      (values "ui-protocol"
              (stack-ui-gallery:gallery-program name)
              (stack-ui-gallery:gallery-script name)
              (stack-ui-gallery:gallery-checks name))))

;;; ---- JSON ----

(defun json-tree (value)
  "VALUE as a file of its text reads: objects are alists with the names in code point order,
arrays vectors. An empty object stays a hash table, since an empty alist is no object."
  (labels ((walk (tree)
             (case (json-protocol:json-kind tree)
               (:object (let ((members (json-protocol:json-members tree :sort-keys t)))
                          (if members
                              (loop for (name . member) in members
                                    collect (cons name (walk member)))
                              (make-hash-table :test 'equal))))
               (:array (map 'vector #'walk tree))
               (t tree))))
    (walk (json-protocol:decode (json-protocol:encode value)))))

(defun json-object (&rest names-and-values)
  (loop for (name value) on names-and-values by #'cddr collect (cons name value)))

(defun json-object-p (tree)
  (eq (json-protocol:json-kind tree) :object))

(defun json-member (object name)
  "The value of the member NAME of the JSON OBJECT; NIL when there is none."
  (cdr (assoc name (json-protocol:json-members object) :test #'string=)))

;;; ---- The recorder ----

(defclass recorder ()
  ((run :initarg :run :reader recorder-run)
   (connection :initarg :connection :reader recorder-connection)
   (view :initarg :view :reader recorder-view)
   (run-side :initarg :run-side :reader recorder-run-side
             :documentation "The generator's end of the channel to the run.")
   (view-side :initarg :view-side :reader recorder-view-side
              :documentation "The generator's end of the channel to the view.")
   (steps :initform '() :accessor recorder-steps :documentation "Newest first."))
  (:documentation "A run and a view on the wire, with the generator in the middle."))

(defun note-step (recorder step)
  (push (json-tree step) (recorder-steps recorder)))

(defun turn (recorder)
  "Let the run take what it was sent, work, and write what it owes."
  (ui-wire:wire-pump (recorder-connection recorder))
  (stack-ui-headless:ui-step (recorder-run recorder))
  (ui-wire:wire-pump (recorder-connection recorder)))

(defun carry-from-view (recorder)
  "Carry one message of the view to the run, an expect step. True when there was one."
  (let ((text (ui-wire:channel-receive (recorder-view-side recorder))))
    (when (stringp text)
      (note-step recorder (json-object "expect" (json-protocol:decode text)))
      (ui-wire:channel-send (recorder-run-side recorder) text)
      (turn recorder)
      t)))

(defun carry-from-run (recorder)
  "Carry one message of the run to the view, a send step. True when there was one."
  (let ((text (ui-wire:channel-receive (recorder-run-side recorder))))
    (when (stringp text)
      (note-step recorder (json-object "send" (json-protocol:decode text)))
      (ui-wire:channel-send (recorder-view-side recorder) text)
      (ui-wire:wire-view-pump (recorder-view recorder))
      t)))

(defun settle (recorder)
  "Carry messages, one at a time, until neither end has one and a turn makes none. What the
view owes for a message goes first: a player lets the view answer each before the next."
  (flet ((carry () (or (carry-from-view recorder) (carry-from-run recorder))))
    (loop
      (loop while (carry))
      (turn recorder)
      (unless (carry) (return)))))

(defun open-recorder (run)
  "A recorder on RUN whose view has said hello and shows the first tree."
  (multiple-value-bind (run-end run-side) (ui-wire:make-memory-channel-pair)
    (multiple-value-bind (view-end view-side) (ui-wire:make-memory-channel-pair)
      (let ((recorder (make-instance
                       'recorder
                       :run run :view (ui-wire:make-wire-view)
                       :connection (ui-wire:wire-accept
                                    (ui-wire:make-wire-endpoint run :run-id "gallery") run-end)
                       :run-side run-side :view-side view-side)))
        (ui-wire:wire-view-connect (recorder-view recorder) view-end)
        ;; the hello, as the scripts of the suite expect it: whatever else a view says of itself
        (note-step recorder (json-object "expect" (json-object "type" "hello"
                                                               "versions" (vector 1))))
        (ui-wire:channel-send run-side (ui-wire:channel-receive view-side))
        (settle recorder)
        recorder))))

;;; ---- What a backend collects for a submit ----

(defun node-at (tree path)
  "The node (class key props children) at PATH in TREE, a snapshot; or NIL."
  (loop with level = tree
        for (key . more) on path
        for node = (find key level :key #'second :test #'equal)
        while node
        do (setf level (fourth node))
        unless more return node))

(defun node-prop (node name)
  (cdr (assoc name (third node))))

(defun form-fields (nodes)
  "The field plist of the input components among NODES and below them, in tree order: what the
submit of a form with these children carries. NODES are as in a snapshot, lists of a class, a
key, an alist of props and the children. A checkbox or a switch is a field only while it is
checked, as in a browser, with its value."
  ;; Open: a UI-PROTOCOL:COMBOBOX is no CANVAS-PROTOCOL:INPUT-COMPONENT, so it is no field here,
  ;; while formFields of packages/ui_flutter takes it. No session has one in a form, and
  ;; ui-protocol states no form rule that would settle it.
  (loop for node in nodes
        for class = (first node)
        for name = (node-prop node :name)
        when (and (subtypep class 'canvas-protocol:input-component)
                  name
                  (or (not (or (subtypep class 'canvas-protocol:checkbox)
                               (subtypep class 'canvas-protocol:switch)))
                      (node-prop node :checked)))
          collect (intern (string-upcase name) :keyword)
          and collect (or (node-prop node :value) "")
        append (form-fields (fourth node))))

(defun submit-payload (node)
  "What a submit of NODE carries when the user gives nothing: the fields of a form, the
text of a text field."
  (cond ((subtypep (first node) 'canvas-protocol:form)
         (list (form-fields (fourth node))))
        ((or (subtypep (first node) 'ui-protocol:text-input)
             (subtypep (first node) 'ui-protocol:textarea))
         (list (or (node-prop node :value) "")))))

;;; ---- The script of the gallery ----

(defun play-gesture (recorder observer path event payload)
  "The user makes EVENT on the node at PATH: a do step, and the same on the view."
  (let* ((node (node-at (stack-ui-headless:headless-view-snapshot observer) path))
         (payload (if (and (eq event :submit) (null payload) node)
                      (submit-payload node)
                      payload)))
    (note-step recorder
               (append (json-object "do" "fire"
                                    "path" (ui-wire:wire-value path)
                                    "event" (ui-wire:wire-name event))
                       (and payload
                            (json-object "payload" (map 'vector #'ui-wire:wire-value payload)))))
    (apply #'ui-wire:wire-view-fire (recorder-view recorder) path event payload)))

(defun report-fact (recorder observer name value)
  "The view reports the fact NAME, a size for one: a do step, and the same on the observer."
  (note-step recorder (json-object "do" "fact"
                                   "name" (ui-wire:wire-value name)
                                   "value" (ui-wire:wire-value value)))
  (ui-wire:wire-view-set-fact (recorder-view recorder) name value)
  (ui-protocol:ui-set-view-fact (recorder-run recorder)
                                (stack-ui-headless:headless-view-id observer) name value))

(defun play-gallery-step (recorder observer step)
  "One step of a gallery script. What happens on the run is no step of the session."
  (let ((run (recorder-run recorder)))
    (ecase (first step)
      (:advance (stack-ui-headless:ui-advance run (second step)))
      (:view-fact (destructuring-bind (name value) (rest step)
                    (report-fact recorder observer name value)))
      (:fire (destructuring-bind (path event &rest payload) (rest step)
               (if path
                   (play-gesture recorder observer path event payload)
                   (apply #'stack-ui-headless:ui-fire run nil event payload))))))
  (settle recorder))

;;; ---- The setup and the states ----

(defun created-classes (steps)
  "What the frames of STEPS create: ((class-name . prop-names) ...), a class once, with the
props its nodes were created with or were given."
  (let ((classes '())
        (of-handle (make-hash-table)))
    (dolist (step steps classes)
      (loop for op across (or (json-member (or (json-member step "send") (json-object "" 0)) "ops")
                              #())
            for kind = (elt op 0)
            do (cond ((string= kind "create")
                      (let ((entry (or (assoc (elt op 2) classes :test #'string=)
                                       (first (push (list (elt op 2)) classes)))))
                        (setf (gethash (elt op 1) of-handle) entry)
                        (loop for index from 0 below (length (elt op 3)) by 2
                              do (pushnew (elt (elt op 3) index) (rest entry)
                                          :test #'string=))))
                     ((string= kind "set")
                      (pushnew (elt op 2) (rest (gethash (elt op 1) of-handle))
                               :test #'string=)))))))

(defun reported-rows (steps)
  "The rows (class event prop) of the setup: what a view shows by itself after an event of a
node it created, where the node has a handler for the event. By class, then by event."
  (let ((rows (loop for (class . props) in (created-classes steps)
                    append (loop for (event prop) in (ui-protocol:ui-reported-props
                                                      (ui-wire:wire-datum
                                                       (json-object "$sym" class)))
                                 for name = (ui-wire:wire-name event)
                                 when (member (concatenate 'string "on-" name) props
                                              :test #'string=)
                                   collect (vector class name (ui-wire:wire-name prop))))))
    (coerce (sort rows (lambda (a b)
                         (if (string= (elt a 0) (elt b 0))
                             (string< (elt a 1) (elt b 1))
                             (string< (elt a 0) (elt b 0)))))
            'vector)))

(defun snapshot-json (nodes)
  "NODES, a snapshot, as the tree of a state (see UI-WIRE.CONFORMANCE:CONFORMANCE-STATE)."
  (map 'vector
       (lambda (node)
         (destructuring-bind (class key props children) node
           (json-object "class" (ui-wire:wire-value class)
                        "key" (ui-wire:wire-value key)
                        "props" (coerce (loop for (name . value) in props
                                              collect (ui-wire:wire-name name)
                                              collect (ui-wire:wire-value value))
                                        'vector)
                        "children" (snapshot-json children))))
       nodes))

(defun checks-state (checks commit)
  "The state that holds the :PROP and :ABSENT rows of CHECKS at COMMIT."
  (json-object "commit" commit
               "link" "connected"
               "missing" (coerce (loop for (kind path) in checks
                                       when (eq kind :absent)
                                         collect (ui-wire:wire-value path))
                                 'vector)
               "outbox" (vector)
               "values" (coerce (loop for (kind path prop value) in checks
                                      when (eq kind :prop)
                                        collect (vector (ui-wire:wire-value path)
                                                        (ui-wire:wire-name prop)
                                                        (ui-wire:wire-value value)))
                                'vector)))

;;; ---- The sessions ----

(defun record-steps (name)
  "The steps of the session NAME, in order."
  (multiple-value-bind (owner program script checks) (gallery-program-of name)
    (declare (ignore owner))
    (let ((run (stack-ui-headless:make-headless-ui
                program :audience-rules (ui-protocol:ui-audience-rules :echo :per-view))))
      (unwind-protect
           (let* ((recorder (open-recorder run))
                  ;; what a view that shows what it reports ends with
                  (observer (stack-ui-headless:make-headless-view run)))
             (settle recorder)
             (dolist (step script)
               (play-gallery-step recorder observer step))
             (note-step recorder
                        (json-object "state" (checks-state
                                              checks
                                              (ui-wire:wire-view-commit (recorder-view recorder)))))
             (note-step recorder
                        (json-object "state"
                                     (json-object "tree"
                                                  (snapshot-json
                                                   (stack-ui-headless:headless-view-snapshot
                                                    observer)))))
             (reverse (recorder-steps recorder)))
        (ui-protocol:ui-stop run)))))

(defun record-gallery-session (name)
  "The session of the gallery program NAME as a JSON tree: objects are alists in the order of
the file, arrays vectors. Recorded anew at each call, the same each time. A name that is no
session: GALLERY-SESSION-UNKNOWN, restart USE-VALUE."
  (let* ((name (known-session-name name))
         (steps (record-steps name)))
    (json-object "name" (string-downcase name)
                 "end" "view"
                 "about" (format nil "A program of ~A's gallery run with its script, recorded by ui-wire/sessions. Do not edit."
                                 (gallery-program-of name))
                 "setup" (json-object "reported" (reported-rows steps))
                 "steps" (coerce steps 'vector))))

(defun gallery-session-text (session)
  "The text of the file of SESSION: a member per line, a step per line, LF."
  (flet ((compact (value)
           ;; a decoded object is written with its names in code point order
           (json-protocol:encode (json-protocol:decode (json-protocol:encode value)))))
    (with-output-to-string (stream)
      (format stream "{~%")
      (dolist (name '("name" "end" "about" "setup"))
        (format stream "  \"~A\": ~A,~%" name (compact (json-member session name))))
      (format stream "  \"steps\": [~%")
      (loop with steps = (json-member session "steps")
            for step across steps
            for number from 1
            do (format stream "    ~A~:[,~;~]~%" (compact step) (= number (length steps))))
      (format stream "  ]~%}~%"))))

(defun gallery-sessions-directory ()
  "Where the committed sessions are."
  (asdf:system-relative-pathname "ui-wire" "tests/conformance/gallery/"))

(defun gallery-session-pathname (name &optional (directory (gallery-sessions-directory)))
  "The pathname of the file of the session NAME in DIRECTORY."
  (merge-pathnames (make-pathname :name (string-downcase name) :type "json")
                   (uiop:ensure-directory-pathname directory)))

(defun write-gallery-sessions (&key (directory (gallery-sessions-directory))
                                 (names (gallery-session-names)))
  "Record each of NAMES and write its file into DIRECTORY, which is made when it is not
there. Returns the pathnames, in the order of NAMES."
  (loop for name in (mapcar #'known-session-name names)
        for pathname = (gallery-session-pathname name directory)
        for text = (gallery-session-text (record-gallery-session name))
        do (ensure-directories-exist pathname)
           (with-open-file (stream pathname :direction :output :if-exists :supersede
                                            :external-format :utf-8)
             (write-string text stream))
        collect pathname))
