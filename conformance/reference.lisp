(in-package #:ui-wire.conformance)

;;; The reference ends of this image as ends under test: the harness an
;;; implementation in another language or image writes for itself.

(defun member-value (object name &optional (default :null))
  "The value of the key NAME of a JSON object, or DEFAULT."
  (let ((member (assoc name (json-protocol:json-members object) :test #'string=)))
    (if member (cdr member) default)))

(defun null-tree-p (tree)
  (eq (json-protocol:json-kind tree) :null))

(defun setup-options (setup readers)
  "The plist of the keys SETUP has. READERS: (name keyword function) each."
  (loop for (name keyword reader) in readers
        for value = (if setup (member-value setup name) :null)
        unless (null-tree-p value)
          append (list keyword (funcall reader value))))

;;; ---- The run end ----

(defclass run-harness ()
  ((run :accessor harness-run)
   (endpoint :accessor harness-endpoint)
   (connections :initform '() :accessor harness-connections)
   (peer :initform nil :accessor harness-peer :documentation "The suite's end of the last channel.")
   (rectangles :initform '() :accessor harness-rectangles
               :documentation "(HANDLE LEFT TOP WIDTH HEIGHT) of each node the scripts laid out."))
  (:documentation "The run end of this image under test: the conformance program on a
headless run behind an endpoint."))

(defun assets-datum (tree)
  "[[name, url], ...] for :ASSETS."
  (map 'list (lambda (row) (cons (elt row 0) (elt row 1))) tree))

(defun send-rectangles (harness views rectangles)
  "Tell VIEWS the RECTANGLES, for the tree as it is."
  (dolist (view views)
    (ui-wire:wire-send-layout (harness-endpoint harness) view
                              (ui-protocol:ui-run-commit (harness-run harness)) rectangles)))

(defun lay-out (harness rows)
  "The program puts nodes elsewhere. ROWS: [[handle, [left, top, width, height]], ...]."
  (let ((rectangles (map 'list (lambda (row) (cons (elt row 0) (coerce (elt row 1) 'list)))
                         rows)))
    (setf (harness-rectangles harness)
          (append (remove-if (lambda (row) (assoc (first row) rectangles))
                             (harness-rectangles harness))
                  rectangles))
    (send-rectangles harness
                     (remove nil (mapcar #'ui-wire:wire-connection-view
                                         (ui-wire:wire-endpoint-connections
                                          (harness-endpoint harness))))
                     rectangles)))

(defun token-check (token)
  "An AUTHENTICATE that accepts a hello with TOKEN only, and takes its principal."
  (lambda (hello)
    (and (equal (getf hello :token) token)
         (getf hello :principal t))))

(defmethod initialize-instance :after ((harness run-harness) &key setup)
  (multiple-value-bind (run endpoint)
      (apply #'make-conformance-run
             :after-turn (lambda (views)
                           (send-rectangles harness views (harness-rectangles harness)))
             (setup-options setup `(("view-access" :view-access ,#'ui-wire:wire-keyword)
                                    ("token" :authenticate ,#'token-check)
                                    ("away-timeout" :away-timeout ,#'identity)
                                    ("commit-history" :commit-history ,#'identity)
                                    ("assets" :assets ,#'assets-datum))))
    (setf (harness-run harness) run
          (harness-endpoint harness) endpoint)))

(defmethod conformance-connect ((harness run-harness))
  (multiple-value-bind (ours theirs) (ui-wire:make-memory-channel-pair)
    (push (ui-wire:wire-accept (harness-endpoint harness) ours) (harness-connections harness))
    (setf (harness-peer harness) theirs)))

(defmethod conformance-break ((harness run-harness))
  (ui-wire:channel-close (harness-peer harness)))

(defmethod conformance-settle ((harness run-harness))
  (let ((run (harness-run harness)))
    (mapc #'ui-wire:wire-pump (harness-connections harness))
    (when (ui-protocol:ui-run-live-p run) (stack-ui-headless:ui-step run))
    (mapc #'ui-wire:wire-pump (harness-connections harness))))

(defmethod conformance-do ((harness run-harness) op step)
  (let ((run (harness-run harness)))
    (cond ((string= op "message")
           (ui-protocol:ui-send (ui-wire:wire-datum (member-value step "message")) run))
          ((string= op "advance")
           (stack-ui-headless:ui-advance run (member-value step "seconds")))
          ((string= op "layout") (lay-out harness (member-value step "rectangles")))
          ((string= op "quit") (ui-protocol:ui-stop run))
          (t (unknown-op op)))))

(defmethod conformance-close ((harness run-harness))
  (when (ui-protocol:ui-run-live-p (harness-run harness))
    (ui-protocol:ui-stop (harness-run harness))))

(defun unknown-op (op)
  (error 'ui-wire:wire-error :reason :malformed
                             :text (format nil "no operation ~S of a do step at this end" op)))

;;; ---- The view end ----

(defclass view-harness ()
  ((view :accessor harness-view)
   (peer :initform nil :accessor harness-peer))
  (:documentation "The view end of this image under test: a WIRE-VIEW."))

(defun principal-datum (tree)
  (if (stringp tree)
      tree
      (list (ui-wire:wire-keyword (elt tree 0)) (elt tree 1))))

(defun catalog-datum (tree)
  "[class, ...], wire names, for :CAPABILITIES."
  (list :catalog (coerce tree 'list)))

(defun reports-datum (tree)
  "[[event, prop], ...] for :REPORTS."
  (map 'list (lambda (pair)
               (cons (ui-wire:wire-keyword (elt pair 0)) (ui-wire:wire-keyword (elt pair 1))))
       tree))

(defun reported-datum (tree)
  "[[class, event, prop], ...] for :REPORTS: a class by its wire name, \"package:name\"."
  (map 'list (lambda (row)
               (list (ui-wire:wire-datum (list (cons "$sym" (elt row 0))))
                     (ui-wire:wire-keyword (elt row 1))
                     (ui-wire:wire-keyword (elt row 2))))
       tree))

(defmethod initialize-instance :after ((harness view-harness) &key setup)
  (setf (harness-view harness)
        (apply #'ui-wire:make-wire-view
               (setup-options setup `(("id" :id ,#'ui-wire:wire-datum)
                                      ("class" :class ,#'ui-wire:wire-keyword)
                                      ("principal" :principal ,#'principal-datum)
                                      ("token" :token ,#'identity)
                                      ("minor" :minor ,#'identity)
                                      ("pairing" :pairing ,#'identity)
                                      ("catalog" :capabilities ,#'catalog-datum)
                                      ("versions" :versions ,#'ui-wire:wire-datum)
                                      ("reports" :reports ,#'reports-datum)
                                      ("reported" :reports ,#'reported-datum))))))

(defmethod conformance-connect ((harness view-harness))
  (multiple-value-bind (ours theirs) (ui-wire:make-memory-channel-pair)
    (ui-wire:wire-view-connect (harness-view harness) ours)
    (setf (harness-peer harness) theirs)))

(defmethod conformance-break ((harness view-harness))
  (ui-wire:channel-close (harness-peer harness)))

(defmethod conformance-settle ((harness view-harness))
  (handler-bind ((ui-wire:wire-refused #'continue))
    (ui-wire:wire-view-pump (harness-view harness))))

(defun state-plist (data)
  "The plist of the flat array DATA, a name and a wire value in turn."
  (loop for (name value) on (coerce data 'list) by #'cddr
        collect (ui-wire:wire-keyword name)
        collect (ui-wire:wire-datum value)))

(defmethod conformance-do ((harness view-harness) op step)
  (let ((view (harness-view harness)))
    (flet ((datum (name) (ui-wire:wire-datum (member-value step name))))
      (cond ((string= op "fire")
             (apply #'ui-wire:wire-view-fire view (datum "path")
                    (ui-wire:wire-keyword (member-value step "event")) (datum "payload")))
            ((string= op "drop")
             (apply #'ui-wire:wire-view-drop view (datum "source") (datum "path")
                    (datum "payload")))
            ((string= op "resend") (ui-wire:wire-view-resend view (datum "id")))
            ((string= op "note")
             (ui-wire:wire-view-note view (datum "path")
                                     (state-plist (member-value step "data"))))
            ((string= op "fact") (ui-wire:wire-view-set-fact view (datum "name") (datum "value")))
            ((string= op "close") (ui-wire:wire-view-close view))
            (t (unknown-op op))))))

(defun message-member (message name)
  "The JSON of the member NAME of MESSAGE, a plist, as the wire writes it."
  (member-value (json-protocol:decode (ui-wire:encode-message message)) name))

(defun tree-json (nodes)
  "A view's tree: an array of objects class, key, props (a name and a value in turn) and
children."
  (map 'vector
       (lambda (node)
         (destructuring-bind (class key props children) node
           (list (cons "class" (ui-wire:wire-value class))
                 (cons "key" (ui-wire:wire-value key))
                 (cons "props" (coerce (loop for (name . value) in props
                                             collect (ui-wire:wire-name name)
                                             collect (ui-wire:wire-value value))
                                       'vector))
                 (cons "children" (tree-json children)))))
       nodes))

(defun classes-json (view nodes)
  "[[class, [ancestor, ...]], ...] for the classes among NODES and below that the run told of,
in the order they are first met."
  (let ((rows '()))
    (labels ((walk (nodes)
               (loop for (class nil nil children) in nodes
                     do (multiple-value-bind (ancestors told-p)
                            (ui-wire:wire-view-class-ancestors view class)
                          (when told-p
                            (pushnew (cons class ancestors) rows :key #'first)))
                        (walk children))))
      (walk nodes))
    (map 'vector (lambda (row)
                   (vector (cdr (first (ui-wire:wire-value (first row))))
                           (coerce (rest row) 'vector)))
         (reverse rows))))

(defun rectangles-json (view nodes &optional above)
  "[[key path, [left, top, width, height]], ...] for the nodes below ABOVE that have a
rectangle, in tree order."
  (coerce (loop for (nil key nil children) in nodes
                for path = (append above (list key))
                for rectangle = (ui-wire:wire-view-rectangle view path)
                when rectangle
                  collect (vector (ui-wire:wire-value path) (coerce rectangle 'vector))
                append (coerce (rectangles-json view children path) 'list))
          'vector))

(defmethod conformance-state ((harness view-harness))
  (let ((view (harness-view harness)))
    (list (cons "link" (ui-wire:wire-name (ui-wire:wire-view-link view)))
          (cons "commit" (ui-wire:wire-value (ui-wire:wire-view-commit view)))
          (cons "run" (ui-wire:wire-value (ui-wire:wire-view-run-id view)))
          (cons "view" (ui-wire:wire-value (ui-wire:wire-view-id view)))
          (cons "outbox" (map 'vector (lambda (event) (getf event :id))
                              (ui-wire:wire-view-outbox view)))
          (cons "results" (message-member (list :type :results
                                                :results (ui-wire:wire-view-results view))
                                          "results"))
          (cons "rules" (message-member (list :type :frame :kind :ops :commit 0 :ops '() :seen 0
                                              :rules (ui-wire:wire-view-rules view))
                                        "rules"))
          (cons "assets" (map 'vector (lambda (asset) (vector (car asset) (cdr asset)))
                              (ui-wire:wire-view-assets view)))
          (cons "classes" (classes-json view (ui-wire:wire-view-tree view)))
          (cons "rectangles" (rectangles-json view (ui-wire:wire-view-tree view)))
          (cons "tree" (tree-json (ui-wire:wire-view-tree view))))))
