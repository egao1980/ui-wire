(in-package #:ui-wire/tests)

;;; The data of the suite that is no script of an end (ui-wire#4): the value vectors and the
;;; gallery sessions.

;;; ---- values.json ----

(defun value-vectors (name)
  "The entries of the section NAME of values.json."
  (member-of (json:decode (file-text (conf:conformance-value-vectors))) name))

(defun datum-description (datum)
  "The JSON text of DATUM as the descriptions of values.json say it."
  (labels ((items (kind list) (coerce (cons kind (mapcar #'description list)) 'vector))
           (description (datum)
             (etypecase datum
               (null (vector "nil"))
               ((eql t) (vector "true"))
               (string (vector "string" datum))
               (integer (vector "integer" (format nil "~D" datum)))
               (ratio (items "ratio" (list (numerator datum) (denominator datum))))
               (double-float (vector "float" (let ((*read-default-float-format* 'double-float))
                                               (format nil "~F" datum))))
               (character (vector "character" (string datum)))
               (keyword (vector "keyword" (symbol-name datum)))
               (symbol (vector "symbol"
                               (if (symbol-package datum)
                                   (package-name (symbol-package datum))
                                   :null)
                               (symbol-name datum)))
               (vector (items "vector" (coerce datum 'list)))
               (cons (if (null (cdr (last datum)))
                         (items "list" datum)
                         (items "cons" (list (car datum) (cdr datum))))))))
    (json:encode (description datum))))

(deftest the-value-vectors-that-go-both-ways
  (loop for entry across (value-vectors "both")
        for text = (member-of entry "json")
        for datum = (text-value text)
        do (ok (equal (datum-description datum) (json:encode (member-of entry "is"))) text)
           (ok (equal (value-text datum) text) "and it is written so")))

(deftest the-value-vectors-that-are-read
  (loop for entry across (value-vectors "read")
        for text = (member-of entry "json")
        for datum = (text-value text)
        do (ok (equal (datum-description datum) (json:encode (member-of entry "is"))) text)
           (ok (not (equal (value-text datum) text)) "and it is written in another form")))

(deftest the-value-vectors-that-are-refused
  (loop for entry across (value-vectors "refused")
        for text = (member-of entry "json")
        do (ok (equal (handler-case (progn (setf *sink* (text-value text)) "taken")
                        (wire:wire-decode-error (e) (wire:wire-name (wire:wire-error-reason e))))
                      (member-of entry "reason"))
               text)))

;;; ---- The gallery sessions ----

(deftest the-gallery-sessions-are-current
  (ok (equal (sort (script-names (conf:conformance-gallery-sessions)) #'string<)
             (sort (mapcar #'string-downcase (sessions:gallery-session-names)) #'string<)))
  (dolist (name (sessions:gallery-session-names))
    (ok (equal (file-text (sessions:gallery-session-pathname name))
               (sessions:gallery-session-text (sessions:record-gallery-session name)))
        (string-downcase name))))

(deftest the-reference-view-end-passes-every-gallery-session
  (dolist (pathname (conf:conformance-gallery-sessions))
    (let ((report (conf:run-conformance-script pathname)))
      (ok (conf:conformance-report-passed-p report)
          (format nil "~A~@[: ~S~]" (pathname-name pathname)
                  (conf:conformance-report-failures report))))))

(deftest-parametrize a-session-of-ui-layout
    ((name) :ids ("workbench" "dialog")
     (:workbench)
     (:dialog))
  (let* ((session (sessions:record-gallery-session name))
         (steps (cdr (assoc "steps" session :test #'equal))))
    (ok (= (count "fact" steps :test #'equal
                               :key (lambda (step) (cdr (assoc "do" step :test #'equal))))
           (count :view-fact (layout-gallery:gallery-script name) :key #'first))
        "each size the view reports is a step")
    (ok (search "\"ui-layout:constrained\"" (sessions:gallery-session-text session))
        "it has a class no view end knows")
    (ok (search "ui-layout" (cdr (assoc "about" session :test #'equal))))))

(deftest a-session-of-another-name
  (handler-case (progn (sessions:record-gallery-session :no-such-session) (fail "no error"))
    (sessions:gallery-session-unknown (e)
      (ok (eq (sessions:gallery-session-unknown-name e) :no-such-session))
      (ok (typep e 'wire:wire-error))))
  (ok (equal (sessions:gallery-session-text
              (handler-bind ((sessions:gallery-session-unknown
                               (lambda (e) (declare (ignore e)) (use-value :counter))))
                (sessions:record-gallery-session :no-such-session)))
             (sessions:gallery-session-text (sessions:record-gallery-session :counter)))
      "use-value names another"))

;;; ---- What an event reports, by class ----

(deftest reports-as-a-function-of-class-and-event
  (let* ((asked '())
         (view (connected-view :reports (lambda (class event)
                                          (push (list class event) asked)
                                          :value))))
    (wire:wire-view-fire view '("w" "name") :change "Ada")
    (ok (equal asked '((ui:text-input :change))) "asked once, of the node's class")
    (ok (equal (prop (wire:wire-view-tree view) '("w" "name") :value) "Ada") "shown at once")))
