(in-package #:ui-wire/tests)

;;; The conditions of the wire.

(deftest the-condition-types
  (ok (subtypep 'wire:wire-error 'error))
  (dolist (type '(wire:wire-encode-error wire:wire-decode-error wire:wire-channel-closed
                  wire:wire-refused))
    (ok (subtypep type 'wire:wire-error) (format nil "~(~A~)" type))))

(deftest readers
  (let ((condition (make-condition 'wire:wire-error :reason :malformed :text "no type")))
    (ok (eq (wire:wire-error-reason condition) :malformed))
    (ok (equal (wire:wire-error-text condition) "no type")))
  (ok (eql (wire:wire-error-datum (make-condition 'wire:wire-encode-error :datum 42)) 42))
  (ok (equal (wire:wire-error-source (make-condition 'wire:wire-decode-error :source "{")) "{"))
  (ok (eq (wire:wire-error-channel (make-condition 'wire:wire-channel-closed :channel :the-channel))
          :the-channel))
  (ok (equal (wire:wire-error-versions (make-condition 'wire:wire-refused :versions '(2))) '(2)))
  (testing "each reader answers NIL when the condition was made without it"
    (let ((condition (make-condition 'wire:wire-refused)))
      (ok (null (wire:wire-error-reason condition)))
      (ok (null (wire:wire-error-text condition)))
      (ok (null (wire:wire-error-versions condition))))))

(deftest a-condition-prints-its-reason-and-text
  (let ((printed (princ-to-string (make-condition 'wire:wire-refused :reason :version
                                                                     :text "this run speaks 2"))))
    (ok (search "version" printed))
    (ok (search "this run speaks 2" printed)))
  (ok (plusp (length (princ-to-string (make-condition 'wire:wire-error))))))

(deftest what-the-wire-signals
  (testing "encode: reason :no-wire-form, the datum, restart use-value"
    (let* ((seen nil)
           (value (handler-bind ((wire:wire-encode-error
                                   (lambda (condition)
                                     (setf seen (list (wire:wire-error-reason condition)
                                                      (hash-table-p (wire:wire-error-datum condition))
                                                      (and (find-restart 'use-value condition) t)))
                                     (use-value nil condition))))
                    (wire:wire-value (make-hash-table)))))
      (ok (equal seen '(:no-wire-form t t)))
      (ok (eq value :null) "the value given to use-value is encoded in its place")))
  (testing "decode a symbol that is not there: reason :unknown-symbol, restart use-value"
    (let* ((seen nil)
           (datum (handler-bind ((wire:wire-decode-error
                                   (lambda (condition)
                                     (setf seen (list (wire:wire-error-reason condition)
                                                      (and (find-restart 'use-value condition) t)))
                                     (use-value 'car condition))))
                    (wire:wire-datum
                     (json:decode "{\"$sym\":\"ui-protocol:no-such-symbol-of-the-wire\"}")))))
      (ok (equal seen '(:unknown-symbol t)))
      (ok (eq datum 'car))))
  (testing "decode what is malformed"
    (handler-case (progn (setf *sink* (wire:decode-message "{\"type\":\"events\"}")) (fail "no error"))
      (wire:wire-decode-error (condition)
        (ok (eq (wire:wire-error-reason condition) :malformed)))))
  (testing "a closed channel"
    (multiple-value-bind (a b) (wire:make-memory-channel-pair)
      (declare (ignore b))
      (wire:channel-close a)
      (ok (signals (setf *sink* (wire:channel-send a "x")) 'wire:wire-channel-closed)))))

(deftest the-run-end-answers-a-peer-with-data-not-conditions
  (with-fixtures ((wired wired))
    (destructuring-bind (run endpoint) wired
      (multiple-value-bind (connection peer) (dial endpoint)
        (say peer '(:type :hello :versions (9)))
        (ok (integerp (wire:wire-pump connection)) "a refusal is a message, not a WIRE-REFUSED here")
        (ok (eq (getf (hear peer) :type) :refused))
        (ok (ui:ui-run-live-p run))))))
