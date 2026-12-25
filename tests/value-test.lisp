(in-package #:ui-wire/tests)

;;; Wire values: Lisp data in JSON (UW contract, the value table).

(defun value-text (datum)
  "DATUM as the JSON text of its wire value."
  (json:encode (wire:wire-value datum)))

(defun text-value (text)
  "The datum the JSON TEXT stands for."
  (wire:wire-datum (json:decode text)))

(defparameter *value-rows*
  '(("Hello" "\"Hello\"")
    ("" "\"\"")
    (0 "0")
    (-7 "-7")
    (9007199254740991 "9007199254740991")
    (-9007199254740991 "-9007199254740991")
    (9007199254740992 "{\"$int\":\"9007199254740992\"}")
    (-9007199254740992 "{\"$int\":\"-9007199254740992\"}")
    (123456789012345678901234567890 "{\"$int\":\"123456789012345678901234567890\"}")
    (1.5d0 "1.5")
    (-0.25d0 "-0.25")
    (2/3 "{\"$ratio\":[2,3]}")
    (-1/2 "{\"$ratio\":[-1,2]}")
    (t "true")
    (nil "null")
    (:value "{\"$kw\":\"value\"}")
    (:on-change "{\"$kw\":\"on-change\"}")
    (:|Foo| "{\"$kw\":\"|Foo\"}")
    (ui:text "{\"$sym\":\"ui-protocol:text\"}")
    (car "{\"$sym\":\"common-lisp:car\"}")
    (#\a "{\"$char\":\"a\"}")
    ((1 "a" :b) "[1,\"a\",{\"$kw\":\"b\"}]")
    ((nil t) "[null,true]")
    (((1 2) (3)) "[[1,2],[3]]")
    ((1 . 2) "{\"$cons\":[1,2]}")
    ((1 2 . 3) "{\"$cons\":[1,{\"$cons\":[2,3]}]}")
    (#(1 2) "{\"$vec\":[1,2]}")
    (#() "{\"$vec\":[]}")
    (("w" (:run-key "editor")) "[\"w\",[{\"$kw\":\"run-key\"},\"editor\"]]")
    ((:person "Ada") "[{\"$kw\":\"person\"},\"Ada\"]"))
  "(datum text): each row of the value table, both ways.")

(deftest every-row-encodes-to-its-text
  (loop for (datum text) in *value-rows*
        do (ok (equal (value-text datum) text)
               (format nil "~S is ~A" datum text))))

(deftest every-row-decodes-to-its-datum
  (loop for (datum text) in *value-rows*
        do (ok (equalp (text-value text) datum)
               (format nil "~A is ~S" text datum))))

(deftest decoding-keeps-the-type-of-a-row
  (ok (stringp (text-value "\"a\"")))
  (ok (integerp (text-value "12")))
  (ok (typep (text-value "1.5") 'double-float))
  (ok (typep (text-value "1.0") 'double-float) "a number written with a fraction is a float")
  (ok (listp (text-value "[1,2]")) "an array is a list, not a vector")
  (ok (simple-vector-p (text-value "{\"$vec\":[1,2]}")))
  (ok (characterp (text-value "{\"$char\":\"a\"}")))
  (ok (eql (text-value "{\"$int\":\"12\"}") 12) "a small $int is still that integer"))

(deftest false-decodes-to-nil
  (ok (null (text-value "false")))
  (ok (equal (text-value "[false,null,true]") '(nil nil t))))

(deftest a-single-float-travels-as-its-shortest-decimal
  (ok (equal (value-text 1.5f0) "1.5"))
  (ok (eql (text-value (value-text 1.5f0)) 1.5d0) "it comes back as a double")
  (ok (equal (value-text 0.1d0) "0.1")))

(deftest an-uninterned-symbol-stays-uninterned
  (let ((text (value-text '#:g1)))
    (ok (equal text "{\"$sym\":\"#:g1\"}"))
    (let ((symbol (text-value text)))
      (ok (symbolp symbol))
      (ok (null (symbol-package symbol)))
      (ok (equal (symbol-name symbol) "G1")))))

(deftest readable-data-round-trips
  (dolist (datum (list '(:fire ("main" "inc") :click)
                       '(("w" "name") :caret 3 :selection (1 . 4))
                       '(ui:text-input :value "Ada" :on-change (:name))
                       (list 1 2/3 "x" #\y :z nil t (expt 10 30) '(nested (deeper "list")))
                       '((:a . 1) (:b . "two") (:c . (3 4)))))
    (ok (equal (text-value (value-text datum)) datum)
        (format nil "~S" datum))))

(deftest names
  (testing "a keyword's wire name is its name in lower case"
    (ok (equal (wire:wire-name :value) "value"))
    (ok (equal (wire:wire-name :on-change) "on-change"))
    (ok (eq (wire:wire-keyword "value") :value))
    (ok (eq (wire:wire-keyword "on-change") :on-change)))
  (testing "a name with a lower-case character, or one that starts with |, is written exactly behind a |"
    (ok (equal (wire:wire-name :|Foo|) "|Foo"))
    (ok (eq (wire:wire-keyword "|Foo") :|Foo|))
    (ok (equal (wire:wire-name :|\|X|) "||X"))
    (ok (eq (wire:wire-keyword "||X") :|\|X|)))
  (testing "the package of a symbol follows the same rule"
    (ok (equal (value-text 'ui:text-input) "{\"$sym\":\"ui-protocol:text-input\"}"))
    (ok (eq (text-value "{\"$sym\":\"ui-protocol:text-input\"}") 'ui:text-input))
    (ok (eq (text-value "{\"$sym\":\"stack-ui:text-input\"}") 'ui:text-input)
        "a nickname of the package is taken on decode")))

(deftest what-has-no-wire-form-is-an-encode-error
  (dolist (datum (list #'car (make-hash-table) (make-condition 'simple-error)
                       (let ((ring (list 1 2))) (setf (cddr ring) ring) ring)))
    (ok (signals (setf *sink* (wire:wire-value datum)) 'wire:wire-encode-error)))
  (testing "inside a list too"
    (ok (signals (setf *sink* (wire:wire-value (list 1 (list 2 #'car)))) 'wire:wire-encode-error)))
  (testing "the condition names the datum and a reason"
    (handler-case (progn (setf *sink* (wire:wire-value #'car)) (fail "no error"))
      (wire:wire-encode-error (e)
        (ok (eq (wire:wire-error-datum e) #'car))
        (ok (eq (wire:wire-error-reason e) :no-wire-form))
        (ok (stringp (wire:wire-error-text e)))))))

(deftest use-value-encodes-another-datum-in-its-place
  (ok (equal (json:encode
              (handler-bind ((wire:wire-encode-error
                               (lambda (e) (declare (ignore e)) (use-value "a function"))))
                (wire:wire-value (list 1 #'car 2))))
             "[1,\"a function\",2]")))

(deftest an-object-that-is-no-tagged-form-is-a-decode-error
  (dolist (text '("{\"$what\":1}" "{}" "{\"a\":1}" "{\"$kw\":5}" "{\"$cons\":[1]}"
                  "{\"$kw\":\"a\",\"$sym\":\"common-lisp:car\"}" "{\"$int\":\"twelve\"}"
                  "{\"$ratio\":[1,0]}" "{\"$char\":\"ab\"}" "{\"$sym\":\"car\"}"
                  "[1,{\"$what\":1}]"))
    (ok (signals (setf *sink* (text-value text)) 'wire:wire-decode-error) text))
  (handler-case (progn (setf *sink* (text-value "{\"$what\":1}")) (fail "no error"))
    (wire:wire-decode-error (e)
      (ok (eq (wire:wire-error-reason e) :malformed)))))

(deftest a-peer-cannot-make-symbols-or-packages
  (testing "a symbol that does not exist"
    (ok (signals (setf *sink* (text-value "{\"$sym\":\"ui-protocol:no-such-symbol-of-the-wire\"}"))
                 'wire:wire-decode-error))
    (ok (null (find-symbol "NO-SUCH-SYMBOL-OF-THE-WIRE" (find-package '#:ui-protocol)))
        "decoding did not intern it"))
  (testing "a package that does not exist"
    (ok (signals (setf *sink* (text-value "{\"$sym\":\"no-such-package-of-the-wire:x\"}"))
                 'wire:wire-decode-error))
    (ok (null (find-package "NO-SUCH-PACKAGE-OF-THE-WIRE"))))
  (testing "the reason is :unknown-symbol and the source is named"
    (handler-case (progn (setf *sink* (text-value "{\"$sym\":\"ui-protocol:no-such-symbol-of-the-wire\"}"))
                         (fail "no error"))
      (wire:wire-decode-error (e)
        (ok (eq (wire:wire-error-reason e) :unknown-symbol))
        (ok (equal (wire:wire-error-source e) "ui-protocol:no-such-symbol-of-the-wire")))))
  (testing "use-value gives the datum to take instead"
    (ok (equal (handler-bind ((wire:wire-decode-error
                                (lambda (e) (declare (ignore e)) (use-value :unknown))))
                 (text-value "[1,{\"$sym\":\"ui-protocol:no-such-symbol-of-the-wire\"}]"))
               '(1 :unknown)))))

;;; ---- Ops ----

(defparameter *op-rows*
  '(((:create 5 ui:text ((:string . "Hello") (:enabled . t) (:a11y . nil)))
     "[\"create\",5,\"ui-protocol:text\",[\"string\",\"Hello\",\"enabled\",true,\"a11y\",null]]")
    ((:create 6 ui:window ())
     "[\"create\",6,\"ui-protocol:window\",[]]")
    ((:set 4 :value "Bo") "[\"set\",4,\"value\",\"Bo\"]")
    ((:set 3 :on-click :save) "[\"set\",3,\"on-click\",{\"$kw\":\"save\"}]")
    ((:set 2 :on-change (:name)) "[\"set\",2,\"on-change\",[{\"$kw\":\"name\"}]]")
    ((:set 3 :enabled nil) "[\"set\",3,\"enabled\",null]")
    ((:insert 1 5 0) "[\"insert\",1,5,0]")
    ((:remove 1 5) "[\"remove\",1,5]")
    ((:destroy 5) "[\"destroy\",5]"))
  "(op text): an op of ui-protocol and its array on the wire.")

(deftest every-op-is-an-array-one-to-one
  (loop for (op text) in *op-rows*
        do (ok (equal (json:encode (wire:wire-op op)) text) text)
           (ok (equal (wire:wire-op-datum (json:decode text)) op) (format nil "~S" op))))

(deftest an-op-that-is-none-is-a-decode-error
  (dolist (text '("[\"paint\",1]" "[\"set\",1,\"value\"]" "[\"create\",1,\"ui-protocol:text\",[\"string\"]]"
                  "[\"create\",1,\"ui-protocol:no-such-widget-of-the-wire\",[]]"
                  "[\"insert\",\"a\",2,0]" "{\"op\":\"set\"}" "[]" "\"set\""))
    (ok (signals (setf *sink* (wire:wire-op-datum (json:decode text))) 'wire:wire-decode-error)
        text)))

(deftest the-ops-of-every-gallery-program-round-trip
  (dolist (name (gallery:gallery-names :all t))
    (let ((run (hl:make-headless-ui (gallery:gallery-program name)
                                    :name (format nil "ui-wire-ops-~(~A~)" name))))
      (unwind-protect
           (let* ((view (hl:make-headless-view run))
                  (ops (loop for (nil ops nil) in (hl:headless-view-frames view) append ops)))
             (ok (plusp (length ops)) (format nil "~(~A~) has ops" name))
             (ok (every (lambda (op)
                          (equal (wire:wire-op-datum (json:decode (json:encode (wire:wire-op op))))
                                 op))
                        ops)
                 (format nil "the ~D ops of ~(~A~) come back equal" (length ops) name)))
        (stop run)))))
