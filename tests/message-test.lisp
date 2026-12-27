(in-package #:ui-wire/tests)

;;; Messages of wire version 1.0: a plist in Lisp, one JSON object on the wire.

(defparameter *message-rows*
  '(;; view to run
    ((:type :hello :versions (1))
     "{\"type\":\"hello\",\"versions\":[1]}")
    ((:type :hello :versions (1 2) :view 7 :class :compact :root ("w" "count")
      :principal (:person "Ada") :commit 4 :run "run-1" :token "s3cret")
     "{\"type\":\"hello\",\"versions\":[1,2],\"view\":7,\"class\":\"compact\",\"root\":[\"w\",\"count\"],\"principal\":[\"person\",\"Ada\"],\"commit\":4,\"run\":\"run-1\",\"token\":\"s3cret\"}")
    ((:type :hello :versions (1) :view "tablet" :principal "Ada")
     "{\"type\":\"hello\",\"versions\":[1],\"view\":\"tablet\",\"principal\":\"Ada\"}")
    ((:type :events :events ((:id 1 :commit 1 :handle 2 :event :change :payload ("Ada"))
                             (:id 2 :handle 3 :event :click :queued t)
                             (:id 3 :commit 2 :handle 2 :event :change :payload ("Bo") :saw nil)))
     "{\"type\":\"events\",\"events\":[{\"id\":1,\"commit\":1,\"handle\":2,\"event\":\"change\",\"payload\":[\"Ada\"]},{\"id\":2,\"handle\":3,\"event\":\"click\",\"queued\":true},{\"id\":3,\"commit\":2,\"handle\":2,\"event\":\"change\",\"payload\":[\"Bo\"],\"saw\":null}]}")
    ((:type :ack :commit 3 :results 2) "{\"type\":\"ack\",\"commit\":3,\"results\":2}")
    ((:type :ack :commit 1 :results 0) "{\"type\":\"ack\",\"commit\":1,\"results\":0}")
    ((:type :ack) "{\"type\":\"ack\"}")
    ((:type :resync :commit 2) "{\"type\":\"resync\",\"commit\":2}")
    ((:type :resync) "{\"type\":\"resync\"}")
    ((:type :facts :facts ((:width 640) (:pointer nil)))
     "{\"type\":\"facts\",\"facts\":[[{\"$kw\":\"width\"},640],[{\"$kw\":\"pointer\"},null]]}")
    ((:type :bye) "{\"type\":\"bye\"}")
    ;; run to view
    ((:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1)
     "{\"type\":\"welcome\",\"version\":[1,0],\"run\":\"run-1\",\"view\":1,\"class\":\"full\",\"commit\":1}")
    ((:type :welcome :version (1 0) :run "run-1" :view :main :class :full :commit 1 :root ("w" "count"))
     "{\"type\":\"welcome\",\"version\":[1,0],\"run\":\"run-1\",\"view\":{\"$kw\":\"main\"},\"class\":\"full\",\"commit\":1,\"root\":[\"w\",\"count\"]}")
    ((:type :refused :reason :version :versions (1) :text "version: this run speaks 1")
     "{\"type\":\"refused\",\"reason\":\"version\",\"versions\":[1],\"text\":\"version: this run speaks 1\"}")
    ((:type :refused :reason :token) "{\"type\":\"refused\",\"reason\":\"token\"}")
    ((:type :frame :kind :ops :commit 2 :ops ((:set 3 :enabled t)) :seen 3 :from 1)
     "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":2,\"ops\":[[\"set\",3,\"enabled\",true]],\"seen\":3,\"from\":1}")
    ((:type :frame :kind :ops :commit 3 :ops () :seen 0 :from 2)
     "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":3,\"ops\":[],\"seen\":0,\"from\":2}")
    ((:type :frame :kind :tree :commit 1
      :ops ((:create 4 ui:text ((:string . "0") (:enabled . t))) (:insert 0 4 0))
      :seen 0 :keys ((4 "count")) :rules ((4 :click :queue)))
     "{\"type\":\"frame\",\"kind\":\"tree\",\"commit\":1,\"ops\":[[\"create\",4,\"ui-protocol:text\",[\"string\",\"0\",\"enabled\",true]],[\"insert\",0,4,0]],\"seen\":0,\"keys\":[[4,\"count\"]],\"rules\":[{\"handle\":4,\"event\":\"click\",\"offline\":\"queue\"}]}")
    ((:type :frame :kind :tree :commit 1 :ops () :seen 0 :rules ())
     "{\"type\":\"frame\",\"kind\":\"tree\",\"commit\":1,\"ops\":[],\"seen\":0,\"rules\":[]}")
    ((:type :frame :kind :end :commit 4 :ops ((:remove 0 1) (:destroy 1)) :seen 4 :from 4)
     "{\"type\":\"frame\",\"kind\":\"end\",\"commit\":4,\"ops\":[[\"remove\",0,1],[\"destroy\",1]],\"seen\":4,\"from\":4}")
    ((:type :results :results ((:id 1 :status :applied)
                               (:id 2 :status :refused :reason :gone :text "gone: node 999 is not mounted")
                               (:id 3 :status :refused :reason :stale :text "stale" :current nil)
                               (:id 4 :status :refused :reason :stale :current "Bo")))
     "{\"type\":\"results\",\"results\":[{\"id\":1,\"status\":\"applied\"},{\"id\":2,\"status\":\"refused\",\"reason\":\"gone\",\"text\":\"gone: node 999 is not mounted\"},{\"id\":3,\"status\":\"refused\",\"reason\":\"stale\",\"text\":\"stale\",\"current\":null},{\"id\":4,\"status\":\"refused\",\"reason\":\"stale\",\"current\":\"Bo\"}]}")
    ((:type :link :link :detached :reason :ended)
     "{\"type\":\"link\",\"link\":\"detached\",\"reason\":\"ended\"}")
    ((:type :link :link :detached) "{\"type\":\"link\",\"link\":\"detached\"}")
    ((:type :layout :commit 12 :rectangles ((5 (0 0 180 400)) (7 (-8 0 712 352))))
     "{\"type\":\"layout\",\"commit\":12,\"rectangles\":[[5,[0,0,180,400]],[7,[-8,0,712,352]]]}")
    ;; both ways
    ((:type :restoration :entries ((("w" "name") :caret 3 :selection (1 2))))
     "{\"type\":\"restoration\",\"entries\":[[[\"w\",\"name\"],[\"caret\",3,\"selection\",[1,2]]]]}")
    ((:type :restoration :entries ((("w") :width 800)) :replace t)
     "{\"type\":\"restoration\",\"entries\":[[[\"w\"],[\"width\",800]]],\"replace\":true}")
    ((:type :ping :n 5) "{\"type\":\"ping\",\"n\":5}")
    ((:type :ping) "{\"type\":\"ping\"}")
    ((:type :pong :n 5) "{\"type\":\"pong\",\"n\":5}")
    ((:type :error :reason :unknown-message :of "flurb" :text "unknown-message")
     "{\"type\":\"error\",\"reason\":\"unknown-message\",\"of\":\"flurb\",\"text\":\"unknown-message\"}")
    ((:type :error :reason :malformed) "{\"type\":\"error\",\"reason\":\"malformed\"}"))
  "(message text): the exact text of a message, keys in the table's order.")

(deftest every-message-encodes-to-its-exact-text
  (loop for (message text) in *message-rows*
        do (ok (equal (wire:encode-message message) text) text)))

(deftest every-message-decodes-back
  (loop for (message text) in *message-rows*
        do (ok (equal (wire:decode-message text) message) text)))

(deftest every-type-of-the-table-has-a-row
  (let ((seen (remove-duplicates (mapcar (lambda (row) (getf (first row) :type)) *message-rows*))))
    (dolist (entry (wire:wire-message-types))
      (ok (member (first entry) seen) (format nil "~(~A~)" (first entry))))))

(deftest the-message-table-is-data
  ;; Wire 1.1 (ui-wire 0.3.0): HELLO has MINOR and PAIRING, WELCOME has CREDENTIAL and
  ;; EXPIRES, each at the end of its optional keys; the version is 1.1.
  ;; Wire 1.2 (ui-wire 0.9.0): WELCOME has ASSETS and FRAME has CLASSES, in the same way; the
  ;; version is 1.2.
  (ok (equal (wire:wire-message-types)
             '((:hello :direction :to-run :required (:versions)
                :optional (:view :class :root :principal :commit :run :token :capabilities
                           :minor :pairing))
               (:events :direction :to-run :required (:events) :optional ())
               (:ack :direction :to-run :required () :optional (:commit :results))
               (:resync :direction :to-run :required () :optional (:commit))
               (:facts :direction :to-run :required (:facts) :optional ())
               (:bye :direction :to-run :required () :optional ())
               (:welcome :direction :to-view :required (:version :run :view :class :commit)
                :optional (:root :credential :expires :assets))
               (:refused :direction :to-view :required (:reason) :optional (:versions :text))
               (:frame :direction :to-view :required (:kind :commit :ops :seen)
                :optional (:from :keys :rules :classes))
               (:results :direction :to-view :required (:results) :optional ())
               (:link :direction :to-view :required (:link) :optional (:reason))
               (:layout :direction :to-view :required (:commit :rectangles) :optional ())
               (:restoration :direction :both :required (:entries) :optional (:replace))
               (:ping :direction :both :required () :optional (:n))
               (:pong :direction :both :required () :optional (:n))
               (:error :direction :both :required (:reason) :optional (:of :text)))))
  (ok (equal (wire:wire-reserved-types) '(:call :reply :cancel :module :bulk)))
  (ok (equal (wire:wire-versions) '((1 3))))
  (testing "each call returns a fresh list"
    (ok (not (eq (wire:wire-message-types) (wire:wire-message-types))))))

(deftest decoding-orders-the-keys-and-drops-what-it-does-not-know
  (ok (equal (wire:decode-message
              "{\"seen\":3,\"ops\":[[\"set\",3,\"enabled\",true]],\"future\":[1],\"from\":1,\"commit\":2,\"kind\":\"ops\",\"type\":\"frame\"}")
             '(:type :frame :kind :ops :commit 2 :ops ((:set 3 :enabled t)) :seen 3 :from 1)))
  (testing "an unknown key inside an event, a result and a rule is dropped too"
    (ok (equal (wire:decode-message
                "{\"type\":\"events\",\"events\":[{\"later\":1,\"event\":\"click\",\"handle\":3,\"id\":2}]}")
               '(:type :events :events ((:id 2 :handle 3 :event :click)))))
    (ok (equal (wire:decode-message
                "{\"type\":\"results\",\"results\":[{\"later\":1,\"status\":\"applied\",\"id\":2}]}")
               '(:type :results :results ((:id 2 :status :applied)))))
    (ok (equal (wire:decode-message
                "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":2,\"ops\":[],\"seen\":0,\"rules\":[{\"handle\":4,\"event\":\"click\",\"offline\":\"queue\",\"rate\":[\"debounce\",0.2]}]}")
               '(:type :frame :kind :ops :commit 2 :ops () :seen 0 :rules ((4 :click :queue)))))))

(deftest an-optional-key-that-is-null-reads-as-absent
  (ok (equal (wire:decode-message "{\"type\":\"ping\",\"n\":null}") '(:type :ping)))
  (ok (equal (wire:decode-message "{\"type\":\"hello\",\"versions\":[1],\"view\":null,\"token\":null}")
             '(:type :hello :versions (1))))
  (ok (equal (wire:decode-message
              "{\"type\":\"events\",\"events\":[{\"id\":1,\"handle\":2,\"event\":\"change\",\"queued\":false,\"payload\":null,\"commit\":null}]}")
             '(:type :events :events ((:id 1 :handle 2 :event :change)))))
  (testing "but saw, current and rules say something when they are there, also null or empty"
    (ok (equal (wire:decode-message
                "{\"type\":\"events\",\"events\":[{\"id\":1,\"handle\":2,\"event\":\"change\",\"saw\":null}]}")
               '(:type :events :events ((:id 1 :handle 2 :event :change :saw nil)))))
    (ok (equal (wire:decode-message
                "{\"type\":\"results\",\"results\":[{\"id\":1,\"status\":\"refused\",\"reason\":\"stale\",\"current\":null,\"text\":null}]}")
               '(:type :results :results ((:id 1 :status :refused :reason :stale :current nil)))))
    (ok (equal (wire:decode-message
                "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":2,\"ops\":[],\"seen\":0,\"rules\":[],\"from\":null}")
               '(:type :frame :kind :ops :commit 2 :ops () :seen 0 :rules ())))))

(deftest encoding-leaves-out-an-optional-key-that-is-nil
  (ok (equal (wire:encode-message '(:type :ping :n nil)) "{\"type\":\"ping\"}"))
  (ok (equal (wire:encode-message '(:type :link :link :detached :reason nil))
             "{\"type\":\"link\",\"link\":\"detached\"}"))
  (testing "the keys are written in the table's order whatever the plist's"
    (ok (equal (wire:encode-message '(:from 1 :seen 3 :ops ((:set 3 :enabled t)) :commit 2 :kind :ops :type :frame))
               "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":2,\"ops\":[[\"set\",3,\"enabled\",true]],\"seen\":3,\"from\":1}")))
  (testing "a key that is not of the type is not written"
    (ok (equal (wire:encode-message '(:type :ping :n 1 :extra 2)) "{\"type\":\"ping\",\"n\":1}"))))

(deftest capabilities-are-an-open-object
  (let* ((text (wire:encode-message
                '(:type :hello :versions (1)
                  :capabilities (:services (:clipboard) :module nil :catalog (ui:text ui:button)))))
         (back (getf (wire:decode-message text) :capabilities)))
    (ok (equal text "{\"type\":\"hello\",\"versions\":[1],\"capabilities\":{\"services\":[{\"$kw\":\"clipboard\"}],\"module\":null,\"catalog\":[{\"$sym\":\"ui-protocol:text\"},{\"$sym\":\"ui-protocol:button\"}]}}"))
    (ok (equal (getf back :services) '(:clipboard)))
    (ok (equal (getf back :catalog) '(ui:text ui:button)))
    (ok (null (getf back :module))))
  (testing "a capability this end has never heard of is kept"
    (ok (equal (getf (getf (wire:decode-message
                            "{\"type\":\"hello\",\"versions\":[1],\"capabilities\":{\"haptics\":true}}")
                           :capabilities)
                     :haptics)
               t))))

(deftest a-type-this-end-does-not-know-decodes-to-its-name
  (ok (equal (wire:decode-message "{\"type\":\"flurb\",\"x\":1}") '(:type "flurb"))
      "the name stays a string: no keyword is made for it")
  (dolist (type (wire:wire-reserved-types))
    (let ((name (wire:wire-name type)))
      (ok (equal (wire:decode-message (format nil "{\"type\":\"~A\",\"id\":1}" name))
                 (list :type name))
          (format nil "~A is reserved, not known" name)))))

(deftest what-is-no-message-is-a-decode-error
  (dolist (text '("this is not JSON" "" "[1,2]" "12" "{\"no\":\"type\"}" "{\"type\":5}"
                  ;; a required key is missing
                  "{\"type\":\"events\"}" "{\"type\":\"hello\"}" "{\"type\":\"frame\",\"kind\":\"ops\"}"
                  "{\"type\":\"welcome\",\"version\":[1,0]}"
                  ;; a value of the wrong shape
                  "{\"type\":\"hello\",\"versions\":\"1\"}" "{\"type\":\"hello\",\"versions\":[\"1\"]}"
                  "{\"type\":\"frame\",\"kind\":\"paint\",\"commit\":1,\"ops\":[],\"seen\":0}"
                  "{\"type\":\"frame\",\"kind\":\"ops\",\"commit\":1,\"ops\":[[\"paint\",1]],\"seen\":0}"
                  "{\"type\":\"events\",\"events\":[{\"id\":1,\"event\":\"change\"}]}"
                  "{\"type\":\"events\",\"events\":[{\"id\":\"1\",\"handle\":2,\"event\":\"change\"}]}"
                  "{\"type\":\"results\",\"results\":[{\"id\":1}]}"
                  "{\"type\":\"link\",\"link\":\"gone\"}"
                  "{\"type\":\"restoration\",\"entries\":[[\"w\"]]}"
                  "{\"type\":\"facts\",\"facts\":[[1,2,3]]}"
                  ;; a wire value that does not decode
                  "{\"type\":\"events\",\"events\":[{\"id\":1,\"handle\":2,\"event\":\"change\",\"payload\":[{\"$what\":1}]}]}"))
    (ok (signals (setf *sink* (wire:decode-message text)) 'wire:wire-decode-error) text))
  (handler-case (progn (setf *sink* (wire:decode-message "this is not JSON")) (fail "no error"))
    (wire:wire-decode-error (e)
      (ok (eq (wire:wire-error-reason e) :malformed))
      (ok (equal (wire:wire-error-source e) "this is not JSON")))))

(deftest reasons-are-an-open-set
  (ok (equal (wire:decode-message "{\"type\":\"refused\",\"reason\":\"a-later-reason\"}")
             '(:type :refused :reason :a-later-reason)))
  (ok (equal (wire:decode-message "{\"type\":\"error\",\"reason\":\"a-later-reason\"}")
             '(:type :error :reason :a-later-reason)))
  (ok (equal (wire:decode-message "{\"type\":\"results\",\"results\":[{\"id\":1,\"status\":\"refused\",\"reason\":\"a-later-reason\"}]}")
             '(:type :results :results ((:id 1 :status :refused :reason :a-later-reason))))))

(deftest encoding-what-is-no-message-is-an-encode-error
  (ok (signals (setf *sink* (wire:encode-message '(:type :flurb))) 'wire:wire-encode-error))
  (ok (signals (setf *sink* (wire:encode-message '(:versions (1)))) 'wire:wire-encode-error))
  (testing "a prop value with no wire form"
    (ok (signals (setf *sink* (wire:encode-message
                               (list :type :frame :kind :ops :commit 2
                                     :ops (list (list :set 1 :value #'car)) :seen 0)))
                 'wire:wire-encode-error))))
