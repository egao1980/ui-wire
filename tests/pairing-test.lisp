(in-package #:ui-wire/tests)

;;; Credentials and pairing at the run end, wire 1.1 (ui-wire 0.3.0; cl-stack
;;; docs/capabilities/ui.md, "ui-wire pairing and credentials contract"). The peer is a
;;; scripted view that talks in message plists, as in endpoint-test.

(defmacro with-store-run ((run endpoint store &rest options) &body body)
  "BODY with the conformance program on a headless RUN (run id \"run-1\") behind ENDPOINT,
an endpoint with the credential store STORE and the OPTIONS of MAKE-WIRE-ENDPOINT. The run
is stopped on the way out."
  `(let* ((,run (conf:make-conformance-run :run-id "run-1"))
          (,endpoint (wire:make-wire-endpoint ,run :run-id "run-1" :credentials ,store
                                              ,@options)))
     (declare (ignorable ,endpoint))
     (unwind-protect (progn ,@body)
       (stop ,run))))

(defun answers (run endpoint &rest hello)
  "What the run end answers a hello on a new channel: the messages."
  (nth-value 2 (apply #'attach run endpoint hello)))

(defun pair (run endpoint code &rest hello)
  "A 1.1 end says hello with CODE on a new channel. Returns the messages of the answer."
  (apply #'answers run endpoint :minor 1 :pairing code hello))

(defun answer-text (run endpoint hello-text)
  "The text of the first message the run end answers the text HELLO-TEXT with."
  (multiple-value-bind (connection peer) (dial endpoint)
    (say-text peer hello-text)
    (turn run connection)
    (wire:channel-receive peer)))

(defparameter *token-refused* '(:type :refused :reason :token :text "token: not accepted"))

(defparameter *code-refused*
  '(:type :refused :reason :pairing :text "pairing: the code is not accepted"))

(defparameter *welcome-1.0*
  '(:type :welcome :version (1 0) :run "run-1" :view 1 :class :full :commit 1)
  "The welcome of the first view of a run, to an end that says no minor: as in 0.2.0.")

;;; ---- The messages ----

(deftest the-messages-of-1.1
  (testing "hello: minor and pairing, after the keys of 1.0"
    (let ((text "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":\"K7QX-2M9D\"}"))
      (ok (equal (wire:encode-message '(:type :hello :versions (1) :minor 1 :pairing "K7QX-2M9D"))
                 text))
      (ok (equal (wire:decode-message text)
                 '(:type :hello :versions (1) :minor 1 :pairing "K7QX-2M9D"))))
    (ok (equal (wire:encode-message '(:type :hello :pairing "K7QX-2M9D" :minor 1 :token "t"
                                      :view 1 :versions (1)))
               "{\"type\":\"hello\",\"versions\":[1],\"view\":1,\"token\":\"t\",\"minor\":1,\"pairing\":\"K7QX-2M9D\"}")))
  (testing "welcome: credential and expires, after root"
    (let ((text "{\"type\":\"welcome\",\"version\":[1,1],\"run\":\"r\",\"view\":1,\"class\":\"full\",\"commit\":3,\"credential\":\"abc\",\"expires\":60}")
          (message '(:type :welcome :version (1 1) :run "r" :view 1 :class :full :commit 3
                     :credential "abc" :expires 60)))
      (ok (equal (wire:encode-message message) text))
      (ok (equal (wire:decode-message text) message))))
  (testing "a minor, a code, a credential or a life of the wrong kind is no message"
    (dolist (text '("{\"type\":\"hello\",\"versions\":[1],\"minor\":\"1\"}"
                    "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":7}"
                    "{\"type\":\"welcome\",\"version\":[1,1],\"run\":\"r\",\"view\":1,\"class\":\"full\",\"commit\":3,\"credential\":7}"
                    "{\"type\":\"welcome\",\"version\":[1,1],\"run\":\"r\",\"view\":1,\"class\":\"full\",\"commit\":3,\"expires\":\"60\"}"))
      (ok (signals (setf *sink* (wire:decode-message text)) 'wire:wire-decode-error) text)))
  (testing "the reasons of 1.1 are names like any other"
    (ok (equal (wire:decode-message "{\"type\":\"refused\",\"reason\":\"expired\"}")
               '(:type :refused :reason :expired)))
    (ok (equal (wire:encode-message '(:type :link :link :detached :reason :revoked))
               "{\"type\":\"link\",\"link\":\"detached\",\"reason\":\"revoked\"}"))))

;;; ---- A credential of the store ----

(deftest a-token-of-the-store-attaches
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential)
        (wire:issue-credential store "laptop" :principal '(:agent "Robo"))
      (with-store-run (run endpoint store)
        (ok (eq (wire:wire-endpoint-credentials endpoint) store))
        (ok (wire:wire-endpoint-authenticated-p endpoint)
            "an endpoint with a store takes no hello's own claim")
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :token token :principal "Mallory")
          (declare (ignore peer))
          (ok (equal (types messages) '(:welcome :frame)))
          (ok (equal (first messages) *welcome-1.0*))
          (ok (equal (ui:ui-view-principal run 1) '(:agent "Robo"))
              "the credential's principal, not the hello's")
          (ok (eq (wire:wire-connection-credential connection) credential)))))))

(deftest a-credential-with-no-principal-is-the-runs-default
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop"))
         (default (with-run (run endpoint)
                    (attach run endpoint)
                    (ui:ui-view-principal run 1))))
    (with-store-run (run endpoint store)
      (attach run endpoint :token token :principal "Mallory")
      (ok (equal (ui:ui-view-principal run 1) default)))))

(deftest an-endpoint-without-a-store
  (with-run (run endpoint)
    (ok (null (wire:wire-endpoint-credentials endpoint)))
    (ok (not (wire:wire-endpoint-authenticated-p endpoint)))
    (let ((connection (attach run endpoint :principal "Ada" :token "anything")))
      (ok (eq (wire:wire-connection-state connection) :attached))
      (ok (null (wire:wire-connection-credential connection))))))

(deftest a-token-the-store-does-not-know-is-refused-alike
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop" :principal "Ada")))
    (with-store-run (run endpoint store)
      (flet ((refusal (&rest hello) (apply #'answers run endpoint hello))
             (changed-at (index)
               (let ((other (copy-seq token)))
                 (setf (char other index) (if (char= (char token index) #\0) #\1 #\0))
                 other)))
        (ok (equal (refusal) (list *token-refused*)) "no token")
        (ok (equal (refusal :principal "Ada") (list *token-refused*)) "a claim is no token")
        (ok (equal (refusal :token "guess") (list *token-refused*)))
        (testing "a token that differs in one character, wherever it is"
          (dolist (index '(0 1 31 32 62 63))
            (ok (equal (refusal :token (changed-at index)) (list *token-refused*))
                (format nil "character ~D" index))))
        (testing "a part of the token, the token and more, the token in upper case"
          (ok (equal (refusal :token (subseq token 0 63)) (list *token-refused*)))
          (ok (equal (refusal :token (concatenate 'string token "0")) (list *token-refused*)))
          (ok (equal (refusal :token (format nil " ~A" token)) (list *token-refused*)))
          (unless (string= token (string-upcase token))
            (ok (equal (refusal :token (string-upcase token)) (list *token-refused*)))))
        (ok (null (ui:ui-views run)) "nobody got in")
        (ok (equal (types (refusal :token token)) '(:welcome :frame)) "the token itself")))))

(deftest an-expired-credential-is-refused
  (multiple-value-bind (store advance) (clocked-store)
    (let ((token (wire:issue-credential store "laptop" :life 60)))
      (with-store-run (run endpoint store)
        (funcall advance 60)
        (ok (equal (answers run endpoint :token token :minor 1)
                   '((:type :refused :reason :expired :text "expired: the credential has expired"))))
        (ok (equal (answers run endpoint :token token) (list *token-refused*))
            "an end of 1.0 is told what 1.0 has")
        (ok (equal (answers run endpoint :token token :minor 0) (list *token-refused*)))
        (ok (null (ui:ui-views run)))))))

(deftest a-credential-lives-to-its-last-second
  (multiple-value-bind (store advance) (clocked-store)
    (let ((token (wire:issue-credential store "laptop" :life 60)))
      (with-store-run (run endpoint store)
        (funcall advance 59)
        (ok (equal (types (answers run endpoint :token token :minor 1)) '(:welcome :frame)))))))

(deftest a-revoked-credential-is-refused
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
      (with-store-run (run endpoint store)
        (wire:revoke-credential store credential)
        (ok (equal (answers run endpoint :token token :minor 1)
                   '((:type :refused :reason :revoked :text "revoked: the credential is revoked"))))
        (ok (equal (answers run endpoint :token token) (list *token-refused*))
            "an end of 1.0 is told what 1.0 has")
        (ok (null (ui:ui-views run)))))))

(deftest revoking-a-credential-ends-its-sessions
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
      (let ((other-token (wire:issue-credential store "phone")))
        (with-store-run (run endpoint store)
          (multiple-value-bind (new new-peer) (attach run endpoint :token token :minor 1)
            (multiple-value-bind (old old-peer) (attach run endpoint :token token)
              (multiple-value-bind (other other-peer) (attach run endpoint :token other-token)
                (wire:revoke-credential store credential)
                (turn run new old other)
                (ok (equal (hear-all new-peer) '((:type :link :link :detached :reason :revoked))))
                (ok (eq (hear new-peer) :eof))
                (ok (eq (wire:wire-connection-state new) :closed))
                (ok (equal (hear-all old-peer) '((:type :link :link :detached :reason :closed)))
                    "an end of 1.0 is told what 1.0 has")
                (ok (eq (hear old-peer) :eof))
                (ok (eq (wire:wire-connection-state old) :closed))
                (testing "the session of another credential goes on"
                  (ok (null (hear-all other-peer)))
                  (ok (eq (wire:wire-connection-state other) :attached))
                  (ok (equal (mapcar (lambda (view) (getf view :id)) (ui:ui-views run))
                             (list (wire:wire-connection-view other)))
                      "the run gave the two views up"))))))))))

(deftest a-session-ends-when-its-credential-expires
  (multiple-value-bind (store advance) (clocked-store)
    (let ((token (wire:issue-credential store "laptop" :life 60)))
      (with-store-run (run endpoint store)
        (multiple-value-bind (connection peer) (attach run endpoint :token token :minor 1)
          (funcall advance 59)
          (turn run connection)
          (ok (null (hear-all peer)))
          (ok (eq (wire:wire-connection-state connection) :attached))
          (funcall advance 1)
          (turn run connection)
          (ok (equal (hear-all peer) '((:type :link :link :detached :reason :expired))))
          (ok (eq (hear peer) :eof))
          (ok (eq (wire:wire-connection-state connection) :closed))
          (ok (null (ui:ui-views run))))))))

(defun served-messages (run peer &key (until :link))
  "Be the loop of RUN and read PEER until a message of type UNTIL came. Returns the
messages read, in order: the last one is of that type, unless none came."
  (let ((messages '()))
    (loop repeat 400
          do (hl:ui-step run)
             (let ((text (wire:channel-receive peer :timeout 0.05)))
               (when (stringp text)
                 (push (wire:decode-message text) messages)
                 (when (eq (getf (first messages) :type) until) (return)))))
    (nreverse messages)))

(deftest a-served-session-ends-with-its-credential
  ;; WIRE-SERVE: no pump. The reader thread hands each message to the run, and a frame is
  ;; written when it is made.
  (flet ((served (act)
           (let ((store (clocked-store)))
             (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
               (with-store-run (run endpoint store)
                 (multiple-value-bind (connection peer) (dial endpoint)
                   (wire:wire-serve connection)
                   (say peer (list :type :hello :versions '(1) :minor 1 :token token))
                   (served-messages run peer :until :frame)
                   (wire:revoke-credential store credential)
                   (funcall act run peer)
                   (let ((messages (served-messages run peer)))
                     (loop repeat 400
                           until (eq (wire:wire-connection-state connection) :closed)
                           do (hl:ui-step run) (sleep 0.01))
                     (dotimes (i 5) (hl:ui-step run))
                     (list messages
                           (wire:wire-connection-state connection)
                           (ui:ui-views run)))))))))
    (testing "at the next message of its peer, which is not handled"
      (ok (equal (served (lambda (run peer)
                           (declare (ignore run))
                           (say peer '(:type :ping :n 1))))
                 '(((:type :link :link :detached :reason :revoked)) :closed nil))))
    (testing "at the next frame of the run, which is not written"
      (ok (equal (served (lambda (run peer)
                           (declare (ignore peer))
                           (ui:ui-send '(:bump) run)))
                 '(((:type :link :link :detached :reason :revoked)) :closed nil))))))

;;; ---- Pairing ----

(deftest a-pairing-code-is-accepted-once
  (multiple-value-bind (store advance now) (clocked-store)
    (declare (ignore advance))
    (with-store-run (run endpoint store)
      (let ((code (wire:issue-pairing-code store "phone" :principal '(:person "Ada"))))
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :minor 1 :pairing code :principal "Mallory")
          (ok (equal (types messages) '(:welcome :frame)))
          (let* ((welcome (first messages))
                 (token (getf welcome :credential))
                 (credential (first (wire:list-credentials store))))
            (ok (equal (getf welcome :version) '(1 1)))
            (ok (hex-token-p token) "the welcome carries a fresh credential")
            (ok (eql (getf welcome :expires) *credential-life*)
                "and the seconds it has to live")
            (ok (= (length (wire:list-credentials store)) 1))
            (ok (equal (wire:credential-name credential) "phone") "named by the issuer")
            (ok (equal (wire:credential-principal credential) '(:person "Ada")))
            (ok (eql (wire:credential-expires credential) (+ (funcall now) *credential-life*)))
            (ok (eq (wire:wire-connection-credential connection) credential))
            (ok (equal (ui:ui-view-principal run 1) '(:person "Ada"))
                "the issuer's principal, not the hello's")
            (ok (not (wire:pairing-code-live-p store)) "the code is spent")
            (testing "the credential then attaches on its own"
              (wire:channel-close peer)
              (turn run connection)
              (multiple-value-bind (again again-peer messages)
                  (attach run endpoint :minor 1 :token token :view 1 :run "run-1")
                (declare (ignore again-peer))
                (ok (eq (getf (first messages) :type) :welcome))
                (ok (eql (getf (first messages) :view) 1))
                (ok (null (getf (first messages) :credential)) "a token is told once")
                (ok (null (getf (first messages) :expires)))
                (ok (eq (wire:wire-connection-credential again) credential))))
            (testing "the code again"
              (ok (equal (pair run endpoint code) (list *code-refused*)))
              (ok (= (length (wire:list-credentials store)) 1)))))))))

(deftest the-paired-credentials-life-is-the-issuers
  (flet ((paired (&rest options)
           (let ((store (clocked-store)))
             (with-store-run (run endpoint store)
               (let ((code (apply #'wire:issue-pairing-code store "phone" options)))
                 (list (first (pair run endpoint code))
                       (first (wire:list-credentials store))))))))
    (destructuring-bind (welcome credential) (paired :life 3600)
      (ok (eql (getf welcome :expires) 3600))
      (ok (eql (- (wire:credential-expires credential) (wire:credential-issued credential)) 3600)))
    (destructuring-bind (welcome credential) (paired :life nil)
      (ok (hex-token-p (getf welcome :credential)))
      (ok (null (getf welcome :expires)) "no life: no member")
      (ok (null (wire:credential-expires credential))))
    (ok (signals (setf *sink* (wire:issue-pairing-code (clocked-store) "phone" :life 0))
            'type-error))))

(deftest a-code-is-taken-as-a-person-types-it
  (dolist (typed '("0123-4567" "01234567" "0123 4567" " 0123-4567 " "oi23-4567" "OL23-4567"
                   "ol234567"))
    (let ((store (clocked-store :random (counting-source))))
      (with-store-run (run endpoint store)
        (ok (equal (wire:issue-pairing-code store "phone") "0123-4567"))
        (ok (equal (types (pair run endpoint typed)) '(:welcome :frame)) typed)))))

(deftest a-code-that-is-not-accepted-is-answered-one-way
  (multiple-value-bind (store advance) (clocked-store)
    (with-store-run (run endpoint store)
      (testing "no code is live"
        (ok (equal (pair run endpoint "0123-4567") (list *code-refused*))))
      (let ((code (wire:issue-pairing-code store "phone")))
        (testing "a wrong code"
          (ok (equal (pair run endpoint (another-code code)) (list *code-refused*))))
        (testing "what is no code"
          (ok (equal (pair run endpoint "x") (list *code-refused*)))
          (ok (equal (pair run endpoint (secrets:token-hex 32)) (list *code-refused*))))
        (testing "a code that was used"
          (ok (equal (types (pair run endpoint code)) '(:welcome :frame)))
          (ok (equal (pair run endpoint code) (list *code-refused*)))))
      (testing "a code that is too old"
        (let ((code (wire:issue-pairing-code store "phone")))
          (funcall advance 120)
          (ok (equal (pair run endpoint code) (list *code-refused*)))))
      (testing "a code that was taken back"
        (let ((code (wire:issue-pairing-code store "phone")))
          (wire:revoke-pairing-code store)
          (ok (equal (pair run endpoint code) (list *code-refused*)))))
      (testing "a code that was tried too often"
        (let ((code (wire:issue-pairing-code store "phone")))
          (dotimes (i 5) (pair run endpoint (another-code code)))
          (ok (equal (pair run endpoint code) (list *code-refused*)))))
      (testing "the run end closes the channel"
        (multiple-value-bind (connection peer messages)
            (attach run endpoint :minor 1 :pairing "0123-4567")
          (ok (equal messages (list *code-refused*)))
          (ok (eq (hear peer) :eof))
          (ok (eq (wire:wire-connection-state connection) :closed))))
      (ok (= (length (wire:list-credentials store)) 1) "one code was accepted, once"))))

(deftest a-code-dies-with-time
  (flet ((after (seconds)
           (multiple-value-bind (store advance) (clocked-store)
             (with-store-run (run endpoint store)
               (let ((code (wire:issue-pairing-code store "phone")))
                 (funcall advance seconds)
                 (pair run endpoint code))))))
    (ok (equal (types (after 119)) '(:welcome :frame)))
    (ok (equal (after 120) (list *code-refused*)))
    (ok (equal (after 100000) (list *code-refused*)))))

(deftest tries-are-counted
  (flet ((after-wrong (count wrong)
           (let ((store (clocked-store)))
             (with-store-run (run endpoint store)
               (let ((code (wire:issue-pairing-code store "phone")))
                 (dotimes (i count)
                   (pair run endpoint (funcall wrong code)))
                 (list (wire:pairing-code-live-p store)
                       (types (pair run endpoint code))
                       (length (wire:list-credentials store))))))))
    (testing "four wrong codes, then the right one"
      (ok (equal (after-wrong 4 #'another-code) '(t (:welcome :frame) 1))))
    (testing "the fifth wrong code kills it"
      (ok (equal (after-wrong 5 #'another-code) '(nil (:refused) 0))))
    (testing "what is no code is a try too"
      (ok (equal (after-wrong 5 (constantly "x")) '(nil (:refused) 0)))))
  (testing "a new code starts at nought"
    (let ((store (clocked-store)))
      (with-store-run (run endpoint store)
        (let ((dead (wire:issue-pairing-code store "phone")))
          (dotimes (i 5) (pair run endpoint (another-code dead))))
        (let ((code (wire:issue-pairing-code store "phone")))
          (dotimes (i 4) (pair run endpoint (another-code code)))
          (ok (equal (types (pair run endpoint code)) '(:welcome :frame))))))))

(deftest a-new-code-takes-the-place-of-the-old
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (let* ((old (wire:issue-pairing-code store "phone"))
             (new (wire:issue-pairing-code store "tablet")))
        (ok (equal (pair run endpoint old) (list *code-refused*)) "one code at a time")
        (ok (equal (types (pair run endpoint new)) '(:welcome :frame)))
        (ok (equal (mapcar #'wire:credential-name (wire:list-credentials store)) '("tablet")))))))

(deftest a-code-is-spent-by-the-hello-that-says-it
  (testing "a hello the run then refuses"
    (let ((store (clocked-store)))
      (with-store-run (run endpoint store)
        (let ((code (wire:issue-pairing-code store "phone")))
          (ok (eq (getf (first (pair run endpoint code :view :display)) :reason) :denied))
          (ok (not (wire:pairing-code-live-p store)))
          (ok (equal (pair run endpoint code) (list *code-refused*)))
          (ok (null (wire:list-credentials store)) "and no credential stays behind")))))
  (testing "a run that has ended"
    (let ((store (clocked-store)))
      (with-store-run (run endpoint store)
        (let ((code (wire:issue-pairing-code store "phone")))
          (send-program run :quit)
          (ok (eq (getf (first (pair run endpoint code)) :reason) :ended))
          (ok (not (wire:pairing-code-live-p store)))
          (ok (null (wire:list-credentials store)))))))
  (testing "a run that admits no view: the rules permit, the run denies"
    (let* ((store (clocked-store))
           (run (conf:make-conformance-run :run-id "run-1" :view-access :none))
           (endpoint (wire:make-wire-endpoint run :run-id "run-1" :credentials store)))
      (unwind-protect
           (let ((code (wire:issue-pairing-code store "phone")))
             (ok (eq (getf (first (pair run endpoint code)) :reason) :denied))
             (ok (not (wire:pairing-code-live-p store)))
             (ok (null (wire:list-credentials store)) "no credential that nobody was told"))
        (stop run)))))

(deftest pairing-is-of-1.1
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (let ((code (wire:issue-pairing-code store "phone")))
        (testing "a hello that says no minor has no pairing member: it has no token"
          (dotimes (i 6)
            (ok (equal (answers run endpoint :pairing code) (list *token-refused*))))
          (ok (equal (answers run endpoint :pairing code :minor 0) (list *token-refused*))))
        (testing "which is no try, and does not spend the code"
          (ok (wire:pairing-code-live-p store))
          (ok (equal (types (pair run endpoint code)) '(:welcome :frame))))))))

(deftest a-code-beside-a-token
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop" :principal "Bo")))
    (with-store-run (run endpoint store)
      (testing "the code decides: a wrong code is refused whatever the token"
        (wire:issue-pairing-code store "phone")
        (ok (equal (pair run endpoint "0000-0000" :token token) (list *code-refused*))))
      (testing "a right code pairs: the token beside it is not looked at"
        (let* ((code (wire:issue-pairing-code store "phone" :principal "Ada"))
               (messages (pair run endpoint code :token "guess")))
          (ok (equal (types messages) '(:welcome :frame)))
          (ok (equal (ui:ui-view-principal run (getf (first messages) :view)) '(:person "Ada"))))))))

;;; ---- An end of 1.0 ----

(deftest an-end-of-1.0-is-served-as-before
  (testing "by an endpoint with a store"
    (let* ((store (clocked-store))
           (token (wire:issue-credential store "laptop")))
      (with-store-run (run endpoint store)
        (ok (equal (answer-text run endpoint
                                (format nil "{\"type\":\"hello\",\"versions\":[1],\"token\":\"~A\"}" token))
                   "{\"type\":\"welcome\",\"version\":[1,0],\"run\":\"run-1\",\"view\":1,\"class\":\"full\",\"commit\":1}")
            "the text of 0.2.0, to the character"))))
  (testing "by an endpoint without one"
    (with-run (run endpoint)
      (ok (equal (first (answers run endpoint :principal "Ada")) *welcome-1.0*))))
  (testing "by an endpoint with a function"
    (with-run (run endpoint :authenticate (lambda (hello) (equal (getf hello :token) "s3cret")))
      (ok (equal (first (answers run endpoint :token "s3cret")) *welcome-1.0*))
      (ok (equal (answers run endpoint :token "guess") (list *token-refused*))))))

(deftest an-end-of-1.1-is-told-so
  (testing "the minor both ends have"
    (dolist (row '((1 (1 1)) (0 (1 0)) (7 (1 1))))
      (destructuring-bind (minor version) row
        (with-run (run endpoint)
          (let ((welcome (first (answers run endpoint :minor minor))))
            (ok (equal welcome (list :type :welcome :version version :run "run-1" :view 1
                                     :class :full :commit 1))
                (format nil "minor ~D" minor)))))))
  (testing "no member of 1.1 without a pairing"
    (let* ((store (clocked-store))
           (token (wire:issue-credential store "laptop")))
      (with-store-run (run endpoint store)
        (ok (equal (answer-text run endpoint
                                (format nil "{\"type\":\"hello\",\"versions\":[1],\"token\":\"~A\",\"minor\":1}" token))
                   "{\"type\":\"welcome\",\"version\":[1,1],\"run\":\"run-1\",\"view\":1,\"class\":\"full\",\"commit\":1}"))))))

;;; ---- The texts on the wire ----

(deftest pairing-on-the-wire
  (let ((store (clocked-store :random (all-of 255)))
        (hello "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":\"ZZZZ-ZZZZ\"}"))
    (with-store-run (run endpoint store)
      (ok (equal (wire:issue-pairing-code store "phone") "ZZZZ-ZZZZ"))
      (ok (equal (answer-text run endpoint hello)
                 (format nil "{\"type\":\"welcome\",\"version\":[1,1],\"run\":\"run-1\",\"view\":1,\"class\":\"full\",\"commit\":1,\"credential\":\"~A\",\"expires\":2592000}"
                         (make-string 64 :initial-element #\f))))
      (ok (equal (answer-text run endpoint hello)
                 "{\"type\":\"refused\",\"reason\":\"pairing\",\"text\":\"pairing: the code is not accepted\"}")))))

(deftest refusals-on-the-wire
  (multiple-value-bind (store advance) (clocked-store)
    (let ((short (wire:issue-credential store "short" :life 60)))
      (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
        (with-store-run (run endpoint store)
          (flet ((answer (token)
                   (answer-text run endpoint
                                (format nil "{\"type\":\"hello\",\"versions\":[1],\"token\":\"~A\",\"minor\":1}" token))))
            (funcall advance 60)
            (wire:revoke-credential store credential)
            (ok (equal (answer short)
                       "{\"type\":\"refused\",\"reason\":\"expired\",\"text\":\"expired: the credential has expired\"}"))
            (ok (equal (answer token)
                       "{\"type\":\"refused\",\"reason\":\"revoked\",\"text\":\"revoked: the credential is revoked\"}"))
            (ok (equal (answer "guess")
                       "{\"type\":\"refused\",\"reason\":\"token\",\"text\":\"token: not accepted\"}"))))))))

;;; ---- AUTHENTICATE and the store ----

(deftest authenticate-and-the-store-together
  (let ((store (clocked-store))
        (asked '()))
    (multiple-value-bind (token credential)
        (wire:issue-credential store "laptop" :principal '(:person "Ada"))
      (with-store-run (run endpoint store
                           :authenticate (lambda (hello)
                                           (push hello asked)
                                           (and (equal (getf hello :token) "s3cret")
                                                '(:agent "Robo"))))
        (flet ((principal (connection)
                 (ui:ui-view-principal run (wire:wire-connection-view connection))))
          (testing "a token of the store: the function is not asked"
            (let ((connection (attach run endpoint :token token)))
              (ok (equal (principal connection) '(:person "Ada")))
              (ok (eq (wire:wire-connection-credential connection) credential))
              (ok (null asked))))
          (testing "a token the store does not know: the function decides, as in 0.2.0"
            (let ((connection (attach run endpoint :token "s3cret")))
              (ok (equal (principal connection) '(:agent "Robo")))
              (ok (null (wire:wire-connection-credential connection)))
              (ok (equal asked '((:type :hello :versions (1) :token "s3cret"))))))
          (testing "a token neither knows"
            (ok (equal (answers run endpoint :token "guess") (list *token-refused*)))
            (ok (= (length asked) 2)))
          (testing "no token"
            (ok (equal (answers run endpoint :principal "Ada") (list *token-refused*)))
            (ok (= (length asked) 3)))
          (testing "a revoked token is not the function's to rescue"
            (wire:revoke-credential store credential)
            (setf asked '())
            (ok (eq (getf (first (answers run endpoint :token token :minor 1)) :reason) :revoked))
            (ok (null asked)))
          (testing "a code is the store's alone"
            (let ((code (wire:issue-pairing-code store "phone")))
              (ok (equal (pair run endpoint (another-code code)) (list *code-refused*)))
              (ok (equal (types (pair run endpoint code)) '(:welcome :frame)))
              (ok (null asked)))))))))

(deftest a-function-that-accepts-anyone-does-not-rescue-a-dead-credential
  (multiple-value-bind (store advance) (clocked-store)
    (let ((token (wire:issue-credential store "laptop" :life 60)))
      (with-store-run (run endpoint store :authenticate (constantly t))
        (funcall advance 60)
        (ok (eq (getf (first (answers run endpoint :token token :minor 1)) :reason) :expired))
        (ok (null (ui:ui-views run)))))))

(deftest what-is-no-store
  (with-run (run endpoint)
    (ok (signals (setf *sink* (wire:make-wire-endpoint run :credentials :all)) 'type-error))
    (ok (signals (setf *sink* (wire:make-wire-endpoint run :attach-rules '(:forbid))) 'type-error))))

;;; ---- Nothing a peer sends signals ----

(deftest a-peers-pairing-never-signals-from-the-pump
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (wire:issue-pairing-code store "phone")
      (dolist (text '("{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":\"\"}"
                      "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":7}"
                      "{\"type\":\"hello\",\"versions\":[1],\"minor\":-1}"
                      "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"token\":\"\"}"
                      "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":\"K7QX-2M9D\",\"token\":7}"))
        (multiple-value-bind (connection peer) (dial endpoint)
          (say-text peer text)
          (ok (integerp (wire:wire-pump connection)) text)
          (ok (eq (getf (hear peer) :type) :refused))
          (ok (eq (hear peer) :eof))))
      (ok (null (ui:ui-views run))))))
