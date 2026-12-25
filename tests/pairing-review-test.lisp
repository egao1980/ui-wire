(in-package #:ui-wire/tests)

;;; What the independent security review of 0.3.0 found and the sealed tests did not check
;;; (the finding is named at each test).

;;; ---- F1: a program's rule and an end of 1.0 ----

(defun refusing-new-views (id)
  "A program's policy whose rule ID forbids a new view."
  (policy:parse-policy
   `(policy:defpolicy house ()
      (:forbid :id ,id :when (:view :new) :feedback "house rule"))))

(deftest-parametrize a-programs-rule-tells-an-end-of-1.0-no-reason-of-1.1
    ((id reason-1.0 reason-1.1) :ids ("pairing" "expired" "revoked" "a-reason-of-1.0" "no-reason")
     ("pairing" :token :pairing)
     ("expired" :token :expired)
     ("revoked" :token :revoked)
     ("ended" :ended :ended)
     ("full-house" :denied :denied))
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop")))
    (with-store-run (run endpoint store :attach-rules (refusing-new-views id))
      (flet ((refusal (reason)
               (list (list :type :refused :reason reason
                           :text (format nil "~(~A~): house rule" reason)))))
        (ok (equal (answers run endpoint :token token) (refusal reason-1.0)) "no minor")
        (ok (equal (answers run endpoint :token token :minor 0) (refusal reason-1.0)) "minor 0")
        (ok (equal (answers run endpoint :token token :minor 1) (refusal reason-1.1)) "minor 1")))))

;;; ---- F2: a served session that is silent ----

(deftest-parametrize a-silent-served-session-ends-with-its-credential
    ((minor how reason) :ids ("revoked" "expired" "revoked-1.0" "expired-1.0")
     (1 :revoke :revoked)
     (1 :expire :expired)
     (0 :revoke :closed)
     (0 :expire :closed))
  ;; Nothing is said by the peer and nothing is committed by the run after the attach.
  (multiple-value-bind (store advance) (clocked-store)
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop" :life 60)
      (let ((before (reader-threads)))
        (with-store-run (run endpoint store)
          (multiple-value-bind (connection peer) (dial endpoint)
            (flet ((state () (wire:wire-connection-state connection)))
              (wire:wire-serve connection)
              (say peer (list :type :hello :versions '(1) :minor minor :token token))
              (ok (wait-until (lambda () (eq (state) :attached)) :run run))
              (wait-until (constantly nil) :run run :seconds 1)
              (ok (eq (state) :attached) "a live credential's session goes on")
              (hear-all peer)
              (bt:make-thread (lambda ()
                                (ecase how
                                  (:revoke (wire:revoke-credential store credential))
                                  (:expire (funcall advance 60))))
                              :name "ui-wire test: another thread")
              (ok (wait-until (lambda () (eq (state) :closed)) :run run :seconds 5) "closed")
              (ok (equal (hear-all peer) (list (list :type :link :link :detached :reason reason))))
              (ok (eq (hear peer) :eof))
              (ok (wait-until (lambda () (null (ui:ui-views run))) :run run :seconds 5)
                  "the run gave the view up")
              (ok (wait-until (lambda () (null (set-difference (reader-threads) before)))
                              :run run :seconds 5)
                  "the reader is gone"))))))))

;;; ---- F4: a view that is away ----

(defun view-ids (run)
  (mapcar (lambda (view) (getf view :id)) (ui:ui-views run)))

(defun attach-and-drop (run endpoint &rest hello)
  "Attach a view with HELLO and drop its channel. Returns its id."
  (multiple-value-bind (connection peer) (apply #'attach run endpoint hello)
    (let ((view (wire:wire-connection-view connection)))
      (wire:channel-close peer)
      (turn run connection)
      view)))

(deftest-parametrize an-away-view-does-not-outlive-its-credential
    ((how) :ids ("revoked" "expired")
     (:revoke)
     (:expire))
  (multiple-value-bind (store advance) (clocked-store)
    (multiple-value-bind (token credential)
        (wire:issue-credential store "laptop" :principal "Ada" :life 60)
      (let ((phone (wire:issue-credential store "phone" :principal "Ada")))
        (with-store-run (run endpoint store)
          (flet ((die ()
                   (ecase how
                     (:revoke (wire:revoke-credential store credential))
                     (:expire (funcall advance 60)))))
            (let ((view (attach-and-drop run endpoint :token token :minor 1))
                  (kept (attach-and-drop run endpoint :token phone :minor 1)))
              (turn run)
              (ok (equal (sort (view-ids run) #'<) (list view kept))
                  "with a live credential a view stays away as long as the run lets it")
              (die)
              (testing "a hello that names it, with another live credential of its principal"
                (ok (equal (outcome (answers run endpoint :token phone :minor 1
                                                          :view view :run "run-1"))
                           :denied))
                (ok (equal (view-ids run) (list kept)) "it is given up, the other is not"))
              (testing "the other comes back"
                (ok (eql (getf (first (answers run endpoint :token phone :minor 1
                                                            :view kept :run "run-1"))
                               :view)
                         kept))))))))))

(deftest any-check-gives-an-away-view-with-a-dead-credential-up
  (flet ((check (act)
           ;; A view of the laptop is away, one of the phone is attached. The laptop's
           ;; credential dies, then ACT happens. Returns whose views are left.
           (let ((store (clocked-store)))
             (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
               (let ((phone (wire:issue-credential store "phone")))
                 (with-store-run (run endpoint store)
                   (attach-and-drop run endpoint :token token)
                   (let ((connection (attach run endpoint :token phone)))
                     (wire:revoke-credential store credential)
                     (funcall act run endpoint connection token)
                     (equal (view-ids run) (list (wire:wire-connection-view connection))))))))))
    (ok (check (lambda (run endpoint connection token)
                 (declare (ignore run endpoint token))
                 (wire:wire-pump connection)))
        "a pump of another connection")
    (ok (check (lambda (run endpoint connection token)
                 (declare (ignore connection))
                 (answers run endpoint :token token)))
        "the dead token itself, in a hello that names no view")
    (ok (check (lambda (run endpoint connection token)
                 (declare (ignore connection token))
                 (answers run endpoint :token "guess")))
        "any hello")))

(deftest a-frame-gives-the-away-views-of-a-dead-credential-up
  ;; Nothing is pumped after the revocation: the frame of one session finds the credential
  ;; dead, and the other view that attached with it is away.
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
      (with-store-run (run endpoint store)
        (attach-and-drop run endpoint :token token)
        (attach run endpoint :token token)
        (wire:revoke-credential store credential)
        (ui:ui-send '(:bump) run)
        (dotimes (i 3) (hl:ui-step run))
        (ok (null (ui:ui-views run)))))))

;;; ---- Q2: a return is for the credential that attached the view ----

(defparameter *anothers-table*
  '((((:version :common) (:minor 1) (:credential :accepted) (:run :live) (:view :anothers))
     :forbid "foreign-view")
    (((:version :common) (:minor 0) (:credential :accepted) (:run :live) (:view :anothers))
     :forbid "foreign-view")
    ;; whoever the hello is for
    (((:version :common) (:minor 1) (:credential :accepted) (:run :live) (:view :anothers)
      (:principal :same))
     :forbid "foreign-view")
    ;; and after what comes first at any view
    (((:version :common) (:minor 1) (:credential :revoked) (:run :live) (:view :anothers))
     :forbid "revoked")
    (((:version :common) (:minor 0) (:credential :refused) (:run :live) (:view :anothers))
     :forbid "token")
    (((:version :common) (:minor 1) (:credential :bad-code) (:run :live) (:view :anothers))
     :forbid "pairing")
    (((:version :common) (:minor 1) (:credential :accepted) (:run :ended) (:view :anothers))
     :forbid "ended"))
  "(facts effect rule-id) for a view that another credential attached.")

(deftest the-rules-bind-a-view-to-its-credential
  (let* ((attach (wire:wire-attach-policy))
         (form (policy:policy-to-lisp attach :function-name 'attach-by-code))
         (decide (compile nil (list* 'lambda (cddr form)))))
    (dolist (row *anothers-table*)
      (destructuring-bind (facts effect id) row
        (let ((decision (attach-decision attach facts)))
          (ok (equal decision
                     (list effect id (third (assoc id *attach-rules* :test #'equal))))
              (format nil "~S" facts)))
        (ok (equal (multiple-value-list (funcall decide facts)) (list effect id))
            "the generated function agrees")))))

(defparameter *foreign-refused*
  '(:type :refused :reason :denied :text "denied: the view is not one of this wire"))

(deftest a-view-returns-only-for-the-credential-that-attached-it
  (let* ((store (clocked-store))
         (laptop (wire:issue-credential store "laptop" :principal "Ada"))
         (phone (wire:issue-credential store "phone" :principal "Ada")))
    (with-store-run (run endpoint store)
      (flet ((return-to-1 (&rest hello)
               (apply #'answers run endpoint :minor 1 :view 1 :run "run-1" hello)))
        (multiple-value-bind (connection peer) (attach run endpoint :token laptop :minor 1)
          (testing "while its channel is open: the session there goes on"
            (ok (equal (return-to-1 :token phone) (list *foreign-refused*)))
            (turn run connection)
            (ok (eq (wire:wire-connection-state connection) :attached))
            (ok (null (hear-all peer))))
          (testing "nor with a hello that leaves RUN out"
            (ok (equal (answers run endpoint :minor 1 :view 1 :token phone)
                       (list *foreign-refused*))))
          (wire:channel-close peer)
          (turn run connection))
        (testing "while it is away"
          (ok (equal (return-to-1 :token phone) (list *foreign-refused*)))
          (ok (eq (ui:ui-view-link run 1) :away)))
        (testing "a pairing makes a credential of its own, which attached no view"
          (let ((code (wire:issue-pairing-code store "tablet" :principal "Ada")))
            (ok (equal (return-to-1 :pairing code) (list *foreign-refused*)))
            (ok (not (wire:pairing-code-live-p store)) "the code is spent all the same")
            (ok (= (length (wire:list-credentials store)) 2))))
        (testing "the credential that attached it"
          (ok (eql (getf (first (return-to-1 :token laptop)) :view) 1)))))))

(deftest a-view-attached-by-authenticate-returns-for-its-principal
  (let* ((store (clocked-store))
         (laptop (wire:issue-credential store "laptop" :principal "Ada"))
         (bo (wire:issue-credential store "bo" :principal "Bo")))
    (with-store-run (run endpoint store
                         :authenticate (lambda (hello)
                                         (and (member (getf hello :token) '("one" "two")
                                                      :test #'equal)
                                              "Ada")))
      (flet ((return-to (view token)
               (multiple-value-bind (connection peer messages)
                   (attach run endpoint :minor 1 :view view :run "run-1" :token token)
                 (wire:channel-close peer)
                 (turn run connection)
                 (first messages))))
        (let ((theirs (attach-and-drop run endpoint :token "one"))
              (ours (attach-and-drop run endpoint :token laptop)))
          (testing "no credential attached it: the rule of 0.2.0"
            (ok (eql (getf (return-to theirs "two") :view) theirs))
            (ok (eql (getf (return-to theirs laptop) :view) theirs))
            (ok (equal (return-to theirs bo)
                       '(:type :refused :reason :denied
                         :text "denied: the view belongs to another principal"))))
          (testing "a view of a credential is not the function's to give"
            (ok (equal (return-to ours "one") *foreign-refused*))
            (ok (eql (getf (return-to ours laptop) :view) ours))))))))

;;; ---- F5, Q4: death is final, whatever the clock says later ----

(deftest an-expired-credential-stays-expired-when-the-clock-goes-back
  (flet ((check (what observe)
           ;; OBSERVE is the one thing that looks at the store while the credential is dead.
           (testing what
             (multiple-value-bind (store advance) (clocked-store)
               (multiple-value-bind (token credential)
                   (wire:issue-credential store "laptop" :life 60)
                 (with-store-run (run endpoint store)
                   (funcall advance 60)
                   (funcall observe store run endpoint token credential)
                   (funcall advance -30)
                   (ok (eq (wire:credential-state credential) :expired))
                   (ok (eq (outcome (answers run endpoint :token token :minor 1)) :expired))
                   (ok (eq (outcome (answers run endpoint :token token)) :token))
                   (testing "and revoked still wins"
                     (wire:revoke-credential store credential)
                     (ok (eq (wire:credential-state credential) :revoked)))))))))
    (check "seen by credential-state"
           (lambda (store run endpoint token credential)
             (declare (ignore store run endpoint token))
             (wire:credential-state credential)))
    (check "seen by list-credentials"
           (lambda (store run endpoint token credential)
             (declare (ignore run endpoint token credential))
             (wire:list-credentials store)))
    (check "seen by a hello with its token"
           (lambda (store run endpoint token credential)
             (declare (ignore store credential))
             (answers run endpoint :token token)))
    (check "seen by a hello with another token"
           (lambda (store run endpoint token credential)
             (declare (ignore store token credential))
             (answers run endpoint :token "guess")))))

(deftest a-credential-nobody-saw-dead-is-alive
  ;; Death is latched when it is seen, not foretold.
  (multiple-value-bind (store advance) (clocked-store)
    (let ((credential (nth-value 1 (wire:issue-credential store "laptop" :life 60))))
      (funcall advance 59)
      (ok (eq (wire:credential-state credential) :live))
      (funcall advance -59)
      (ok (eq (wire:credential-state credential) :live)))))

(deftest a-dead-code-stays-dead-when-the-clock-goes-back
  (flet ((check (what observe)
           (testing what
             (multiple-value-bind (store advance) (clocked-store)
               (with-store-run (run endpoint store)
                 (let ((code (wire:issue-pairing-code store "phone")))
                   (funcall advance 120)
                   (funcall observe store run endpoint code)
                   (funcall advance -100)
                   (ok (not (wire:pairing-code-live-p store)))
                   (ok (equal (pair run endpoint code) (list *code-refused*)))
                   (ok (null (wire:list-credentials store)))
                   (testing "a new code lives"
                     (let ((new (wire:issue-pairing-code store "phone")))
                       (ok (wire:pairing-code-live-p store))
                       (ok (eq (outcome (pair run endpoint new)) :welcome))))))))))
    (check "seen by pairing-code-live-p"
           (lambda (store run endpoint code)
             (declare (ignore run endpoint code))
             (ok (not (wire:pairing-code-live-p store)))))
    (check "seen by a hello with the code"
           (lambda (store run endpoint code)
             (declare (ignore store))
             (ok (equal (pair run endpoint code) (list *code-refused*)))))
    (check "seen by a hello with another code"
           (lambda (store run endpoint code)
             (declare (ignore store))
             (ok (equal (pair run endpoint (another-code code)) (list *code-refused*)))))))

;;; ---- F6: a pairing whose welcome is not said ----

(defvar *run-is-silent* nil
  "True: the run attaches views and tells their transports nothing.")

(defmethod ui:transport-link :around ((transport ui:ui-transport) run view link)
  (declare (ignore run view link))
  (unless *run-is-silent* (call-next-method)))

(defmethod ui:transport-frame :around ((transport ui:ui-transport) run view kind ops commit)
  (declare (ignore run view kind ops commit))
  (unless *run-is-silent* (call-next-method)))

(deftest a-pairing-with-no-welcome-leaves-no-credential
  ;; A run that takes the view and does not link it, so that nobody is told the token.
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (let ((code (wire:issue-pairing-code store "phone")))
        (multiple-value-bind (connection peer) (dial endpoint)
          (say peer (list :type :hello :versions '(1) :minor 1 :pairing code))
          (let ((*run-is-silent* t)) (wire:wire-pump connection))
          (ok (null (hear-all peer)) "no welcome")
          (ok (null (wire:list-credentials store)) "no credential that nobody was told")
          (ok (not (wire:pairing-code-live-p store)) "the code is spent")
          (testing "when the run links the view after all, it gets no frame and is given up"
            (ui:ui-send '(:bump) run)
            (turn run connection)
            (let ((messages (hear-all peer)))
              (ok (notany (lambda (message) (getf message :credential)) messages))
              (ok (not (member :frame (types messages)))))
            (ok (null (ui:ui-views run)))))))))

;;; ---- F8: the smaller points ----

(defun types-returned-to (readings)
  "The types a view hears that returns to its restoration record with a credential which
expires right after the clock of its store was read READINGS times."
  (let* ((now 3000000000)
         (left nil)
         (store (wire:make-credential-store
                 :clock (lambda ()
                          (prog1 now
                            (when (and left (zerop (decf left))) (incf now 60))))))
         (token (wire:issue-credential store "laptop" :life 60)))
    (with-store-run (run endpoint store)
      (multiple-value-bind (connection peer) (attach run endpoint :token token :minor 1)
        (say peer '(:type :restoration :entries ((("w") :width 640))))
        (turn run connection)
        (wire:channel-close peer)
        (turn run connection))
      (setf left readings)
      (types (answers run endpoint :token token :minor 1 :view 1 :run "run-1" :commit 1)))))

(deftest a-restoration-record-is-not-for-a-credential-that-died-meanwhile
  (ok (equal (types-returned-to 1000) '(:welcome :frame :restoration)) "while it lives")
  ;; The reading after which the frame still goes out is the last one before the record.
  (let ((types (loop for readings from 1 to 50
                     for types = (types-returned-to readings)
                     when (member :frame types) return types)))
    (ok (equal types '(:welcome :frame :link)) "dead after the frame, before the record")))

(deftest a-null-minor-or-code-is-absent-as-any-optional-key
  ;; The rule of the message table: an optional key that is null reads as absent.
  (dolist (key '("view" "token" "commit" "minor" "pairing"))
    (ok (equal (wire:decode-message (format nil "{\"type\":\"hello\",\"versions\":[1],~S:null}" key))
               '(:type :hello :versions (1)))
        key))
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (wire:issue-pairing-code store "phone")
      (dotimes (i 6)
        (ok (equal (wire:decode-message
                    (answer-text run endpoint
                                 "{\"type\":\"hello\",\"versions\":[1],\"minor\":1,\"pairing\":null}"))
                   *token-refused*)))
      (ok (wire:pairing-code-live-p store) "it costs no try"))))

(deftest-parametrize a-malformed-hello-costs-no-try
    ((members) :ids ("code-number" "code-list" "code-false" "minor-text" "minor-negative"
                     "minor-fraction")
     ("\"minor\":1,\"pairing\":7")
     ("\"minor\":1,\"pairing\":[\"AAAA-AAAA\"]")
     ("\"minor\":1,\"pairing\":false")
     ("\"minor\":\"1\",\"pairing\":\"AAAA-AAAA\"")
     ("\"minor\":-1,\"pairing\":\"AAAA-AAAA\"")
     ("\"minor\":1.5,\"pairing\":\"AAAA-AAAA\""))
  (let ((store (clocked-store)))
    (with-store-run (run endpoint store)
      (wire:issue-pairing-code store "phone")
      (dotimes (i 6)
        (ok (eq (getf (wire:decode-message
                       (answer-text run endpoint
                                    (format nil "{\"type\":\"hello\",\"versions\":[1],~A}" members)))
                      :reason)
                :malformed)))
      (ok (wire:pairing-code-live-p store)))))

(deftest a-pairing-url-is-a-plain-web-address
  (flet ((refused-p (base)
           (and (eq (reason-of (lambda () (wire:pairing-url base "K7QX-2M9D"))) :url)
                (let ((report (report-of (lambda () (wire:pairing-url base "K7QX-2M9D")))))
                  (not (or (mentions-p "hunter2" report) (mentions-p "K7QX" report)))))))
    (testing "a user or a password"
      (dolist (base '("http://ada:hunter2@desk.example/" "https://ada@desk.example"
                      "https://desk.example\\@evil.example/" "http:///ada:hunter2@desk.example/"
                      "https://@desk.example?theme=dark"))
        (ok (refused-p base) base)))
    (testing "another scheme, or none"
      (dolist (base '("javascript:alert(1)//" "file:///shell/index.html" "ftp://desk.example/"
                      "ws://desk.example/" "httpx://desk.example/" "http:desk.example"
                      "desk.example/" "//desk.example/" "/shell/" ""))
        (ok (refused-p base) base)))
    (testing "no host, or what a browser drops or rewrites"
      (dolist (base (list "http://" "https:///shell/" " http://desk.example/"
                          (format nil "http://desk.example/~C" #\Newline)
                          (format nil "http://~C/ada@desk.example/" #\Tab)))
        (ok (refused-p base) (format nil "~S" base))))
    (testing "a fragment, an empty one too"
      (ok (refused-p "http://desk.example/#"))))
  (testing "what is a web address"
    (dolist (base '("http://127.0.0.1:8080" "HTTPS://Desk.example/" "http://[::1]:8080/shell/"
                    "https://desk.example/@ada/"))
      (ok (equal (wire:pairing-url base "K7QX-2M9D")
                 (concatenate 'string base "#pairing=K7QX-2M9D"))
          base))))

(deftest a-host-is-a-name-not-only-a-port
  (dolist (base '("http://:80/" "https://:443"))
    (ok (eq (reason-of (lambda () (wire:pairing-url base "K7QX-2M9D"))) :url) base)))

;;; ---- The review of the fixes ----

(defun pumped-as-it-dies (message readings)
  "A view says MESSAGE, and its credential expires while the message is pumped, right after the
clock of the store was read READINGS times. What the pump returned or signalled, and the types
the view hears."
  (let* ((now 3000000000)
         (left nil)
         (store (wire:make-credential-store
                 :clock (lambda ()
                          (prog1 now
                            (when (and left (zerop (decf left))) (incf now 60))))))
         (token (wire:issue-credential store "laptop" :life 60)))
    (with-store-run (run endpoint store)
      (multiple-value-bind (connection peer) (attach run endpoint :token token :minor 1)
        (hear-all peer)
        (say peer message)
        (setf left readings)
        (let ((pumped (handler-case (wire:wire-pump connection)
                        (error (condition) (type-of condition)))))
          (turn run connection)
          (values pumped (types (hear-all peer))))))))

(deftest a-message-is-not-handled-once-its-session-is-over
  (dolist (type '(:resync :bye :ping))
    (testing (string-downcase type)
      (loop for readings from 1 to 12
            do (multiple-value-bind (pumped types)
                   (pumped-as-it-dies (list :type type) readings)
                 (ok (integerp pumped) (format nil "~D readings: nothing signals" readings))
                 (ok (null (rest (member :link types)))
                     (format nil "~D readings: nothing after the link" readings)))))))

(deftest another-connections-pump-tells-each-end-its-own-reason
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
      (let ((phone (wire:issue-credential store "phone")))
        (with-store-run (run endpoint store)
          (multiple-value-bind (new new-peer) (attach run endpoint :token token :minor 1)
            (multiple-value-bind (old old-peer) (attach run endpoint :token token)
              (multiple-value-bind (other other-peer) (attach run endpoint :token phone :minor 1)
                (wire:revoke-credential store credential)
                (wire:wire-pump other)
                (ok (equal (view-ids run) (list (wire:wire-connection-view other)))
                    "the two views are given up, the phone's is not")
                (turn run new old other)
                (ok (equal (hear-all new-peer)
                           '((:type :link :link :detached :reason :revoked))))
                (ok (equal (hear-all old-peer)
                           '((:type :link :link :detached :reason :closed))))
                (ok (null (hear-all other-peer)))
                (ok (eq (wire:wire-connection-state other) :attached))))))))))
