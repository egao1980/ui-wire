(in-package #:ui-wire/tests)

;;; Wire 1.1 at the view end (ui-wire#14): a WIRE-VIEW that pairs. The rules are those of
;;; the Dart end (cl-stack ui.md, "UFL pairing contract"). The codes and the credentials
;;; here are made up or belong to a store that dies with its test.

(defparameter *typed-code* "k7qx 2m9d")
(defparameter *made-up-credential* "0f0f-a-made-up-credential")

(defun new-peer (view)
  "VIEW on a new channel. Returns the peer's end; the hello is unread on it."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (wire:wire-view-connect view ours)
    theirs))

(defun welcome-message (&rest members)
  (append '(:type :welcome :version (1 1) :run "run-1" :view 7 :class :full :commit 1) members))

(defun has-key-p (message key)
  (and (get-properties message (list key)) t))

(defun shown (object)
  "OBJECT as every printer of the image shows it."
  (with-output-to-string (stream)
    (let ((*print-circle* t) (*print-readably* nil))
      (format stream "~A ~S" object object)
      (describe object stream))))

(defun tells-p (secret text)
  (and (search secret text :test #'char-equal) t))

;;; ---- The hello ----

(deftest a-view-that-does-not-say-its-minor-is-of-1.0
  (multiple-value-bind (view peer) (view-with-peer :token "t")
    (declare (ignore view))
    (ok (equal (hear peer) '(:type :hello :versions (1) :class :full :token "t")))))

(deftest a-hello-says-its-minor
  (multiple-value-bind (view peer) (view-with-peer :token "t" :minor 1)
    (declare (ignore view))
    (ok (equal (hear peer) '(:type :hello :versions (1) :class :full :token "t" :minor 1)))))

(deftest a-hello-with-a-code-names-nothing-else
  (multiple-value-bind (view peer)
      (view-with-peer :id 7 :token "old" :class :compact :pairing *typed-code*)
    (declare (ignore view))
    (ok (equal (hear peer)
               (list :type :hello :versions '(1) :class :compact :minor 1 :pairing *typed-code*))
        "no token, view, run or commit; the code as it was typed")))

;;; ---- The credential ----

(deftest the-credential-of-the-welcome-is-the-token-of-the-return
  (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
    (hear-all peer)
    (ok (null (wire:wire-view-token view)))
    (say peer (welcome-message :credential *made-up-credential* :expires 60))
    (wire:wire-view-pump view)
    (ok (eq (wire:wire-view-link view) :connected))
    (ok (equal (wire:wire-view-version view) '(1 1)))
    (ok (equal (wire:wire-view-token view) *made-up-credential*))
    (ok (eql (wire:wire-view-credential-life view) 60))
    (wire:channel-close peer)
    (wire:wire-view-pump view)
    (let ((hello (hear (new-peer view))))
      (ok (equal hello (list :type :hello :versions '(1) :view 7 :class :full :run "run-1"
                             :token *made-up-credential* :minor 1))))))

(deftest a-credential-nobody-asked-for-is-ignored
  (testing "a view with a token of its own keeps it"
    (multiple-value-bind (view peer) (view-with-peer :token "mine" :minor 1)
      (hear-all peer)
      (say peer (welcome-message :credential *made-up-credential* :expires 60))
      (wire:wire-view-pump view)
      (ok (eq (wire:wire-view-link view) :connected))
      (ok (equal (wire:wire-view-token view) "mine"))
      (ok (null (wire:wire-view-credential-life view)))))
  (testing "a view with none gets none"
    (multiple-value-bind (view peer) (view-with-peer :minor 1)
      (hear-all peer)
      (say peer (welcome-message :credential *made-up-credential*))
      (wire:wire-view-pump view)
      (ok (null (wire:wire-view-token view)))))
  (testing "nor does the welcome of a return change the one it has"
    (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
      (say peer (welcome-message :credential *made-up-credential* :expires 60))
      (wire:wire-view-pump view)
      (wire:channel-close peer)
      (wire:wire-view-pump view)
      (let ((peer (new-peer view)))
        (say peer (welcome-message :credential "another" :expires 5))
        (wire:wire-view-pump view)
        (ok (equal (wire:wire-view-token view) *made-up-credential*))
        (ok (eql (wire:wire-view-credential-life view) 60)))))
  (testing "nor a second welcome on the channel of the pairing"
    (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
      (say peer (welcome-message :credential *made-up-credential*))
      (say peer (welcome-message :credential "another"))
      (wire:wire-view-pump view)
      (ok (equal (wire:wire-view-token view) *made-up-credential*)))))

(deftest a-run-that-gives-no-credential
  (multiple-value-bind (view peer) (view-with-peer :token "old" :pairing *typed-code*)
    (say peer '(:type :welcome :version (1 0) :run "run-1" :view 7 :class :full :commit 1))
    (wire:wire-view-pump view)
    (ok (eq (wire:wire-view-link view) :connected))
    (ok (null (wire:wire-view-token view)) "it did not pair, and the code took the token's place")))

;;; ---- The code is said once ----

(deftest a-code-is-not-said-on-a-second-channel
  (testing "the channel broke before the answer"
    (multiple-value-bind (view peer) (view-with-peer :token "old" :pairing *typed-code*)
      (wire:channel-close peer)
      (wire:wire-view-pump view)
      (ok (eq (wire:wire-view-link view) :away))
      (let ((hello (hear (new-peer view))))
        (ok (not (has-key-p hello :pairing)))
        (ok (not (has-key-p hello :token))))))
  (testing "connected again while the first hello waits for its answer"
    (let ((view (wire:make-wire-view :pairing *typed-code*)))
      (new-peer view)
      (ok (not (has-key-p (hear (new-peer view)) :pairing)))))
  (testing "the version was refused and the channel closed"
    (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
      (say peer '(:type :refused :reason :version :versions (2)))
      (wire:channel-close peer)
      (handler-bind ((wire:wire-refused (lambda (condition) (use-value '(2) condition))))
        (wire:wire-view-pump view))
      (ok (eq (wire:wire-view-link view) :away))
      (ok (not (has-key-p (hear (new-peer view)) :pairing))))))

(deftest a-code-is-said-again-on-its-channel-after-a-version-only
  (flet ((second-hello (reason)
           (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
             (hear-all peer)
             (say peer (list :type :refused :reason reason))
             (handler-bind ((wire:wire-refused (lambda (condition) (use-value '(2) condition))))
               (wire:wire-view-pump view))
             (hear peer))))
    (ok (equal (getf (second-hello :version) :pairing) *typed-code*)
        "the run judged nothing: the code is not spent")
    (dolist (reason '(:pairing :denied :token :ended :expired))
      (ok (not (has-key-p (second-hello reason) :pairing)) (wire:wire-name reason)))))

;;; ---- The end of a credential ----

(deftest a-refused-pairing-detaches
  (multiple-value-bind (view peer) (view-with-peer :pairing *typed-code*)
    (hear-all peer)
    (say peer '(:type :refused :reason :pairing :text "pairing: the code is not accepted"))
    (let ((condition (handler-case (wire:wire-view-pump view)
                       (wire:wire-refused (condition) condition))))
      (ok (eq (wire:wire-error-reason condition) :pairing))
      (ok (eq (wire:wire-view-link view) :detached))
      (ok (null (wire:wire-view-token view)))
      (ok (null (hear peer)) "nothing more is said"))))

(deftest-parametrize a-dead-credential-ends-the-view
    ((reason) :ids ("expired" "revoked") (:expired) (:revoked))
  (testing "at the hello"
    (multiple-value-bind (view peer) (view-with-peer :token "t" :minor 1)
      (hear-all peer)
      (say peer (list :type :refused :reason reason))
      (ok (eq reason (handler-case (wire:wire-view-pump view)
                       (wire:wire-refused (condition) (wire:wire-error-reason condition)))))
      (ok (eq (wire:wire-view-link view) :detached))))
  (testing "in a session"
    (multiple-value-bind (view peer) (connected-view :token "t" :minor 1)
      (hear-all peer)
      (ok (null (wire:wire-view-detach-reason view)))
      (ok (null (tell view peer (list :type :link :link :detached :reason reason))))
      (ok (eq (wire:wire-view-link view) :detached))
      (ok (eq (wire:wire-view-detach-reason view) reason))
      (ok (wire:wire-view-tree view) "the tree stays"))))

;;; ---- No secret is told ----

(deftest no-secret-is-printed
  (let ((view (wire:make-wire-view :pairing *typed-code*)))
    (ng (tells-p *typed-code* (shown view)))
    (let ((peer (new-peer view)))
      (ng (tells-p *typed-code* (shown view)))
      (say peer (welcome-message :credential *made-up-credential* :expires 60))
      (wire:wire-view-pump view)
      (ng (tells-p *made-up-credential* (shown view)))))
  (ng (tells-p "a-token-of-mine" (shown (wire:make-wire-view :token "a-token-of-mine")))))

(deftest a-refusal-that-repeats-a-secret-loses-its-text
  (flet ((refused (text &rest options)
           (multiple-value-bind (view peer) (apply #'view-with-peer options)
             (say peer (list :type :refused :reason :denied :text text))
             (let ((condition (handler-case (wire:wire-view-pump view)
                                (wire:wire-refused (condition) condition))))
               (list (princ-to-string condition) (getf (wire:wire-view-refusal view) :text))))))
    (ok (equal (refused "bad code k7qx 2m9d" :pairing *typed-code*) '("ui-wire: denied" nil)))
    (ok (equal (refused "bad code K7QX-2M9D" :pairing *typed-code*) '("ui-wire: denied" nil))
        "in whatever spelling")
    (ok (equal (refused "no s3cret-token here" :token "s3cret-token") '("ui-wire: denied" nil)))
    (ok (equal (refused "denied: not today" :token "s3cret-token")
               '("ui-wire: denied: denied: not today" "denied: not today")))))

(deftest what-is-no-code-and-no-token
  (dolist (options '((:pairing ("k7qx" "2m9d")) (:token ("k7qx" "2m9d")) (:pairing 7)))
    (let ((condition (handler-case (apply #'wire:make-wire-view options)
                       (wire:wire-credential-error (condition) condition))))
      (ok (typep condition 'wire:wire-credential-error))
      (ng (tells-p "k7qx" (princ-to-string condition)))))
  (ok (typep (handler-bind ((wire:wire-credential-error
                              (lambda (condition) (use-value *typed-code* condition))))
               (wire:make-wire-view :pairing 7))
             'wire:wire-view)))

;;; ---- Both ends ----

(deftest a-lisp-view-pairs-with-a-run
  (let ((store (wire:make-credential-store)))
    (with-store-run (run endpoint store)
      (let ((view (wire:make-wire-view :pairing (wire:issue-pairing-code
                                                 store "phone" :principal '(:person "Ada"))
                                       :reports '((:change . :value)))))
        (join run endpoint view)
        (ok (eq (wire:wire-view-link view) :connected))
        (ok (= (length (wire:wire-view-token view)) 64))
        (ok (integerp (wire:wire-view-credential-life view)))
        (ok (not (wire:pairing-code-live-p store)))
        (ok (= (length (wire:list-credentials store)) 1))
        (let ((id (wire:wire-view-id view)))
          (multiple-value-bind (connection end) (join run endpoint view)
            (ok (eql (wire:wire-view-id view) id) "the same view returns with its credential")
            (wire:wire-view-fire view '("w" "name") :change "Ada")
            (settle run connection view)
            (ok (equal (brief (wire:wire-view-results view)) '((1 :applied nil))))
            (wire:revoke-credential store (first (wire:list-credentials store)))
            (settle run connection view)
            (ok (eq (wire:wire-view-link view) :detached))
            (ok (eq (wire:wire-view-detach-reason view) :revoked))
            (ok (not (wire:channel-open-p end)))))))))

(deftest a-lisp-view-with-a-wrong-code
  (let ((store (wire:make-credential-store)))
    (with-store-run (run endpoint store)
      (let ((code (wire:issue-pairing-code store "phone"))
            (view (wire:make-wire-view :pairing "0000-0000")))
        (declare (ignorable code))
        (ok (eq :pairing (handler-case (progn (join run endpoint view) nil)
                           (wire:wire-refused (condition) (wire:wire-error-reason condition)))))
        (ok (null (wire:wire-view-token view)))
        (ok (null (wire:list-credentials store)))
        (ok (wire:pairing-code-live-p store) "one try is spent, not the code")))))
