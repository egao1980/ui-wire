(in-package #:ui-wire/tests)

;;; Wire 1.2 (ui-wire#4): classes in a frame, assets in the welcome, the source of an event.
;;; What an older end is sent and sends is older-ends-test.lisp.

(defparameter *logo* '("logo" . "https://assets.example/logo.png"))

(deftest every-script-of-1.2-passes
  (dolist (script (conf:conformance-scripts :minor 2))
    (let ((report (conf:run-conformance-script script)))
      (ok (null (conf:conformance-report-failures report))
          (format nil "~A of the ~A end" (pathname-name script)
                  (first (last (pathname-directory script))))))))

(deftest the-scripts-of-1.2-are-apart
  (ok (= (length (conf:conformance-scripts :minor 2)) 12))
  (ok (null (intersection (conf:conformance-scripts) (conf:conformance-scripts :minor 2)
                          :test #'equal))
      "an end of 1.0 or 1.1 does not meet them by asking as before"))

;;; ---- Older ends ----

(defun drop-with-source (view key-path event drag &rest place)
  "A drop of the desk's as WIRE-VIEW-DROP makes it."
  (declare (ignore event))
  (apply #'wire:wire-view-drop view (list "w" "panel" (second drag)) key-path drag place))

(deftest an-older-end-meets-nothing-of-1.2
  (ok (equal (older-ends-text :endpoint-options (list :assets (list *logo*))
                              :drop #'drop-with-source)
             (file-text (older-ends-pathname)))
      "assets that are declared and a source that is known change no text"))

(deftest a-view-of-1.2-on-an-older-run
  (multiple-value-bind (view peer) (view-with-peer :minor 2 :capabilities '(:catalog ()))
    (ok (equal (getf (hear peer) :minor) 2))
    (tell view peer (welcome-message :assets '(("logo" "https://a.example/l.png"))))
    (ok (equal (wire:wire-view-version view) '(1 1)))
    (ok (null (wire:wire-view-assets view)))
    (ok (null (wire:wire-view-asset-url view "logo")))))

(deftest what-is-no-minor
  (ok (signals (setf *sink* (wire:make-wire-view :minor 4)) 'type-error)))

;;; ---- Pairing and credentials on a channel of 1.2 ----

(deftest a-hello-of-1.2-with-a-code-names-nothing-else
  (multiple-value-bind (view peer) (view-with-peer :minor 2 :pairing *typed-code* :id "v"
                                                   :token *made-up-credential*)
    (declare (ignore view))
    (let ((hello (hear peer)))
      (ok (equal (list (getf hello :minor) (getf hello :pairing)) (list 2 *typed-code*)))
      (dolist (key '(:token :view :run :commit))
        (ng (has-key-p hello key) (wire:wire-name key))))))

(deftest a-dead-credential-is-told-to-an-end-of-1.2
  (multiple-value-bind (store advance) (clocked-store)
    (let ((token (wire:issue-credential store "laptop" :life 60)))
      (with-store-run (run endpoint store)
        (funcall advance 60)
        (ok (eq (getf (first (answers run endpoint :token token :minor 2)) :reason) :expired)))))
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop")))
    (with-store-run (run endpoint store)
      (dolist (credential (wire:list-credentials store))
        (wire:revoke-credential store credential))
      (ok (eq (getf (first (answers run endpoint :token token :minor 2)) :reason) :revoked)))))

;;; ---- Assets ----

(defun endpoint-with (assets)
  (with-run (run endpoint)
    (wire:make-wire-endpoint run :assets assets)))

(deftest a-url-no-view-may-be-told
  (dolist (url '("file:///srv/app/logo.png" "/srv/app/logo.png" "C:\\app\\logo.png" "logo.png"
                 "javascript:alert(1)" "data:image/png;base64,AAAA" "https:///logo.png"
                 "https://ada:s3cret@assets.example/logo.png"
                 "https://assets.example/logo.png?key=s3cret"
                 "https://assets.example/logo.png#s3cret"
                 "https://assets.example/a/../../logo.png" "https://assets.example/a/.."
                 "https://assets.example/%2e%2E/logo.png" "https://assets.example/.%2e/logo.png"
                 "https://assets.example/a%5C..%5Clogo.png" "https://assets.example\\logo.png"
                 "https://assets.example/lo go.png" "" nil 42))
    (let ((condition (handler-case (progn (endpoint-with (list (cons "logo" url))) nil)
                       (wire:wire-asset-error (condition) condition))))
      (ok (and condition
               (eq (wire:wire-error-reason condition) :url)
               (equal (wire:wire-error-asset condition) "logo")
               (not (and (stringp url) (search "://" url)
                         (search url (princ-to-string condition)))))
          (format nil "~S is refused and not repeated" url)))))

;;; 0.15.0 (#41): what serves a page writes the origins of the assets into its policy header,
;;; where a semicolon ends a directive.

(defun refused-url-p (url)
  (handler-case (progn (endpoint-with (list (cons "logo" url))) nil)
    (wire:wire-asset-error (condition)
      (and (eq (wire:wire-error-reason condition) :url)
           (not (search url (princ-to-string condition)))))))

(deftest an-asset-has-a-host-that-is-one
  (loop for (what . char) in (list '("a semicolon" . #\;) '("a comma" . #\,) '("a space" . #\Space)
                                   '("a quote" . #\") '("an apostrophe" . #\') '("a star" . #\*)
                                   '("a line feed" . #\Newline) '("a return" . #\Return)
                                   '("a tab" . #\Tab) (cons "a null" (code-char 0))
                                   (cons "a delete" (code-char 127)) (cons "a next line" (code-char 133))
                                   (cons "a line separator" (code-char #x2028))
                                   (cons "a no-break space" (code-char 160))
                                   (cons "a fullwidth semicolon" (code-char #xFF1B))
                                   (cons "a Greek question mark" (code-char #x37E))
                                   '("a less-than" . #\<) '("a percent" . #\%) '("a bar" . #\|)
                                   '("a brace" . #\{) '("an equals sign" . #\=) '("a dollar" . #\$))
        do (dolist (form '("https://assets.example~A/logo.png" "https://~Aassets.example/logo.png"
                           "https://assets~A script-src.example/logo.png"
                           "https://assets.example:8443~A/logo.png" "https://assets.example~A:8443/logo.png"
                           "https://[::1~A]/logo.png" "https://[::1]~A/logo.png"
                           "https://bücher~A.example/logo.png"))
             (ok (refused-url-p (format nil form char)) (format nil "~A in ~S" what form))))
  (dolist (url '("https://assets%3b.example/logo.png" "https://assets.example:port/logo.png"
                 "https://assets.example:80:81/logo.png" "https://assets.example:-1/logo.png"
                 "https://assets.example:65536/logo.png"
                 "https://[::1/logo.png" "https://::1/logo.png" "https://[::1::2]/logo.png"
                 "https://[assets.example]/logo.png" "https://[]/logo.png" "https://./logo.png"
                 "https://assets..example/logo.png" "https://.example/logo.png"))
    (ok (refused-url-p url) url)))

(deftest-parametrize a-valid-host-is-told-as-it-was
    ((url) :ids ("a name" "capitals" "a port" "an empty port" "no path" "one label" "an underscore"
                 "a hyphen" "two hyphens" "digits" "a trailing dot" "a trailing dot and a port"
                 "IPv4" "IPv4 and a port" "IPv6" "IPv6 and a port" "IPv6 around IPv4"
                 "German" "Chinese" "Arabic" "an ideographic dot" "Punycode" "an odd path")
     ("https://assets.example/logo.png") ("HTTPS://Assets.Example/Logo.png")
     ("https://assets.example:8443/logo.png") ("https://assets.example:/logo.png")
     ("https://assets.example") ("http://localhost/logo.png") ("http://my_assets/logo.png")
     ("https://my-assets.example/logo.png") ("https://r3---sn.assets.example/logo.png")
     ("https://1.assets.2example/logo.png") ("https://assets.example./logo.png")
     ("https://assets.example.:8443/logo.png")
     ("http://192.0.2.7/logo.png") ("http://192.0.2.7:8080/logo.png")
     ("http://[2001:db8::7]/logo.png") ("http://[::1]:8080/logo.png")
     ("http://[::ffff:192.0.2.7]/logo.png")
     ("https://bücher.example/logo.png") ("https://中央大学.tw/logo.png")
     ("https://مثال.example:8443/logo.png") ("https://中央。tw/logo.png")
     ("https://xn--bcher-kva.example/logo.png") ("https://assets.example/a;b,c/'d'/\"e\"/*.png"))
  (let ((assets (list (cons "logo" url))))
    (ok (equal (wire:wire-endpoint-assets (endpoint-with assets)) assets))))

(deftest an-asset-has-a-name
  (dolist (name '("" nil :logo))
    (ok (eq (handler-case (progn (endpoint-with (list (cons name (cdr *logo*)))) nil)
              (wire:wire-asset-error (condition) (wire:wire-error-reason condition)))
            :name))))

(defun told-assets (assets restart &rest arguments)
  "What a view of 1.2 is told of ASSETS, when each WIRE-ASSET-ERROR is met by RESTART."
  (with-run (run endpoint)
    (let ((endpoint (handler-bind ((wire:wire-asset-error
                                     (lambda (condition)
                                       (declare (ignore condition))
                                       (apply #'invoke-restart restart arguments))))
                      (wire:make-wire-endpoint run :assets assets))))
      (getf (first (nth-value 2 (attach run endpoint :minor 2))) :assets))))

(deftest the-restarts-of-an-asset
  (let ((assets (list (cons "bad" "/srv/logo.png") *logo*)))
    (ok (equal (told-assets assets 'continue) '(("logo" "https://assets.example/logo.png"))))
    (ok (equal (told-assets assets 'use-value "http://localhost:8080/bad.png")
               '(("bad" "http://localhost:8080/bad.png")
                 ("logo" "https://assets.example/logo.png"))))))

(deftest an-endpoint-says-what-assets-it-declares
  (ok (equal (wire:wire-endpoint-assets (endpoint-with (list *logo*))) (list *logo*)))
  (ok (null (wire:wire-endpoint-assets (endpoint-with '()))))
  (testing "after the restarts"
    (flet ((declared (restart &rest arguments)
             (wire:wire-endpoint-assets
              (handler-bind ((wire:wire-asset-error
                               (lambda (condition)
                                 (declare (ignore condition))
                                 (apply #'invoke-restart restart arguments))))
                (endpoint-with (list (cons "bad" "/srv/logo.png") *logo*))))))
      (ok (equal (declared 'continue) (list *logo*)))
      (ok (equal (declared 'use-value "http://localhost:8080/bad.png")
                 (list (cons "bad" "http://localhost:8080/bad.png") *logo*))))))

(deftest a-view-looks-an-asset-up
  (multiple-value-bind (view peer) (view-with-peer :minor 2)
    (hear peer)
    (tell view peer '(:type :welcome :version (1 2) :run "run-1" :view 1 :class :full :commit 1
                      :assets (("logo" "https://assets.example/logo.png")
                               ("etc" "file:///etc/passwd"))))
    (ok (equal (wire:wire-view-asset-url view "logo") "https://assets.example/logo.png"))
    (ok (equal (wire:wire-view-assets view) (list *logo*)))
    (dolist (name '("etc" "../logo" "LOGO" "https://assets.example/logo.png" "" nil))
      (ok (null (wire:wire-view-asset-url view name)) (format nil "~S is not declared" name)))
    (ok (null (hear-all peer)) "nothing is asked of the run")))

;;; ---- Classes ----

(defmacro with-desk ((run) &body body)
  `(let ((,run (hl:make-headless-ui (make-instance 'desk) :name "desk")))
     (unwind-protect (progn ,@body)
       (ui:ui-stop ,run))))

(deftest the-ancestors-of-a-class
  (with-desk (run)
    (let ((endpoint (wire:make-wire-endpoint run)))
      (flet ((classes (&rest hello)
               (getf (first (of-type :frame (nth-value 2 (apply #'attach run endpoint hello))))
                     :classes)))
        (ok (equal (classes :minor 2 :capabilities
                            '(:catalog ("ui-protocol:window" "ui-protocol:text"
                                        "ui-protocol:text-input" "ui-protocol:image")))
                   '(("ui-wire/tests:panel" ("ui-protocol:stack"))))
            "a class of the program's own, and the class it is a kind of")
        (ok (null (classes :minor 2)) "no catalog")
        (ok (null (classes :minor 1 :capabilities '(:catalog ()))))
        (ok (null (classes :minor 2 :capabilities '(:catalog 7))))
        (ok (null (classes :minor 2 :capabilities '(:catalog (7 "ui-protocol:text"))))
            "a catalog that is no list of strings says nothing")))))

;;; ---- The source of an event ----

(defun drop-a (run connection peer id source)
  "The view of PEER says it dropped a of the desk after b, with SOURCE. Returns the status and
the reason of the result."
  (say peer (list :type :events
                  :events (list (list :id id :handle 4 :event :drop :source source
                                      :payload '((:item "a") :after "b")))))
  (turn run connection)
  (let ((result (first (getf (first (of-type :results (hear-all peer))) :results))))
    (list (getf result :status) (getf result :reason))))

(deftest a-source-is-a-node-the-view-was-sent
  (flet ((dropped (source &rest hello)
           (with-desk (run)
             (multiple-value-bind (connection peer)
                 (apply #'attach run (wire:make-wire-endpoint run) hello)
               (append (drop-a run connection peer 1 source)
                       (mapcar #'second
                               (fourth (find-node (hl:ui-snapshot run) '("w" "panel")))))))))
    (ok (equal (dropped 5 :minor 2) '(:applied nil "b" "a")))
    (ok (equal (dropped 99 :minor 2) '(:refused :gone "a" "b")) "a node of nobody")
    (ok (equal (dropped 0 :minor 2) '(:refused :gone "a" "b")))
    (ok (equal (dropped 2 :minor 2 :root '("w" "panel")) '(:refused :gone "a" "b"))
        "a node of the run that this view does not show")
    (ok (equal (dropped 4 :minor 2) '(:refused :drop "a" "b"))
        "the rules of the run judge the source: a node is not dropped on itself")
    (ok (equal (dropped 99 :minor 1) '(:applied nil "b" "a")) "1.1 knows no source")))

(deftest a-source-that-was-taken-away
  (with-desk (run)
    (multiple-value-bind (connection peer) (attach run (wire:make-wire-endpoint run) :minor 2)
      (ok (equal (drop-a run connection peer 1 6) '(:applied nil)))
      (send-program run '(:only-a) connection)
      (hear-all peer)
      (ok (equal (drop-a run connection peer 2 6) '(:refused :gone)) "it is no longer there")
      (ok (equal (drop-a run connection peer 1 6) '(:applied nil)) "a retry has the first result")
      (dolist (source '(5 nil))
        (ok (equal (drop-a run connection peer 2 source) '(:refused :gone))
            "whatever it says now"))
      (ok (equal (drop-a run connection peer 9 5) '(:applied nil)))
      (ok (equal (drop-a run connection peer 4 99) '(:refused :gone))
          "an id below one that was judged is judged too"))))

(deftest a-drop-of-a-lisp-view
  (multiple-value-bind (view peer) (connected-view :minor 2)
    (hear-all peer)
    (ok (signals (wire:wire-view-drop view '("w" "nobody") '("w") '(:item 1)) 'wire:wire-error)
        "a source that is not in the tree")
    (ok (null (hear-all peer)))))
