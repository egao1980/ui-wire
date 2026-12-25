(in-package #:ui-wire/tests)

;;; Credentials and pairing codes: the store (ui-wire 0.3.0; cl-stack
;;; docs/capabilities/ui.md, "ui-wire pairing and credentials contract"). What an
;;; endpoint does with them is in pairing-test.

;;; ---- Helpers of the three 0.3.0 files ----

(defparameter *code-alphabet* "0123456789ABCDEFGHJKMNPQRSTVWXYZ"
  "Crockford's base 32: no I, L, O or U.")

(defparameter *credential-life* 2592000 "Thirty days, in seconds: the default life.")

(defun clocked-store (&rest options)
  "A credential store on a clock the test moves. Returns the store, a function of the
seconds to move the clock by, and a function that tells the time."
  (let ((now 3000000000))
    (values (apply #'wire:make-credential-store :clock (lambda () now) options)
            (lambda (seconds) (incf now seconds))
            (lambda () now))))

(defun octets (n byte)
  (make-array n :element-type '(unsigned-byte 8) :initial-element byte))

(defun all-of (byte)
  "A random source that is not one: N octets, each BYTE."
  (lambda (n) (octets n byte)))

(defun counting-source ()
  "A random source whose octets count up from 0 across calls: 0 1 2 ..."
  (let ((next 0))
    (lambda (n)
      (let ((octets (octets n 0)))
        (dotimes (i n octets)
          (setf (aref octets i) (mod next 256))
          (incf next))))))

(defun hex-token-p (token)
  "True when TOKEN is the text of 32 octets: 64 characters of lower-case hex."
  (and (stringp token) (= (length token) 64)
       (every (lambda (c) (find c "0123456789abcdef")) token)))

(defun code-shaped-p (code)
  "True when CODE is XXXX-XXXX in the code alphabet."
  (and (stringp code) (= (length code) 9) (char= (char code 4) #\-)
       (every (lambda (c) (find c *code-alphabet*)) (remove #\- code))
       (= (count #\- code) 1)))

(defun bare (code)
  "CODE without its hyphen."
  (remove #\- code))

(defun another-code (code)
  "A code of the right shape that differs from CODE in its last character."
  (let ((other (copy-seq code))
        (last (1- (length code))))
    (setf (char other last) (if (char= (char code last) #\2) #\3 #\2))
    other))

(defun mentions-p (secret text)
  "True when TEXT has SECRET in it, in any case."
  (and (search secret text :test #'char-equal) t))

(defun described (object)
  (with-output-to-string (stream) (describe object stream)))

(defun reason-of (thunk)
  "The reason of the WIRE-CREDENTIAL-ERROR that THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (wire:wire-credential-error (condition) (wire:wire-error-reason condition))))

(defun report-of (thunk)
  "The report of the WIRE-CREDENTIAL-ERROR that THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (wire:wire-credential-error (condition) (princ-to-string condition))))

;; The stack's own seams for a test: a secrets backend and a crypto backend that note
;; what they are asked.

(defclass noting-secrets (secrets:secrets-backend)
  ((asked :initform '() :accessor asked :documentation "The N of each call, newest first.")))

(defmethod secrets:backend-random-bytes ((backend noting-secrets) n)
  (push n (asked backend))
  (octets n 7))

(defclass noting-crypto (crypto:crypto-backend)
  ((digested :initform '() :accessor digested
             :documentation "(algorithm octets) of each digest, newest first.")))

(defmethod crypto:backend-digest ((backend noting-crypto) algorithm data &key (start 0) end)
  (push (list algorithm (subseq data start end)) (digested backend))
  (let ((crypto:*crypto-backend* nil))
    (crypto:digest data :algorithm algorithm :backend nil :start start :end end)))

;;; ---- Issue, list, revoke ----

(deftest a-store-issues-a-credential-and-tells-its-token-once
  (multiple-value-bind (store advance now) (clocked-store)
    (declare (ignore advance))
    (ok (typep store 'wire:credential-store))
    (ok (null (wire:list-credentials store)))
    (multiple-value-bind (token credential)
        (wire:issue-credential store "laptop" :principal '(:person "Ada"))
      (ok (hex-token-p token) "the token is 32 random octets as lower-case hex")
      (ok (typep credential 'wire:credential))
      (ok (eql (wire:credential-id credential) 1) "ids count from 1 in the order of issue")
      (ok (equal (wire:credential-name credential) "laptop"))
      (ok (equal (wire:credential-principal credential) '(:person "Ada")))
      (ok (eql (wire:credential-issued credential) (funcall now)))
      (ok (eql (wire:credential-expires credential) (+ (funcall now) *credential-life*))
          "thirty days unless the issuer says otherwise")
      (ok (not (wire:credential-revoked-p credential)))
      (ok (eq (wire:credential-state credential) :live))
      (multiple-value-bind (second-token second) (wire:issue-credential store "phone")
        (ok (hex-token-p second-token))
        (ok (string/= token second-token))
        (ok (eql (wire:credential-id second) 2))
        (ok (null (wire:credential-principal second)) "no principal: the run's default")
        (ok (equal (wire:list-credentials store) (list credential second))
            "the list is in the order of issue")
        (ok (not (eq (wire:list-credentials store) (wire:list-credentials store)))
            "each call returns a fresh list")))))

(deftest a-name-alone-is-a-person
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop" :principal "Ada")
      (declare (ignore token))
      (ok (equal (wire:credential-principal credential) '(:person "Ada"))))))

(deftest the-issuer-decides-the-life
  (multiple-value-bind (store advance now) (clocked-store)
    (flet ((issued (&rest options)
             (nth-value 1 (apply #'wire:issue-credential store "x" options))))
      (let ((short (issued :life 60))
            (endless (issued :life nil)))
        (ok (eql (wire:credential-expires short) (+ (funcall now) 60)))
        (ok (null (wire:credential-expires endless)) "no end only when the issuer says so")
        (funcall advance 59)
        (ok (eq (wire:credential-state short) :live))
        (funcall advance 1)
        (ok (eq (wire:credential-state short) :expired) "dead at the second it expires")
        (funcall advance (* 100 *credential-life*))
        (ok (eq (wire:credential-state endless) :live))))
    (testing "a life that is none"
      (dolist (life '(0 -1 1.5 "60" :forever))
        (ok (signals (setf *sink* (wire:issue-credential store "x" :life life)) 'type-error)
            (format nil "~S" life))))
    (testing "a name that is none"
      (dolist (name '(nil :laptop 7))
        (ok (signals (setf *sink* (wire:issue-credential store name)) 'type-error)
            (format nil "~S" name))))))

(deftest revoke
  (multiple-value-bind (store advance) (clocked-store)
    (let ((one (nth-value 1 (wire:issue-credential store "one")))
          (two (nth-value 1 (wire:issue-credential store "two")))
          (three (nth-value 1 (wire:issue-credential store "three" :life 10))))
      (testing "by the credential"
        (ok (eq (wire:revoke-credential store one) one))
        (ok (wire:credential-revoked-p one))
        (ok (eq (wire:credential-state one) :revoked)))
      (testing "by its id"
        (ok (eq (wire:revoke-credential store 2) two))
        (ok (eq (wire:credential-state two) :revoked)))
      (testing "again: nothing changes, nothing is signalled"
        (ok (eq (wire:revoke-credential store one) one))
        (ok (eq (wire:credential-state one) :revoked)))
      (testing "a revoked credential stays on the list"
        (ok (equal (wire:list-credentials store) (list one two three))))
      (testing "revoked wins over expired"
        (funcall advance 10)
        (ok (eq (wire:credential-state three) :expired))
        (wire:revoke-credential store three)
        (ok (eq (wire:credential-state three) :revoked))))
    (testing "an id the store does not have"
      (ok (signals (setf *sink* (wire:revoke-credential store 99)) 'wire:wire-credential-error))
      (ok (eq (reason-of (lambda () (wire:revoke-credential store 99))) :unknown))
      (ok (null (handler-bind ((wire:wire-credential-error #'continue))
                  (wire:revoke-credential store 99)))
          "CONTINUE: nothing is revoked, NIL"))
    (testing "a credential of another store"
      (let ((foreign (nth-value 1 (wire:issue-credential (clocked-store) "elsewhere"))))
        (ok (eq (reason-of (lambda () (wire:revoke-credential store foreign))) :unknown))
        (ok (eq (wire:credential-state foreign) :live))))
    (testing "a wire-credential-error is a wire-error"
      (ok (subtypep 'wire:wire-credential-error 'wire:wire-error)))))

;;; ---- Only hashes ----

(deftest the-store-keeps-no-token-and-no-code
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop" :principal "Ada")
      (let ((code (wire:issue-pairing-code store "phone")))
        (flet ((clean-p (text)
                 (not (or (mentions-p token text) (mentions-p code text)
                          (mentions-p (bare code) text)))))
          (ok (clean-p (prin1-to-string store)))
          (ok (clean-p (princ-to-string store)))
          (ok (clean-p (prin1-to-string credential)))
          (ok (clean-p (princ-to-string credential)))
          (ok (clean-p (prin1-to-string (wire:list-credentials store))))
          (ok (clean-p (described store)) "no slot of the store holds one")
          (ok (clean-p (described credential)) "no slot of the credential holds one")
          (testing "no reader of a credential tells the token"
            (dolist (reader (list #'wire:credential-id #'wire:credential-name
                                  #'wire:credential-principal #'wire:credential-issued
                                  #'wire:credential-expires #'wire:credential-revoked-p
                                  #'wire:credential-state))
              (ok (clean-p (prin1-to-string (funcall reader credential)))))))))))

(deftest a-store-and-a-credential-print-what-they-are
  (let ((store (clocked-store)))
    (multiple-value-bind (token credential) (wire:issue-credential store "laptop")
      (declare (ignore token))
      (let ((printed (prin1-to-string credential)))
        (ok (eql (search "#<" printed) 0) "not readable")
        (ok (mentions-p "credential" printed))
        (ok (mentions-p "laptop" printed))
        (ok (mentions-p "live" printed)))
      (wire:revoke-credential store credential)
      (ok (mentions-p "revoked" (prin1-to-string credential)))
      (let ((printed (prin1-to-string store)))
        (ok (eql (search "#<" printed) 0))
        (ok (mentions-p "credential-store" printed))))))

;;; ---- The random source and the digest are the stack's ----

(deftest without-a-source-of-its-own-a-store-asks-the-stack
  (let ((backend (make-instance 'noting-secrets)))
    (let* ((secrets:*secrets-backend* backend)
           (store (wire:make-credential-store))
           (token (wire:issue-credential store "laptop")))
      (ok (equal (asked backend) '(32)) "32 octets of secrets-protocol:random-bytes")
      (ok (equal token (enc:encode-base16 (octets 32 7) :case :lower))
          "the token is those octets as hex, nothing of the store's own")
      (let ((code (wire:issue-pairing-code store "phone")))
        (ok (equal (asked backend) '(8 32)) "8 octets for a code")
        (ok (equal code "7777-7777") "each character is the low five bits of an octet"))))
  (testing "the backend in force when a credential is issued, not when the store was made"
    (let ((store (wire:make-credential-store))
          (backend (make-instance 'noting-secrets)))
      (let ((secrets:*secrets-backend* backend))
        (wire:issue-credential store "laptop"))
      (ok (equal (asked backend) '(32)))))
  (testing "the real source: tokens differ"
    (let* ((store (wire:make-credential-store))
           (tokens (loop repeat 50 collect (wire:issue-credential store "x"))))
      (ok (every #'hex-token-p tokens))
      (ok (= (length (remove-duplicates tokens :test #'string=)) 50)))))

(deftest a-source-given-to-the-store
  (testing "is the only one it asks"
    (let ((backend (make-instance 'noting-secrets)))
      (let* ((secrets:*secrets-backend* backend)
             (store (wire:make-credential-store :random (all-of 255))))
        (ok (equal (wire:issue-credential store "laptop")
                   (enc:encode-base16 (octets 32 255) :case :lower)))
        (ok (equal (wire:issue-pairing-code store "phone") "ZZZZ-ZZZZ"))
        (ok (null (asked backend))))))
  (testing "a source that gives too few octets, or none"
    (dolist (source (list (lambda (n) (octets (1- n) 1))
                          (lambda (n) (declare (ignore n)) nil)
                          (lambda (n) (make-list n :initial-element 1))))
      (let ((store (wire:make-credential-store :random source)))
        (ok (eq (reason-of (lambda () (wire:issue-credential store "laptop"))) :random))
        (ok (eq (reason-of (lambda () (wire:issue-pairing-code store "phone"))) :random))
        (ok (null (wire:list-credentials store)) "nothing was issued")
        (ok (not (wire:pairing-code-live-p store))))))
  (testing "what is no function"
    (ok (signals (setf *sink* (wire:make-credential-store :random 7)) 'type-error))
    (ok (signals (setf *sink* (wire:make-credential-store :clock "now")) 'type-error))))

(deftest the-digest-is-the-stacks
  (let ((backend (make-instance 'noting-crypto))
        (store (clocked-store)))
    (let* ((crypto:*crypto-backend* backend)
           (token (wire:issue-credential store "laptop")))
      (ok (find (list :sha256 (enc:encode-utf-8 token)) (digested backend) :test #'equalp)
          "SHA-256 of the token's UTF-8 octets, by crypto-protocol:digest"))))

;;; ---- Pairing codes, at the store ----

(deftest a-pairing-code-has-the-stated-shape
  (multiple-value-bind (store advance now) (clocked-store)
    (ok (not (wire:pairing-code-live-p store)))
    (multiple-value-bind (code dies) (wire:issue-pairing-code store "phone")
      (ok (code-shaped-p code) "XXXX-XXXX, eight characters of the alphabet")
      (ok (eql dies (+ (funcall now) 120)) "it dies two minutes on")
      (ok (wire:pairing-code-live-p store))
      (ok (null (wire:list-credentials store)) "a code is no credential")
      (funcall advance 119)
      (ok (wire:pairing-code-live-p store))
      (funcall advance 1)
      (ok (not (wire:pairing-code-live-p store))))))

(deftest every-character-of-the-alphabet-and-no-other
  (let* ((store (wire:make-credential-store :random (counting-source)))
         (codes (loop repeat 32 collect (wire:issue-pairing-code store "x"))))
    (ok (every #'code-shaped-p codes))
    (ok (equal (first codes) "0123-4567"))
    (ok (equal (second codes) "89AB-CDEF"))
    (ok (equal (fifth codes) "0123-4567") "octet 32 is character 0 again: the low five bits")
    (ok (null (set-difference (coerce *code-alphabet* 'list)
                              (remove-duplicates (coerce (apply #'concatenate 'string codes) 'list)))))))

(deftest codes-differ
  (let* ((store (wire:make-credential-store))
         (codes (loop repeat 200 collect (wire:issue-pairing-code store "x"))))
    (ok (every #'code-shaped-p codes))
    (ok (= (length (remove-duplicates codes :test #'string=)) 200))))

(deftest a-code-can-be-taken-back
  (let ((store (clocked-store)))
    (ok (not (wire:revoke-pairing-code store)) "none was live")
    (wire:issue-pairing-code store "phone")
    (ok (eq (wire:revoke-pairing-code store) t))
    (ok (not (wire:pairing-code-live-p store)))
    (ok (not (wire:revoke-pairing-code store)))))

;;; ---- The pairing URL ----

(deftest the-pairing-url-carries-the-code-in-the-fragment-only
  (ok (equal (wire:pairing-url "http://127.0.0.1:8080/" "K7QX-2M9D")
             "http://127.0.0.1:8080/#pairing=K7QX-2M9D"))
  (ok (equal (wire:pairing-url "https://desk.example/app/index.html?theme=dark" "K7QX-2M9D")
             "https://desk.example/app/index.html?theme=dark#pairing=K7QX-2M9D")
      "after the query, never in it")
  (testing "a code as a person typed it is written as the run prints it"
    (dolist (typed '("k7qx2m9d" "K7QX 2M9D" "k7qx-2m9d" " K7QX-2M9D "))
      (ok (equal (wire:pairing-url "http://127.0.0.1:8080/" typed)
                 "http://127.0.0.1:8080/#pairing=K7QX-2M9D")
          typed)))
  (testing "a code a store issued"
    (let* ((base "http://127.0.0.1:8080/shell/")
           (code (wire:issue-pairing-code (clocked-store) "phone"))
           (url (wire:pairing-url base code))
           (hash (position #\# url)))
      (ok (equal (subseq url 0 hash) base) "nothing of the code before the #")
      (ok (equal (subseq url hash) (format nil "#pairing=~A" code)))))
  (testing "a URL that has a fragment already"
    (ok (eq (reason-of (lambda () (wire:pairing-url "http://127.0.0.1:8080/#top" "K7QX-2M9D")))
            :url)))
  (testing "a URL that is none"
    (ok (signals (setf *sink* (wire:pairing-url nil "K7QX-2M9D")) 'type-error))))

(deftest a-token-handed-to-the-url-helper-signals
  (let* ((store (clocked-store))
         (token (wire:issue-credential store "laptop"))
         (base "http://127.0.0.1:8080/"))
    (ok (signals (setf *sink* (wire:pairing-url base token)) 'wire:wire-credential-error))
    (ok (eq (reason-of (lambda () (wire:pairing-url base token))) :not-a-code))
    (testing "the report does not repeat what it was handed"
      (let ((report (report-of (lambda () (wire:pairing-url base token)))))
        (ok (stringp report))
        (ok (not (mentions-p token report)))
        (ok (not (mentions-p (subseq token 0 8) report)))))
    (testing "whatever is no code"
      (dolist (thing (list "" "K7QX" "K7QX-2M9D-AAAA" "K7QX-2M9U" "s3cret" "K7QX_2M9D"
                           (secrets:token-urlsafe 32) (secrets:token-hex 32)))
        (ok (eq (reason-of (lambda () (wire:pairing-url base thing))) :not-a-code)
            (format nil "~D characters" (length thing)))))
    (testing "USE-VALUE: a code in its place"
      (ok (equal (handler-bind ((wire:wire-credential-error
                                  (lambda (condition)
                                    (declare (ignore condition))
                                    (use-value "K7QX-2M9D"))))
                   (wire:pairing-url base token))
                 "http://127.0.0.1:8080/#pairing=K7QX-2M9D")))))

(deftest nothing-secret-in-a-report
  (let* ((store (wire:make-credential-store :random (lambda (n) (octets (1- n) 1))))
         (reports (list (report-of (lambda () (wire:issue-credential store "laptop")))
                        (report-of (lambda () (wire:revoke-credential store 99)))
                        (report-of (lambda () (wire:pairing-url "http://h/#x" "K7QX-2M9D"))))))
    (ok (every #'stringp reports))
    (ok (every (lambda (report) (eql (search "ui-wire: " report) 0)) reports)
        "the report of every wire-error")
    (ok (notany (lambda (report) (mentions-p "K7QX" report)) reports)
        "not even a code that was fine")))
