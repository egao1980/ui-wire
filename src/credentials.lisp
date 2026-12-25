(in-package #:ui-wire)

;;; Credentials and pairing codes (ui-wire 0.3.0; cl-stack ui.md, "ui-wire pairing and
;;; credentials contract").
;;;
;;; Secrets. A token and a code are values of variables of the call that makes or judges
;;; them, and of nothing else. What is kept is their SHA-256 digest. A digest is compared by
;;; secrets-protocol:CONSTANT-TIME-EQUAL and by nothing else, with every one there is. No
;;; condition, no printed form and no slot has a secret, so none is ever put into one here.
;;;
;;; Threads. The list of credentials, the next id and the code are read and written under the
;;; store's lock. The clock, the random source and the digest are asked before it is taken:
;;; they may be a program's.

(defgeneric credential-id (credential)
  (:documentation "The id of CREDENTIAL in its store, a positive integer: 1 for the first. No
secret."))

(defgeneric credential-name (credential)
  (:documentation "What the person calls the device, a string."))

(defgeneric credential-principal (credential)
  (:documentation "Who a view with CREDENTIAL acts for, (kind name), or NIL: the run's default."))

(defgeneric credential-issued (credential)
  (:documentation "When CREDENTIAL was issued, by the clock of its store."))

(defgeneric credential-expires (credential)
  (:documentation "The time from which CREDENTIAL is dead, by the clock of its store, or NIL."))

(defgeneric credential-revoked-p (credential)
  (:documentation "True once CREDENTIAL is revoked."))

(defclass credential-store ()
  ((clock :initarg :clock :reader store-clock)
   (random :initarg :random :reader store-random
           :documentation "A function of N, or NIL: secrets-protocol:RANDOM-BYTES.")
   (lock :initform (bordeaux-threads:make-lock "ui-wire credential store") :reader store-lock)
   (credentials :initform '() :accessor store-credentials :documentation "Newest first.")
   (issued :initform 0 :accessor store-issued :documentation "The id given last.")
   (code :initform nil :accessor store-code :documentation "The PAIRING-CODE, or NIL."))
  (:documentation "The credentials and the pairing code of the endpoints it is given to, made by
MAKE-CREDENTIAL-STORE. It holds digests, no token and no code. Any thread may use it."))

(defclass credential ()
  ((id :initarg :id :reader credential-id)
   (name :initarg :name :reader credential-name)
   (principal :initarg :principal :reader credential-principal)
   (issued :initarg :issued :reader credential-issued)
   (expires :initarg :expires :reader credential-expires)
   (expired :initform nil :accessor credential-expired
            :documentation "True once it was seen past its end. NIL to T once, as REVOKED: a
clock that is set back does not bring it back.")
   (revoked :initform nil :accessor credential-revoked :reader credential-revoked-p
            :documentation "Goes from NIL to T once, so it is read without the lock.")
   (digest :initarg :digest :reader credential-digest :documentation "Of the token.")
   (store :initarg :store :reader credential-home))
  (:documentation "What a store knows of one credential: not its token."))

(defclass pairing-code ()
  ((digest :initarg :digest :reader code-digest :documentation "Of the eight characters.")
   (dies :initarg :dies :reader code-dies)
   (tries :initform 0 :accessor code-tries :documentation "The tries that failed.")
   (name :initarg :name :reader code-name)
   (principal :initarg :principal :reader code-principal)
   (life :initarg :life :reader code-life))
  (:documentation "What a store knows of its code, and what the issuer said of the credential a
pairing makes."))

(defparameter *credential-life* (* 30 24 60 60)
  "The seconds a credential lives unless its issuer says otherwise: thirty days.")

(defparameter *code-life* 120 "The seconds a pairing code lives.")

(defparameter *code-tries* 5 "The failed tries that kill a pairing code.")

(defparameter *code-alphabet* "0123456789ABCDEFGHJKMNPQRSTVWXYZ"
  "Crockford's base 32.")

(deftype life ()
  "The seconds a credential lives, or NIL: it does not expire."
  '(or null (integer 1)))

(deftype principal-designator ()
  "What an issuer may say a principal is: what ui-protocol:UI-ATTACH-VIEW takes."
  '(or null string (cons (member :person :agent) (cons string null))))

(defun principal-of (designator)
  "The principal DESIGNATOR stands for, (kind name), or NIL for the run's default. A string is
a person, T is the default. What is none is returned as it is: the run says so."
  (cond ((eq designator t) nil)
        ((stringp designator) (list :person designator))
        ((consp designator) (copy-list designator))
        (t designator)))

(defun make-credential-store (&key (clock #'get-universal-time) random)
  "A credential store with nothing in it.

CLOCK: a function of no arguments that returns the time in whole seconds. RANDOM, for tests:
a function of N that returns N octets, a (vector (unsigned-byte 8)); without it the octets
are those of secrets-protocol:RANDOM-BYTES."
  (check-type clock function)
  (check-type random (or null function))
  (make-instance 'credential-store :clock clock :random random))

(defmacro with-store ((store) &body body)
  "BODY with the lock of STORE. It calls no function of the program's."
  `(bordeaux-threads:with-lock-held ((store-lock ,store)) ,@body))

(defun store-time (store)
  (funcall (store-clock store)))

(defun random-octets (store n)
  "N octets of the random source, or a WIRE-CREDENTIAL-ERROR when it gave something else."
  (let ((octets (if (store-random store)
                    (funcall (store-random store) n)
                    (secrets-protocol:random-bytes n))))
    (unless (and (typep octets '(vector (unsigned-byte 8))) (= (length octets) n))
      (error 'wire-credential-error
             :reason :random :text "the random source did not give the octets it was asked for"))
    octets))

(defun digest-of (secret)
  "The digest that is kept of SECRET, a token or the eight characters of a code."
  (crypto-protocol:digest (encoding-protocol:encode-utf-8 secret)))

;;; ---- Credentials ----

(defun state-at (credential now)
  "The state of CREDENTIAL at NOW. An end that is seen here is final."
  (let ((expires (credential-expires credential)))
    (when (and expires (>= now expires))
      (setf (credential-expired credential) t))
    (cond ((credential-revoked-p credential) :revoked)
          ((credential-expired credential) :expired)
          (t :live))))

(defun credential-state (credential)
  ":REVOKED, :EXPIRED or :LIVE. Revoked wins. A credential that was seen dead stays dead, also
when the clock is set back."
  (state-at credential (store-time (credential-home credential))))

(defun credential-life (credential)
  "The seconds CREDENTIAL lives from its issue, or NIL for no end."
  (let ((expires (credential-expires credential)))
    (and expires (- expires (credential-issued credential)))))

(defun issue-credential (store name &key principal (life *credential-life*))
  "Issue a credential. Returns its token, 64 characters of hex, and the CREDENTIAL.

The token is told here and never again: STORE keeps its digest. NAME: a string, what the
person calls the device. PRINCIPAL: (kind name), a person's name, or NIL for the run's
default. LIFE: the seconds it lives, NIL for no end."
  (check-type name string)
  (check-type principal principal-designator)
  (check-type life life)
  (let* ((token (encoding-protocol:encode-base16 (random-octets store 32) :case :lower))
         (digest (digest-of token))
         (now (store-time store)))
    (values token
            (with-store (store)
              (let ((credential (make-instance 'credential
                                               :id (incf (store-issued store))
                                               :name (copy-seq name)
                                               :principal (principal-of principal)
                                               :issued now
                                               :expires (and life (+ now life))
                                               :digest digest
                                               :store store)))
                (push credential (store-credentials store))
                credential)))))

(defun list-credentials (store)
  "The credentials of STORE in the order of issue, a fresh list. Dead ones are on it."
  (let ((now (store-time store))
        (credentials (with-store (store) (reverse (store-credentials store)))))
    (dolist (credential credentials credentials)
      (state-at credential now))))

(defun revoke-credential (store credential)
  "Revoke CREDENTIAL, a credential of STORE or its id, and return it. Sessions that attached
with it end. When STORE has none such: WIRE-CREDENTIAL-ERROR, reason :UNKNOWN, with the
restart CONTINUE (NIL is returned)."
  (check-type credential (or credential integer))
  (or (with-store (store)
        (let ((found (find-if (lambda (one)
                                (or (eq one credential) (eql (credential-id one) credential)))
                              (store-credentials store))))
          (when found (setf (credential-revoked found) t))
          found))
      (restart-case (error 'wire-credential-error
                           :reason :unknown :text "the store has no such credential")
        (continue ()
          :report "Revoke nothing."
          nil))))

(defun drop-credential (store credential)
  "Take CREDENTIAL, whose token nobody was told, out of STORE. It is dead from now on."
  (with-store (store)
    (setf (credential-revoked credential) t
          (store-credentials store) (remove credential (store-credentials store)))))

(defun find-credential (store token)
  "The credential of STORE that TOKEN is the token of, dead or live, or NIL."
  (let ((digest (digest-of token))
        (found nil))
    ;; Every credential is compared, also after a match: the time tells nothing.
    (dolist (credential (list-credentials store) found)
      (when (secrets-protocol:constant-time-equal digest (credential-digest credential))
        (setf found credential)))))

;;; ---- Pairing codes ----

(defun entered-code (text)
  "The eight characters of the code TEXT, as a person typed it, or NIL when it is none. Case,
spaces and hyphens do not count; O is 0, I and L are 1."
  (when (stringp text)
    (let ((characters (substitute #\1 #\L
                                  (substitute #\1 #\I
                                              (substitute #\0 #\O
                                                          (string-upcase
                                                           (remove #\- (remove #\Space text))))))))
      (when (and (= (length characters) 8)
                 (every (lambda (character) (find character *code-alphabet*)) characters))
        characters))))

(defun shown-code (characters)
  "The eight CHARACTERS of a code as a person reads them."
  (concatenate 'string (subseq characters 0 4) "-" (subseq characters 4)))

(defparameter *no-digest* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
  "What SPEND-CODE compares with when no code is live: the digest of nothing, and no secret.")

(defun live-code (store now)
  "The PAIRING-CODE of STORE when it lives at NOW, or NIL. One that is past its end is dropped,
so a clock that is set back does not bring it back. The caller has the lock."
  (let ((code (store-code store)))
    (when (and code (>= now (code-dies code)))
      (setf (store-code store) nil))
    (store-code store)))

(defun issue-pairing-code (store name &key principal (life *credential-life*))
  "Issue a pairing code, in the place of the one before. Returns the code as it is shown,
XXXX-XXXX, and the time it dies, 120 seconds on.

The first view that says it in its hello is given a credential with NAME, PRINCIPAL and LIFE:
see ISSUE-CREDENTIAL. The code is told here and never again."
  (check-type name string)
  (check-type principal principal-designator)
  (check-type life life)
  (let* ((characters (map 'string (lambda (octet) (char *code-alphabet* (ldb (byte 5 0) octet)))
                          (random-octets store 8)))
         (code (make-instance 'pairing-code :digest (digest-of characters)
                                            :dies (+ (store-time store) *code-life*)
                                            :name (copy-seq name)
                                            :principal (principal-of principal)
                                            :life life)))
    (with-store (store) (setf (store-code store) code))
    (values (shown-code characters) (code-dies code))))

(defun pairing-code-live-p (store)
  "True while STORE has a code that a view can pair with."
  (let ((now (store-time store)))
    (with-store (store) (and (live-code store now) t))))

(defun revoke-pairing-code (store)
  "Take the live code back. T, or NIL when none was live."
  (let ((now (store-time store)))
    (with-store (store)
      (prog1 (and (live-code store now) t)
        (setf (store-code store) nil)))))

(defun spend-code (store text)
  "A view says the code TEXT. The PAIRING-CODE of STORE when that is it, which is spent now.
Else NIL, and a try of the live code, if there is one. Every call makes one digest and one
comparison, so that the time of a refusal does not tell whether a code is live."
  (let* ((characters (entered-code text))
         (digest (digest-of (or characters "")))
         (now (store-time store)))
    (with-store (store)
      (let* ((code (live-code store now))
             (same (secrets-protocol:constant-time-equal
                    digest (if code (code-digest code) *no-digest*))))
        (cond ((null code) nil)
              ((and same characters)
               (setf (store-code store) nil)
               code)
              (t (when (>= (incf (code-tries code)) *code-tries*)
                   (setf (store-code store) nil))
                 nil))))))

(defun web-address-p (url)
  "True when URL is http or https and names a host and no user. A browser drops control
characters and reads a backslash as a slash, which would make another host of it: neither may
be there."
  (let* ((scheme (find-if (lambda (scheme)
                            (let ((end (mismatch scheme url :test #'char-equal)))
                              (or (null end) (= end (length scheme)))))
                          '("http://" "https://")))
         (start (length scheme))
         (host (and scheme
                    (subseq url start (position-if (lambda (char) (find char "/?")) url
                                                   :start start)))))
    (and scheme
         (plusp (or (position #\: host) (length host)))
         (not (find #\@ host))
         (every (lambda (char) (and (graphic-char-p char) (not (find char " \\")))) url))))

(defun pairing-url (base code)
  "BASE#pairing=XXXX-XXXX, the URL a person opens to pair with CODE. A fragment is not sent to
a server.

A CODE that is none, which every token is, signals WIRE-CREDENTIAL-ERROR, reason :NOT-A-CODE,
with the restart USE-VALUE. A BASE with a fragment, with a user or a password, or that is no
http or https address signals it with the reason :URL."
  (check-type base string)
  (when (find #\# base)
    (error 'wire-credential-error :reason :url :text "the URL has a fragment already"))
  (unless (web-address-p base)
    (error 'wire-credential-error
           :reason :url :text "the URL has to be http or https, with a host and no user"))
  (loop for characters = (entered-code code)
        until characters
        do (setf code (restart-case (error 'wire-credential-error
                                           :reason :not-a-code
                                           :text "only a pairing code may be in a URL")
                        (use-value (other)
                          :report "Use another pairing code."
                          other)))
        finally (return (concatenate 'string base "#pairing=" (shown-code characters)))))

;;; ---- Printing ----

(defmethod print-object ((store credential-store) stream)
  (print-unreadable-object (store stream :type t :identity t)
    (let ((count (with-store (store) (length (store-credentials store)))))
      (format stream "~D credential~:P" count))))

(defmethod print-object ((credential credential) stream)
  (print-unreadable-object (credential stream :type t)
    (format stream "~D ~S ~(~A~)" (credential-id credential) (credential-name credential)
            (credential-state credential))))
