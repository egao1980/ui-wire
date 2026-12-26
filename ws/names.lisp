(in-package #:ui-wire.ws)

;;; Hosts, origins and paths as text: what a Host header names, and what the arguments of
;;; MAKE-WIRE-LISTENER may be.

(defun host-name-p (object)
  "True when OBJECT is a host name or address alone: no port, brackets or trailing dot.
Outside ASCII it is not one, since a browser sends such a name in punycode."
  (and (stringp object)
       (plusp (length object))
       (every (lambda (char) (and (char< #\Space char #\Rubout) (not (find char "/\\?#@[],"))))
              object)
       (char/= (char object (1- (length object))) #\.)
       ;; One colon is a port, more are an IPv6 address.
       (/= (count #\: object) 1)))

(defun parse-authority (text)
  "The host name in TEXT, HOST or HOST:PORT with an IPv6 address in brackets, and the digits
of the port or NIL. NIL when TEXT is not that. One trailing dot of the name is dropped."
  (let* ((bracket (and (plusp (length text)) (char= (char text 0) #\[) (position #\] text)))
         (end (or bracket (position #\: text) (length text)))
         (name (subseq text (if bracket 1 0) end))
         (host (if (uiop:string-suffix-p name ".") (subseq name 0 (1- (length name))) name))
         (after (subseq text (if bracket (1+ end) end)))
         (port (and (plusp (length after)) (subseq after 1))))
    (when (and (host-name-p host)
               (if bracket (find #\: host) t)
               (or (null port) (and (char= (char after 0) #\:) (every #'digit-char-p port))))
      (values host port))))

(defun origin-p (object)
  "True when OBJECT is an origin as a browser sends it: SCHEME://HOST or SCHEME://HOST:PORT."
  (let ((mark (and (stringp object) (search "://" object))))
    (when (and mark
               (plusp mark)
               (every (lambda (char) (and (char< char #\Rubout)
                                          (or (alphanumericp char) (find char "+-."))))
                      (subseq object 0 mark)))
      (multiple-value-bind (host port) (parse-authority (subseq object (+ mark 3)))
        (and host (not (equal port "")))))))

(defun origin-list-p (object)
  (and (listp object) (every #'origin-p object)))

(defun host-list-p (object)
  (and (listp object) (every #'host-name-p object)))

(defun wire-path-p (object)
  (and (stringp object) (uiop:string-prefix-p "/" object)))

(defun loopback-host-p (host)
  "True when only this machine reaches HOST: localhost, ::1 or an address in 127/8. Another
name is not looked up, whatever it begins with."
  (or (string-equal host "localhost")
      (string= host "::1")
      (let ((parts (uiop:split-string host :separator ".")))
        (and (= (length parts) 4)
             (every (lambda (part)
                      ;; DIGIT-CHAR-P takes the digits of every script.
                      (and (<= 1 (length part) 3)
                           (every (lambda (char) (char<= #\0 char #\9)) part)
                           (<= (parse-integer part) 255)))
                    parts)
             (= (parse-integer (first parts)) 127)))))

(defun default-hosts (host)
  "The names a listener bound to HOST is known by when nobody says. A wildcard address is no
name."
  (cond ((loopback-host-p host)
         (remove-duplicates (list "127.0.0.1" "localhost" "::1" host) :test #'string-equal))
        ((member host '("0.0.0.0" "::") :test #'string=) '())
        (t (list host))))

(defun open-hosts (host hosts)
  "Those of HOST, the one bound, and HOSTS, the names, that are not loopback, or :ANY."
  (if (eq hosts :any)
      :any
      (remove-duplicates (remove-if #'loopback-host-p (cons host hosts)) :test #'string-equal)))

(defun host-fact (host hosts)
  "What the header HOST is to a listener known by HOSTS: :KNOWN, :FOREIGN, or :NONE when it
names no host."
  (let ((name (and host (parse-authority host))))
    (cond ((and name (or (eq hosts :any) (member name hosts :test #'string-equal))) :known)
          ((or (null host) (string= host "") (eq hosts :any)) :none)
          (t :foreign))))
