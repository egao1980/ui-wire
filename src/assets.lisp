(in-package #:ui-wire)

;;; Assets by name (wire 1.2): the program declares the URL of each, the welcome tells the
;;; table, and a view looks a name up in it. No message asks for an asset.

(defun host-address-p (host version)
  "True when HOST is an IP address of VERSION, 4 or 6, without brackets."
  (handler-case (= version (ip-protocol:ip-version (ip-protocol:parse-ip host)))
    (ip-protocol:ip-parse-error () nil)))

(defun host-name-p (host)
  "True when HOST, in ASCII, is a DNS name: labels of letters, digits, hyphens and underscores,
none empty but for the one after a trailing dot. One that ends in a number is an IPv4 address."
  (let* ((end (length host))
         (name (if (char= (char host (1- end)) #\.) (subseq host 0 (1- end)) host))
         (labels (uiop:split-string name :separator ".")))
    (and (every (lambda (label)
                  (and (<= 1 (length label) 63)
                       (every (lambda (char)
                                (and (< (char-code char) 128)
                                     (or (alphanumericp char) (find char "-_"))))
                              label)))
                labels)
         (or (notevery #'digit-char-p (first (last labels)))
             (host-address-p name 4)))))

(defun web-host-p (url)
  "True when URL, a WEB-ADDRESS-P, has a host that is a name or an address, and a port that is
one. The host of an URI may have more in it: a semicolon, which ends a directive in the policy
header a page is served with, or a comma, which ends the header."
  (let* ((start (+ 3 (search "://" url)))
         ;; QURI is not told the path: an asset's may have what no URI has.
         (origin (subseq url 0 (position-if (lambda (char) (find char "/?#")) url :start start)))
         (uri (handler-case (quri:uri origin) (quri:uri-error () nil)))
         (host (and uri (quri:uri-host uri))))
    (and (plusp (length host))
         (<= 0 (or (quri:uri-port uri) 0) 65535)
         (if (char= (char host 0) #\[)
             (host-address-p (string-trim "[]" host) 6)
             (host-name-p host)))))

(defun asset-url-p (url)
  "True when URL is an address a view may be told: http or https, with a host that is a name or
an IP address and no user, no query and no fragment, where a credential would ride, and no step
up its path."
  (and (stringp url)
       (web-address-p url)
       (web-host-p url)
       (notany (lambda (char) (find char "?#")) url)
       (not (search "%2e" url :test #'char-equal))
       (not (search "%5c" url :test #'char-equal))
       (not (search "/../" (concatenate 'string url "/")))))

(defun declared-assets (assets)
  "The alist ASSETS, (name . url) each, checked: see WIRE-ASSET-ERROR."
  (flet ((refuse (name reason text)
           (error 'wire-asset-error :name name :reason reason :text text)))
    (loop for (name . url) in assets
          for checked = (with-simple-restart (continue "Leave the asset out.")
                          (unless (and (stringp name) (plusp (length name)))
                            (refuse name :name "the name of an asset is a string that is not empty"))
                          (loop until (asset-url-p url)
                                do (setf url (restart-case
                                                 (refuse name :url
                                                         (format nil "the URL of ~S has to be http or https, with a host that is a name or an address, ~
and no user, query, fragment or step up" name))
                                               (use-value (other)
                                                 :report "Use another URL."
                                                 other))))
                          (cons name url))
          when checked
            collect checked)))
