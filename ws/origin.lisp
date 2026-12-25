(in-package #:ui-wire.ws)

;;; Who may dial. A browser sends Origin with every WebSocket handshake and lets any page
;;; dial any host, so the listener decides. ORIGIN-FACTS says what holds of the request;
;;; the policy decides on the facts alone and never sees a string a peer sent.

(defparameter *origin-policy*
  (policy:parse-policy
   '(policy:defpolicy wire-origins
     (:default (:forbid :id "origin-not-allowed" :feedback "This origin may not open the wire."))
     (:permit :id "no-origin" :action "dial" :when (:origin :absent))
     (:permit :id "own-origin" :action "dial" :when (:origin :own))
     (:permit :id "listed-origin" :action "dial" :when (:origin :listed))
     (:permit :id "any-origin" :action "dial" :when (:origin :any))))
  "The policy of the origins that may open the wire.")

(defun request-header (env name)
  "The value of the header NAME, in lower case, of the Clack request ENV, or NIL."
  (let ((headers (getf env :headers)))
    (and headers (gethash name headers))))

(defun origin-facts (origin host origins)
  "The policy context of a request with the headers ORIGIN and HOST at a listener that
allows ORIGINS."
  (flet ((own-p ()
           (and host (or (string-equal origin (concatenate 'string "http://" host))
                         (string-equal origin (concatenate 'string "https://" host))))))
    (loop for (fact . holds) in (list (cons :absent (null origin))
                                      (cons :own (and origin (own-p)))
                                      (cons :listed (and origin (listp origins)
                                                         (member origin origins :test #'string-equal)))
                                      (cons :any (eq origins :any)))
          when holds collect (list :origin fact))))

(defun origin-decision (env origins)
  "The policy-protocol decision on the origin of the request ENV."
  (policy:evaluate-policy
   *origin-policy*
   (policy:make-policy-request
    :action "dial"
    :context (origin-facts (request-header env "origin") (request-header env "host") origins))))
