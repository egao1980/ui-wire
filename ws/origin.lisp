(in-package #:ui-wire.ws)

;;; Who may dial. A browser sends Origin with every WebSocket handshake and lets any page
;;; dial any host, so the listener decides. ORIGIN-FACTS says what holds of the request;
;;; the policy decides on the facts alone and never sees a string a peer sent.

(defparameter *wire-policy*
  (policy:parse-policy
   '(policy:defpolicy wire-requests
     (:default (:forbid :id "origin-not-allowed" :feedback "This origin may not open the wire."))
     (:forbid :id "host-not-known" :when (:host :foreign)
      :feedback "This listener is not known by the host the request names.")
     (:permit :id "wire-path" :action "ask")
     (:permit :id "no-origin" :action "dial" :when (:origin :absent))
     (:permit :id "own-origin" :action "dial" :when (:and (:origin :own) (:host :known)))
     (:permit :id "listed-origin" :action "dial" :when (:origin :listed))
     (:permit :id "any-origin" :action "dial" :when (:origin :any))))
  "The policy of the requests for the wire's path: \"ask\" is any of them, \"dial\" a handshake.
A page whose name was rebound to this machine sends an Origin that agrees with its Host, so
the host has to be one the listener is known by.")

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

(defun wire-decision (action env hosts origins)
  "The policy-protocol decision on ACTION for the request ENV at a listener known by HOSTS
that allows ORIGINS."
  (let ((host (request-header env "host")))
    (policy:evaluate-policy
     *wire-policy*
     (policy:make-policy-request
      :action action
      :context (cons (list :host (host-fact host hosts))
                     (origin-facts (request-header env "origin") host origins))))))
