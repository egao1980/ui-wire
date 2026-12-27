(in-package #:ui-wire)

;;; Assets by name (wire 1.2): the program declares the URL of each, the welcome tells the
;;; table, and a view looks a name up in it. No message asks for an asset.

(defun asset-url-p (url)
  "True when URL is an address a view may be told: http or https, with a host and no user, no
query and no fragment, where a credential would ride, and no step up its path."
  (and (stringp url)
       (web-address-p url)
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
                                                         (format nil "the URL of ~S has to be http or https, with a host, ~
and no user, query, fragment or step up" name))
                                               (use-value (other)
                                                 :report "Use another URL."
                                                 other))))
                          (cons name url))
          when checked
            collect checked)))
