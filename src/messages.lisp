(in-package #:ui-wire)

;;; The messages of wire version 1.1. The table is the only place that names a type
;;; or a key: encoding, decoding, WIRE-MESSAGE-TYPES and the :KNOWN facts of the
;;; admission rules read it.

(defun wire-versions ()
  "The versions this wire speaks, (major minor) each."
  (list (list 1 3)))

(defparameter *event-field*
  '(:record ((:id :count))
    ((:commit :count) (:handle :count) (:event :name) (:payload (:list :value)) (:queued :flag)
     (:saw :value :kept)
     (:source :count)))
  "An event of an EVENTS message. HANDLE and EVENT are required too; see :EVENT.")

;; An event writes its optional commit between two required keys, so it is a record
;; of optional keys whose required ones are checked.
(defun check-event (event complain)
  (dolist (key '(:handle :event) event)
    (unless (getf event key) (funcall complain key))))

(define-field :event (arguments datum tree)
  :when (and (proper-list-p datum) (evenp (length datum))
             (getf datum :handle) (getf datum :event))
  :write (field-tree *event-field* datum)
  :read (check-event (field-datum *event-field* tree)
                     (lambda (key) (malformed tree "the key ~(~A~) is missing" key))))

(defparameter *messages*
  '((:hello :to-run
            ((:versions (:list :count)))
            ((:view :value) (:class :name) (:root :path) (:principal :principal) (:commit :count)
             (:run :text) (:token :text) (:capabilities :object)
             ;; 1.1
             (:minor :count) (:pairing :text)))
    (:events :to-run ((:events (:list :event))) ())
    (:ack :to-run () ((:commit :count) (:results :count)))
    (:resync :to-run () ((:commit :count)))
    (:facts :to-run ((:facts (:list (:tuple :value :value)))) ())
    (:bye :to-run () ())
    (:welcome :to-view
              ((:version (:tuple :count :count)) (:run :text) (:view :value) (:class :name)
               (:commit :count))
              ((:root :path)
               ;; 1.1
               (:credential :text) (:expires :count) (:assets (:list (:tuple :text :text)))))
    (:refused :to-view ((:reason :name)) ((:versions (:list :count)) (:text :text)))
    (:frame :to-view
            ((:kind (:one-of :tree :ops :end)) (:commit :count) (:ops (:list :op)) (:seen :count))
            ((:from :count) (:keys (:list (:tuple :count :value)))
             (:rules (:list (:positional ((:handle :count) (:event :name) (:offline :name)))) :kept)
             (:classes (:list (:tuple :text (:list :text))))))
    (:results :to-view
              ((:results (:list (:record ((:id :count) (:status :name))
                                         ((:reason :name) (:text :text) (:current :value :kept))))))
              ())
    (:link :to-view ((:link (:one-of :detached))) ((:reason :name)))
    (:layout :to-view
             ((:commit :count)
              (:rectangles (:list (:tuple :count (:tuple :offset :offset :extent :extent)))))
             ())
    (:restoration :both ((:entries (:list :entry))) ((:replace :flag)))
    (:ping :both () ((:n :value)))
    (:pong :both () ((:n :value)))
    (:error :both ((:reason :name)) ((:of :text) (:text :text))))
  "The message table: (type direction required optional), a key being (key field [:kept]).
A :KEPT key means something by being there: it is written and read also when null.")

(defun wire-message-types ()
  "The message table as data, a fresh list:
((type :direction :to-run | :to-view | :both :required (key ...) :optional (key ...)) ...)."
  (loop for (type direction required optional) in *messages*
        collect (list type :direction direction
                           :required (mapcar #'first required)
                           :optional (mapcar #'first optional))))

(defun wire-reserved-types ()
  "The types a later version of the wire will use."
  (list :call :reply :cancel :module :bulk))

(defun types-towards (end)
  "The message types that travel towards END, :RUN or :VIEW."
  (loop with way = (ecase end (:run :to-run) (:view :to-view))
        for (type direction) in *messages*
        when (member direction (list way :both))
          collect type))

(defun encode-message (message)
  "The plist MESSAGE, (:type TYPE key value ...), as the text of one JSON document: the
type, the required keys, then the optional ones, in the table's order. A plist that is
no message, or a value with no wire form, signals WIRE-ENCODE-ERROR (USE-VALUE)."
  (let ((row (and (proper-list-p message) (evenp (length message))
                  (assoc (getf message :type) *messages*))))
    (if row
        (json-protocol:encode
         (acons "type" (wire-name (first row))
                (field-tree (cons :record (cddr row)) message)))
        (encode-failure :unknown-message message "no message of this version"
                        #'encode-message))))

(defun members-message (tree)
  "The message plist of the JSON TREE."
  (let* ((members (object-members tree))
         (type (tagged-string (cdr (or (assoc "type" members :test #'string=)
                                       (malformed tree "no type")))))
         (row (find type *messages* :key (lambda (row) (wire-name (first row)))
                                    :test #'string=)))
    (if row
        (list* :type (first row) (field-datum (cons :record (cddr row)) tree))
        (list :type type))))

(defun decode-message (text)
  "The message TEXT as a plist, keys in the table's order. A type this version does not
have gives (:type \"name\"). What is no message signals WIRE-DECODE-ERROR, reason
:MALFORMED, with the text as its source."
  (handler-case (members-message (json-protocol:decode text))
    (json-protocol:json-error ()
      (malformed text "no JSON document"))
    (wire-decode-error (condition)
      (malformed text "~@[~A~]" (wire-error-text condition)))))
