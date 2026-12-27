(in-package #:ui-wire)

;;; Fields: what stands at a fixed position of a message or an op. A field is a
;;; keyword or a list headed by one, so the message table and the op table are
;;; data. FIELD-TREE writes one, FIELD-DATUM reads one.
;;;
;;;   :value :name :count :text :flag :symbol :path :principal :object :props :entry :op
;;;   (:list FIELD) (:tuple FIELD ...) (:one-of KEYWORD ...)
;;;   (:record REQUIRED OPTIONAL)   an object; the rows are (key field [:kept])
;;;   (:positional REQUIRED)        the same, a plain list in Lisp

(defgeneric field-tree-as (kind arguments datum)
  (:documentation "DATUM as the tree of a field of KIND with ARGUMENTS; NIL, NIL when DATUM
is none. The second value says that it is one."))

(defgeneric field-datum-as (kind arguments tree)
  (:documentation "The datum of a field of KIND with ARGUMENTS, or a WIRE-DECODE-ERROR."))

(defun field-parts (field)
  (if (consp field) (values (first field) (rest field)) (values field '())))

(defun field-tree (field datum)
  "DATUM as the JSON tree of FIELD. What is none is a WIRE-ENCODE-ERROR."
  (multiple-value-bind (kind arguments) (field-parts field)
    (multiple-value-bind (tree there-p) (field-tree-as kind arguments datum)
      (if there-p
          tree
          (encode-failure :malformed datum (format nil "no ~(~A~)" kind)
                          (lambda (value) (field-tree field value)))))))

(defun field-datum (field tree)
  "The datum the JSON TREE stands for as FIELD, or a WIRE-DECODE-ERROR."
  (multiple-value-bind (kind arguments) (field-parts field)
    (field-datum-as kind arguments tree)))

(defun countp (datum)
  (typep datum '(integer 0)))

(defun proper-list-p (datum)
  (and (listp datum) (eq (list-shape datum) :proper)))

(defmacro define-field (kind (arguments datum tree) &key when write read)
  "Define the field KIND. WHEN: a test of DATUM. WRITE: its tree. READ: the datum of TREE."
  `(progn
     (defmethod field-tree-as ((kind (eql ,kind)) ,arguments ,datum)
       (declare (ignorable ,arguments))
       (if ,when (values ,write t) (values nil nil)))
     (defmethod field-datum-as ((kind (eql ,kind)) ,arguments ,tree)
       (declare (ignorable ,arguments))
       ,read)))

(define-field :value (arguments datum tree)
  :when t
  :write (wire-value datum)
  :read (wire-datum tree))

(define-field :name (arguments datum tree)
  :when (and datum (symbolp datum))
  :write (wire-name datum)
  :read (wire-keyword (tagged-string tree)))

(define-field :count (arguments datum tree)
  :when (countp datum)
  :write datum
  :read (if (countp tree) tree (malformed tree "no count")))

(defun exactp (datum)
  "True for an integer that is exact as a double: every end has it as a plain number."
  (and (integerp datum) (< (abs datum) +number-limit+)))

(define-field :offset (arguments datum tree)
  :when (exactp datum)
  :write datum
  :read (if (exactp tree) tree (malformed tree "no integer")))

(define-field :extent (arguments datum tree)
  :when (and (exactp datum) (countp datum))
  :write datum
  :read (if (and (exactp tree) (countp tree)) tree (malformed tree "no width or height")))

(define-field :text (arguments datum tree)
  :when (stringp datum)
  :write datum
  :read (tagged-string tree))

(define-field :flag (arguments datum tree)
  :when t
  :write (if datum t nil)
  :read (case (json-protocol:json-kind tree)
          (:true t)
          (:false nil)
          (t (malformed tree "neither true nor false"))))

(define-field :symbol (arguments datum tree)
  :when (and datum (symbolp datum))
  :write (symbol-text datum)
  :read (text-symbol (tagged-string tree)))

(define-field :path (arguments datum tree)
  :when (proper-list-p datum)
  :write (map 'vector #'wire-value datum)
  :read (mapcar #'wire-datum (tree-items tree "a key path")))

(define-field :principal (arguments datum tree)
  :when (or (stringp datum)
            (and (proper-list-p datum) (= (length datum) 2)
                 (keywordp (first datum)) (stringp (second datum))))
  :write (if (stringp datum) datum (vector (wire-name (first datum)) (second datum)))
  :read (if (stringp tree) tree (field-datum '(:tuple :name :text) tree)))

(define-field :object (arguments datum tree)
  :when (and (proper-list-p datum) (evenp (length datum))
             (loop for (key) on datum by #'cddr always (keywordp key)))
  :write (loop for (key value) on datum by #'cddr
               collect (cons (wire-name key) (wire-value value)))
  :read (if (eq (json-protocol:json-kind tree) :object)
            (loop for (name . value) in (sort (json-protocol:json-members tree) #'string<
                                              :key #'car)
                  collect (wire-keyword name)
                  collect (wire-datum value))
            (malformed tree "no object")))

(defun read-pairs (tree what)
  "The items of the flat array TREE, a name and a value in turn, as a list of conses."
  (let ((items (tree-items tree what)))
    (unless (evenp (length items)) (malformed tree "~A: a name without its value" what))
    (loop for (name value) on items by #'cddr
          collect (cons (field-datum :name name) (wire-datum value)))))

(define-field :props (arguments datum tree)
  :when (and (proper-list-p datum) (every #'consp datum))
  :write (coerce (loop for (name . value) in datum
                       collect (field-tree :name name)
                       collect (wire-value value))
                 'vector)
  :read (read-pairs tree "the props"))

;; A restoration entry: (key-path . plist) in Lisp, [key-path, [name, value ...]].
(define-field :entry (arguments datum tree)
  :when (and (consp datum) (proper-list-p datum) (oddp (length datum)))
  :write (vector (field-tree :path (first datum))
                 (coerce (loop for (name value) on (rest datum) by #'cddr
                               collect (field-tree :name name)
                               collect (wire-value value))
                         'vector))
  :read (multiple-value-bind (path state) (tagged-pair tree)
          (cons (field-datum :path path)
                (loop for (name . value) in (read-pairs state "a restoration state")
                      collect name
                      collect value))))

;;; ---- Compound fields ----

(define-field :list (arguments datum tree)
  :when (proper-list-p datum)
  :write (map 'vector (lambda (item) (field-tree (first arguments) item)) datum)
  :read (mapcar (lambda (item) (field-datum (first arguments) item)) (tree-items tree "a list")))

(define-field :tuple (arguments datum tree)
  :when (and (proper-list-p datum) (= (length datum) (length arguments)))
  :write (map 'vector #'field-tree arguments datum)
  :read (let ((items (tree-items tree "a tuple")))
          (if (= (length items) (length arguments))
              (mapcar #'field-datum arguments items)
              (malformed tree "~D items were expected" (length arguments)))))

(define-field :one-of (arguments datum tree)
  :when (member datum arguments)
  :write (wire-name datum)
  :read (or (find (tagged-string tree) arguments :key #'wire-name :test #'string=)
            (malformed tree "none of ~{~(~A~)~^, ~}" arguments)))

(defun record-members (rows optional datum)
  "The members ROWS of the plist DATUM as (name . tree) pairs, in the rows' order. An
optional key that is absent, or NIL and not :KEPT, is left out."
  (loop with absent = '#:absent
        for (key field kept) in rows
        for value = (getf datum key absent)
        for there-p = (not (eq value absent))
        when (if optional (and there-p (or value kept)) t)
          collect (cons (wire-name key)
                        (if there-p
                            (field-tree field value)
                            (encode-failure :malformed datum
                                            (format nil "the key ~(~S~) is missing" key)
                                            (lambda (value) (field-tree field value)))))))

(defun members-record (rows optional members source)
  "The plist of ROWS that MEMBERS, (name . tree) pairs, hold. Other members are
dropped. An optional member that is null, or a false flag, reads as absent, unless it
is :KEPT."
  (loop for (key field kept) in rows
        for member = (assoc (wire-name key) members :test #'string=)
        for null-p = (and member (eq (json-protocol:json-kind (cdr member)) :null))
        if (not optional)
          append (if member
                     (list key (field-datum field (cdr member)))
                     (malformed source "the key ~(~A~) is missing" key))
        else if (and member (or kept (not null-p)))
               append (let ((value (if null-p nil (field-datum field (cdr member)))))
                        (if (or value kept (not (eq field :flag))) (list key value) '()))))

(defun object-members (tree)
  (if (eq (json-protocol:json-kind tree) :object)
      (json-protocol:json-members tree)
      (malformed tree "no object")))

(define-field :record (arguments datum tree)
  :when (and (proper-list-p datum) (evenp (length datum)))
  :write (destructuring-bind (required optional) arguments
           (append (record-members required nil datum) (record-members optional t datum)))
  :read (destructuring-bind (required optional) arguments
          (let ((members (object-members tree)))
            (append (members-record required nil members tree)
                    (members-record optional t members tree)))))

(define-field :positional (arguments datum tree)
  :when (and (proper-list-p datum) (= (length datum) (length (first arguments))))
  :write (record-members (first arguments) nil
                         (loop for (key) in (first arguments)
                               for value in datum
                               collect key collect value))
  :read (loop for (nil value) on (members-record (first arguments) nil (object-members tree) tree)
                by #'cddr
              collect value))

;;; ---- Ops ----

(defparameter *ops*
  '((:create :count :symbol :props)
    (:set :count :name :value)
    (:insert :count :count :count)
    (:remove :count :count)
    (:destroy :count))
  "The ops of ui-protocol: the kind, then the field of each argument.")

(define-field :op (arguments datum tree)
  :when (and (proper-list-p datum) (assoc (first datum) *ops*)
             (= (length datum) (length (assoc (first datum) *ops*))))
  :write (concatenate 'vector
                      (list (wire-name (first datum)))
                      (field-tree (cons :tuple (rest (assoc (first datum) *ops*))) (rest datum)))
  :read (let* ((items (tree-items tree "an op"))
               (row (and (stringp (first items))
                         (find (first items) *ops* :key (lambda (row) (wire-name (first row)))
                                                   :test #'string=))))
          (if row
              (cons (first row)
                    (field-datum (cons :tuple (rest row)) (coerce (rest items) 'vector)))
              (malformed tree "no op"))))

(defun wire-op (op)
  "OP, one op of a ui-protocol commit, as a JSON array. A prop value with no wire form
signals WIRE-ENCODE-ERROR with the restart USE-VALUE."
  (field-tree :op op))

(defun wire-op-datum (tree)
  "The op the JSON array TREE stands for. Anything else is a WIRE-DECODE-ERROR."
  (field-datum :op tree))
