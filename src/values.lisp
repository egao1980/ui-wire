(in-package #:ui-wire)

;;; Wire values (UW contract, Wire values): a Lisp datum as a json-protocol tree
;;; and back. What the trees must look like for json-protocol:
;;; - NIL encodes as false, so the wire's NIL is always :NULL;
;;; - an array is a vector, never a list: a list of lists headed by strings
;;;   would be written as an object;
;;; - an object is an alist, written in its order by every backend.

(defun encode-failure (reason datum text retry)
  "Signal WIRE-ENCODE-ERROR for DATUM. USE-VALUE calls RETRY with another datum."
  (restart-case (error 'wire-encode-error :reason reason :datum datum :text text)
    (use-value (value)
      :report "Encode another datum in its place."
      :interactive (lambda ()
                     (format *query-io* "~&A datum (evaluated): ")
                     (list (eval (read *query-io*))))
      (funcall retry value))))

(defun malformed (source control &rest arguments)
  "Signal the WIRE-DECODE-ERROR of reason :MALFORMED for SOURCE."
  (error 'wire-decode-error :reason :malformed :source source
                            :text (apply #'format nil control arguments)))

(defun tree-items (tree what)
  "The items of the JSON array TREE as a list, or a decode error that names WHAT."
  (if (eq (json-protocol:json-kind tree) :array)
      (coerce tree 'list)
      (malformed tree "~A is not an array" what)))

;;; ---- Symbols ----

(defun symbol-text (symbol)
  "SYMBOL as \"package:name\"; \"#:name\" when it has no package."
  (let ((package (symbol-package symbol)))
    (if package
        (format nil "~A:~A" (name-text (package-name package)) (name-text (symbol-name symbol)))
        (format nil "#:~A" (name-text (symbol-name symbol))))))

(defun text-symbol (text)
  "The symbol TEXT names. It must exist: a peer makes neither symbols nor packages."
  (let ((colon (position #\: text)))
    (cond ((null colon) (malformed text "a symbol without its package"))
          ((string= "#" text :end2 colon)
           (make-symbol (text-name (subseq text (1+ colon)))))
          (t
           (let ((package (let ((*package* (find-package :keyword))) ; no local nicknames
                            (find-package (text-name (subseq text 0 colon))))))
             (multiple-value-bind (symbol status)
                 (if package
                     (find-symbol (text-name (subseq text (1+ colon))) package)
                     (values nil nil))
               (if status
                   symbol
                   (restart-case
                       (error 'wire-decode-error :reason :unknown-symbol :source text
                                                 :text "no such symbol in this image")
                     (use-value (value)
                       :report "Take another datum in its place."
                       :interactive (lambda ()
                                      (format *query-io* "~&A datum (evaluated): ")
                                      (list (eval (read *query-io*))))
                       value)))))))))

;;; ---- Lisp to JSON ----

(defconstant +number-limit+ (expt 2 53)
  "An integer below this magnitude is exact as a double, so it is a JSON number.")

(defun list-shape (list)
  ":PROPER, :DOTTED or :CIRCULAR."
  (loop with slow = list
        for fast = list then (cddr fast)
        for first = t then nil
        do (cond ((null fast) (return :proper))
                 ((atom fast) (return :dotted))
                 ((null (cdr fast)) (return :proper))
                 ((atom (cdr fast)) (return :dotted))
                 (first)
                 (t (setf slow (cdr slow))
                    (when (eq fast slow) (return :circular))))))

(defun finite-p (float)
  "False for a NaN and for an infinity."
  (handler-case (and (= float float)
                     (<= most-negative-double-float float most-positive-double-float))
    (arithmetic-error () nil)))

(defun tagged (tag tree)
  (list (cons tag tree)))

(defun datum-tree (datum enclosing)
  "DATUM as a tree. ENCLOSING: the lists and vectors it lies in, to refuse a ring."
  (flet ((no-form (text)
           (encode-failure :no-wire-form datum text
                           (lambda (value) (datum-tree value enclosing))))
         (item (item)
           (datum-tree item (cons datum enclosing))))
    (typecase datum
      (null :null)
      ((eql t) t)
      (string datum)
      (integer (if (< (abs datum) +number-limit+)
                   datum
                   (tagged "$int" (format nil "~D" datum))))
      (ratio (tagged "$ratio" (vector (item (numerator datum)) (item (denominator datum)))))
      (float (if (finite-p datum) datum (no-form "a float that is no finite number")))
      (keyword (tagged "$kw" (name-text (symbol-name datum))))
      (symbol (tagged "$sym" (symbol-text datum)))
      (character (tagged "$char" (string datum)))
      ((or cons vector)
       (if (member datum enclosing :test #'eq)
           (no-form "a circular structure")
           (etypecase datum
             (vector (tagged "$vec" (map 'vector #'item datum)))
             (cons (ecase (list-shape datum)
                     (:proper (map 'vector #'item datum))
                     (:dotted (tagged "$cons" (vector (item (car datum)) (item (cdr datum)))))
                     (:circular (no-form "a circular list")))))))
      (t (no-form (format nil "a datum of type ~(~S~)" (class-name (class-of datum))))))))

(defun wire-value (datum)
  "DATUM as a json-protocol tree. A datum with no wire form signals WIRE-ENCODE-ERROR,
reason :NO-WIRE-FORM, with the restart USE-VALUE: another datum is encoded in its
place."
  (datum-tree datum '()))

(defun wire-form-p (datum)
  "True when DATUM has a wire form."
  (handler-case (progn (wire-value datum) t)
    (wire-encode-error () nil)))

;;; ---- JSON to Lisp ----

(defun tagged-string (tree)
  (if (stringp tree) tree (malformed tree "a string was expected")))

(defun number-length-limit ()
  "How many characters a $int may have: as many as json-protocol takes for a number, and
its default when it is set to take any. Reading digits costs the square of their count."
  (or json-protocol:*json-max-number-length* 4300))

(defun decimal (text)
  "The integer the decimal TEXT stands for: an optional - and ASCII digits, no more
characters than NUMBER-LENGTH-LIMIT."
  (let ((start (if (and (plusp (length text)) (char= (char text 0) #\-)) 1 0))
        (limit (number-length-limit)))
    (cond ((> (length text) limit)
           (malformed text "an integer of more than ~D characters" limit))
          ((and (< start (length text))
                (loop for index from start below (length text)
                      always (char<= #\0 (char text index) #\9)))
           (parse-integer text))
          (t (malformed text "no decimal integer")))))

(defun tagged-pair (tree)
  (let ((items (tree-items tree "the value of a tag")))
    (if (= (length items) 2)
        (values-list items)
        (malformed tree "two items were expected"))))

(defgeneric tagged-datum (tag tree)
  (:documentation "The datum of the object {TAG: TREE}; TAG is a keyword, or NIL for none of the tags.")
  (:method (tag tree)
    (declare (ignore tag))
    (malformed tree "no tagged form"))
  (:method ((tag (eql :kw)) tree)
    (wire-keyword (tagged-string tree)))
  (:method ((tag (eql :sym)) tree)
    (text-symbol (tagged-string tree)))
  (:method ((tag (eql :int)) tree)
    (decimal (tagged-string tree)))
  (:method ((tag (eql :char)) tree)
    (let ((text (tagged-string tree)))
      (if (= (length text) 1) (char text 0) (malformed tree "not one character"))))
  (:method ((tag (eql :ratio)) tree)
    (multiple-value-bind (numerator denominator) (tagged-pair tree)
      (let ((numerator (wire-datum numerator))
            (denominator (wire-datum denominator)))
        (if (and (integerp numerator) (integerp denominator) (/= denominator 0))
            (/ numerator denominator)
            (malformed tree "no ratio")))))
  (:method ((tag (eql :cons)) tree)
    (multiple-value-bind (car cdr) (tagged-pair tree)
      (cons (wire-datum car) (wire-datum cdr))))
  (:method ((tag (eql :vec)) tree)
    (map 'vector #'wire-datum (tree-items tree "$vec"))))

(defparameter *tags*
  '(("$kw" . :kw) ("$sym" . :sym) ("$int" . :int) ("$ratio" . :ratio) ("$char" . :char)
    ("$cons" . :cons) ("$vec" . :vec))
  "The tagged objects of the value table.")

(defun wire-datum (tree)
  "The datum the json-protocol TREE stands for. An object that is no tagged form
signals WIRE-DECODE-ERROR, reason :MALFORMED; a symbol that does not exist here one
of reason :UNKNOWN-SYMBOL, with the restart USE-VALUE."
  (ecase (json-protocol:json-kind tree)
    ((:null :false) nil)
    (:true t)
    ((:string :number) tree)
    (:array (map 'list #'wire-datum tree))
    (:object
     (let ((members (json-protocol:json-members tree)))
       (if (= (length members) 1)
           (destructuring-bind ((name . value)) members
             (tagged-datum (cdr (assoc name *tags* :test #'string=)) value))
           (malformed tree "an object that is no tagged form"))))))
