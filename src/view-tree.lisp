(in-package #:ui-wire)

;;; The view's own tree: what the frames said, with the user's input on top.
;;;
;;; Ops wait behind unacknowledged input (rule 4). While an event that reported a prop
;;; has no result, a value of that prop from a frame that had not seen the event is
;;; HELD at the node and not shown.

(defstruct (node (:constructor make-node (handle &optional class key props)))
  handle class key
  (props '() :type list)                ; alist, in the order of the create
  (held '() :type list)                 ; alist: values of the run that are not shown yet
  (rectangle nil)
  (parent nil)
  (children '() :type list))

(defclass view-tree ()
  ((root :initform (make-node 0) :reader tree-root)
   (nodes :initform (make-hash-table) :reader tree-nodes :documentation "By handle."))
  (:documentation "The nodes of one view."))

(defmethod initialize-instance :after ((tree view-tree) &key)
  (setf (gethash 0 (tree-nodes tree)) (tree-root tree)))

(defun tree-node (tree handle)
  "The node HANDLE of TREE. A frame that names another one is malformed."
  (or (gethash handle (tree-nodes tree))
      (malformed handle "no node ~D" handle)))

(defun set-prop (node prop value)
  "NODE shows VALUE for PROP."
  (let ((cell (assoc prop (node-props node))))
    (if cell
        (setf (cdr cell) value)
        (setf (node-props node) (append (node-props node) (list (cons prop value)))))))

(defun hold (node prop value seen)
  "Record VALUE, the run's newest for PROP, without showing it. SEEN: that of its frame."
  (setf (node-held node)
        (acons prop (cons value seen) (remove prop (node-held node) :key #'car))))

(defun release (node prop show-p)
  "Forget the value held for PROP; show it first when SHOW-P."
  (let ((cell (assoc prop (node-held node))))
    (when cell
      (when show-p (set-prop node prop (cadr cell)))
      (setf (node-held node) (remove cell (node-held node))))))

(defun release-older (node prop id)
  "Forget the value held for PROP when its frame had not seen the event ID: the event was
applied over it."
  (let ((cell (assoc prop (node-held node))))
    (when (and cell (< (cddr cell) id)) (release node prop nil))))

(defun unlink-node (node)
  (let ((parent (shiftf (node-parent node) nil)))
    (when parent
      (setf (node-children parent) (remove node (node-children parent))))))

(defun destroy-node (tree node)
  (unlink-node node)
  (dolist (child (copy-list (node-children node))) (destroy-node tree child))
  (remhash (node-handle node) (tree-nodes tree)))

(defgeneric apply-op (tree kind arguments keys waits)
  (:documentation "Apply one op to TREE. KEYS: the frame's, handle to key. WAITS: a function of
a handle and a prop; the SEEN of the frame when a value for the prop has to wait, else
NIL.")
  (:method (tree (kind (eql :create)) arguments keys waits)
    (declare (ignore waits))
    (destructuring-bind (handle class props) arguments
      (setf (gethash handle (tree-nodes tree))
            (make-node handle class (second (assoc handle keys)) (copy-alist props)))))
  (:method (tree (kind (eql :set)) arguments keys waits)
    (declare (ignore keys))
    (destructuring-bind (handle prop value) arguments
      (let ((node (tree-node tree handle))
            (seen (funcall waits handle prop)))
        (if seen
            (hold node prop value seen)
            (progn (release node prop nil)
              (set-prop node prop value))))))
  (:method (tree (kind (eql :insert)) arguments keys waits)
    (declare (ignore keys waits))
    (destructuring-bind (parent child index) arguments
      (let ((parent (tree-node tree parent)) (child (tree-node tree child)))
        (unlink-node child)
        (let* ((siblings (node-children parent))
               (index (min index (length siblings))))
          (setf (node-children parent) (append (subseq siblings 0 index) (list child)
                                               (nthcdr index siblings))
                (node-parent child) parent)))))
  (:method (tree (kind (eql :remove)) arguments keys waits)
    (declare (ignore keys waits))
    (unlink-node (tree-node tree (second arguments))))
  (:method (tree (kind (eql :destroy)) arguments keys waits)
    (declare (ignore keys waits))
    (destroy-node tree (tree-node tree (first arguments)))))

(defun apply-ops (tree ops keys &optional (waits (constantly nil)))
  "Apply OPS to TREE in order. WAITS: see APPLY-OP."
  (loop for (kind . arguments) in ops
        do (apply-op tree kind arguments keys waits))
  tree)

(defun node-at (tree key-path)
  "The node at KEY-PATH, or NIL."
  (loop with node = (tree-root tree)
        for key in key-path
        do (setf node (find key (node-children node) :key #'node-key :test #'equal))
        while node
        finally (return (if (eq node (tree-root tree)) nil node))))

(defun snapshot (node)
  "The children of NODE as (class key props children) each."
  (loop for child in (node-children node)
        collect (list (node-class child) (node-key child) (copy-alist (node-props child))
                      (snapshot child))))
