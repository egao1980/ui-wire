(in-package #:ui-wire)

;;; Wire names (UW contract, Wire values): a name in lower case when that loses
;;; nothing, else | and the exact name.

(defun name-text (name)
  "The wire form of NAME, the name of a symbol or of a package."
  (if (or (some #'lower-case-p name)
          (and (plusp (length name)) (char= (char name 0) #\|)))
      (concatenate 'string "|" name)
      (string-downcase name)))

(defun text-name (text)
  "The name TEXT is the wire form of."
  (if (and (plusp (length text)) (char= (char text 0) #\|))
      (subseq text 1)
      (string-upcase text)))

(defun wire-name (keyword)
  "The wire name of KEYWORD, a string: :value is \"value\", :|Foo| is \"|Foo\"."
  (check-type keyword symbol)
  (name-text (symbol-name keyword)))

(defun wire-keyword (string)
  "The keyword whose wire name is STRING."
  (check-type string string)
  (values (intern (text-name string) :keyword)))
