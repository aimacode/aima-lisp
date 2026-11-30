;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/domains/knowledge-examples.lisp

;;;; Small Examples for Learning with Knowledge

(defvar *party-problem*
  (make-learning-problem
   :attributes '((pizza yes no) (soda yes no))
   :goals '((goal yes no))
   :examples '(((goal . yes) (pizza . yes) (soda . no))
               ((goal . yes) (pizza . yes) (soda . yes))
               ((goal . no) (pizza . no) (soda . no)))))

(defvar *animals-umbrellas-problem*
  (make-learning-problem
   :attributes '((species cat dog) (rain yes no) (coat yes no))
   :goals '((goal yes no))
   :examples '(((goal . yes) (species . cat) (rain . yes) (coat . no))
               ((goal . yes) (species . cat) (rain . yes) (coat . yes))
               ((goal . yes) (species . dog) (rain . yes) (coat . yes))
               ((goal . no) (species . dog) (rain . yes) (coat . no))
               ((goal . no) (species . dog) (rain . no) (coat . no))
               ((goal . no) (species . cat) (rain . no) (coat . no))
               ((goal . yes) (species . cat) (rain . no) (coat . yes)))))

(defvar *conductance-problem*
  (make-learning-problem
   :attributes '((mass) (temperature) (material) (size))
   :goals '((conductance))
   :examples '(((conductance . 0.59) (mass . 12) (temperature . 26) (material . cu) (size . 3))
               ((conductance . 0.57) (mass . 12) (temperature . 100) (material . cu) (size . 3))
               ((conductance . 0.59) (mass . 24) (temperature . 26) (material . cu) (size . 6))
               ((conductance . 0.05) (mass . 12) (temperature . 26) (material . pb) (size . 2))
               ((conductance . 0.04) (mass . 12) (temperature . 100) (material . pb) (size . 2))
               ((conductance . 0.04) (mass . 18) (temperature . 100) (material . pb) (size . 3))
               ((conductance . 0.04) (mass . 18) (temperature . 100) (material . pb) (size . 3))
               ((conductance . 0.04) (mass . 24) (temperature . 100) (material . pb) (size . 4))
               ((conductance . 0.05) (mass . 36) (temperature . 26) (material . pb) (size . 6))))
  "The conductance samples of Section 20.4 of the 3rd edition.")

(defparameter *family-facts*
  '((mother anne peter) (mother anne zara) (mother sarah beatrice)
    (mother sarah eugenie) (father mark peter) (father mark zara)
    (father andrew beatrice) (father andrew eugenie) (father philip anne)
    (father philip andrew) (mother elizabeth anne) (mother elizabeth andrew)
    (male philip) (male mark) (male andrew) (male peter)
    (female elizabeth) (female anne) (female sarah) (female zara)
    (female beatrice) (female eugenie))
  "A family tree, the background knowledge for FOIL.")

(defun xy-bindings (pairs)
  "The binding lists ((?x . a) (?y . b)) of a list of pairs (a b)."
  (mapcar #'(lambda (pair) (list (cons '?x (first pair)) (cons '?y (second pair))))
          pairs))
