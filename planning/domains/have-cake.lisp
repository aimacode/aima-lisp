;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/domains/have-cake.lisp

;;;; Have Cake and Eat Cake Too

(defun make-have-cake-problem ()
  "Have the cake and eat it too (3rd edition, Fig. 10.7): the solution is
  ((Eat Cake) (Bake Cake))."
  (make-planning-problem
   :initial '((Have Cake))
   :goal '((Have Cake) (Eaten Cake))
   :schemas
   (list (make-action-schema
	  :name '(Eat Cake)
	  :precond '((Have Cake))
	  :effect '((not (Have Cake)) (Eaten Cake)))
	 (make-action-schema
	  :name '(Bake Cake)
	  :precond '((not (Have Cake)))
	  :effect '((Have Cake))))))
