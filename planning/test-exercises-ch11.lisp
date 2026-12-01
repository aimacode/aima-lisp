;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/test-exercises-ch11.lisp

;;;; Tests of the exercises of chapter 11

(defun ch11-swap-problem ()
  "Swap the values of the variables A and B, with a temporary variable."
  (make-planning-problem
   :initial '((Value A VA) (Value B VB) (Value Temp V0)
	      (Var A) (Var B) (Var Temp))
   :goal '((Value A VB) (Value B VA))
   :schemas
   (list (make-action-schema
	  :name '(Assign $x $y $vx $vy)
	  :precond '((Value $x $vx) (Value $y $vy) (Var $x) (Var $y)
		     (/= $x $y))
	  :effect '((not (Value $x $vx)) (Value $x $vy))))))

(defun ch11-reach-subset-p (problem descriptions state plan)
  "Is the pessimistic reachable set of PLAN from STATE a subset of the
  optimistic one?"
  (subsetp (angelic-reach problem descriptions state plan nil)
	   (angelic-reach problem descriptions state plan t)
	   :test #'equal))

(deftest exercises-ch11
  "Test the exercises of chapter 11"

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_5
  "ch11-ex05: the pessimistic reachable set of each HLA sequence is a"
  "subset of the optimistic one"
  ((setf ch11-sfo (make-go-to-sfo-problem)))
  ((setf ch11-s0 (planning-canonical (planning-problem-initial ch11-sfo))))
  ((every #'(lambda (plan)
	      (ch11-reach-subset-p ch11-sfo *go-to-sfo-descriptions* ch11-s0
				   plan))
	  '(((Go Home SFO))
	    ((Drive Home SFOLongTermParking) (Shuttle SFOLongTermParking SFO))
	    ((Taxi Home SFO))
	    ((Bus Home MetroStop) (Go Home SFO))
	    ((Go Home SFO) (Go Home SFO))
	    ((Go Home SFO) (Shuttle SFOLongTermParking SFO))))
   t)
  "The pessimistic set of Go(Home,SFO) is not empty, and is strictly smaller:"
  ((length (angelic-reach ch11-sfo *go-to-sfo-descriptions* ch11-s0
			  '((Go Home SFO)) nil))
   (and (> * 0)
	(< * (length (angelic-reach ch11-sfo *go-to-sfo-descriptions* ch11-s0
				    '((Go Home SFO)) t)))))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_7
  "ch11-ex07: a planner swaps two values with three assignments"
  ((setf ch11-swap (ch11-swap-problem)))
  ((setf ch11-swap-plan (forward-planning ch11-swap 'breadth-first-search)))
  ((length ch11-swap-plan) 3)
  ((planning-plan-works-p ch11-swap ch11-swap-plan) t)
  ((some #'(lambda (a) (member 'Temp a)) ch11-swap-plan) *)
  )
