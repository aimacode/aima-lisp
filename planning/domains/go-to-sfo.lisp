;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/domains/go-to-sfo.lisp

;;;; Going to San Francisco Airport: a Hierarchy of High-Level Actions

(defun make-go-to-sfo-problem ()
  "Go from home to SFO, keeping the cash: the taxi costs it, so the
  solution drives to the long-term parking and takes the shuttle."
  (make-planning-problem
   :initial '((At Home) (Have Cash) (Have Car))
   :goal '((At SFO) (Have Cash))
   :schemas
   (list (make-action-schema
	  :name '(Drive Home SFOLongTermParking)
	  :precond '((At Home) (Have Car))
	  :effect '((At SFOLongTermParking) (not (At Home))))
	 (make-action-schema
	  :name '(Shuttle SFOLongTermParking SFO)
	  :precond '((At SFOLongTermParking))
	  :effect '((At SFO) (not (At SFOLongTermParking))))
	 (make-action-schema
	  :name '(Taxi Home SFO)
	  :precond '((At Home))
	  :effect '((At SFO) (not (At Home)) (not (Have Cash))))
	 (make-action-schema
	  :name '(Bus Home MetroStop)
	  :precond '((At Home))
	  :effect '((At MetroStop) (not (At Home))))
	 (make-action-schema
	  :name '(Metro MetroStop SFO)
	  :precond '((At MetroStop))
	  :effect '((At SFO) (not (At MetroStop))))
	 (make-action-schema
	  :name '(Metro1 MetroStop SFO)
	  :precond '((At MetroStop))
	  :effect '((At SFO) (not (At MetroStop))))
	 (make-action-schema
	  :name '(Metro2 MetroStop SFO)
	  :precond '((At MetroStop))
	  :effect '((At SFO) (not (At MetroStop)))))))

(defparameter *go-to-sfo-hierarchy*
  (list (make-refinement :hla '(Act) :steps '((Go Home SFO)))
	(make-refinement :hla '(Go Home SFO)
			 :precond '((At Home) (Have Car))
			 :steps '((Drive Home SFOLongTermParking)
				  (Shuttle SFOLongTermParking SFO)))
	(make-refinement :hla '(Go Home SFO)
			 :steps '((Taxi Home SFO))))
  "The two refinements of Go(Home, SFO) [Fig. 11.7], under the top-level
  action Act.")

(defparameter *go-to-sfo-metro-hierarchy*
  (list (make-refinement :hla '(Act) :steps '((Go Home SFO)))
	(make-refinement :hla '(Go Home SFO)
			 :steps '((Bus Home MetroStop) (Metro MetroStop SFO)))
	(make-refinement :hla '(Go Home SFO)
			 :steps '((Taxi Home SFO)))
	(make-refinement :hla '(Metro MetroStop SFO)
			 :steps '((Metro1 MetroStop SFO)))
	(make-refinement :hla '(Metro MetroStop SFO)
			 :steps '((Metro2 MetroStop SFO))))
  "Another hierarchy for going to SFO, by bus and metro, in which the metro
  ride is itself a high-level action.")

(defparameter *go-to-sfo-descriptions*
  (list (make-angelic-description
	 :hla '(Go Home SFO)
	 :precond '((At Home))
	 :optimistic '((possibly-add (At SFO)) (possibly-delete (At Home)))
	 :pessimistic '((possibly-add (At SFO)) (not (At Home)))))
  "The angelic description of Go(Home, SFO) [Sec. 11.4.3].")
