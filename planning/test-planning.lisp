;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/test-planning.lisp

;;;; Test Cases for Planning

(deftest planning
  "Test the code for Automated Planning (chapter 11)."
  "Execute known plans on the classical planning problems."
  ((setf ac (make-air-cargo-problem)))
  ((planning-plan-works-p ac '((Load C1 P1 SFO) (Fly P1 SFO JFK)
			       (Unload C1 P1 JFK) (Load C2 P2 JFK)
			       (Fly P2 JFK SFO) (Unload C2 P2 SFO)))
   t)
  ((planning-plan-works-p ac '((Load C2 P2 JFK) (Load C1 P1 SFO)
			       (Fly P1 SFO JFK) (Fly P2 JFK SFO)
			       (Unload C2 P2 SFO)))
   nil)
  ((setf st (make-spare-tire-problem)))
  ((planning-plan-works-p st '((Remove Flat Axle) (Remove Spare Trunk)
			       (PutOn Spare Axle)))
   t)
  "PutOn is not applicable while the flat tire is on the axle:"
  ((planning-execute st '((Remove Spare Trunk) (PutOn Spare Axle))) :fail)
  ((setf bw (make-blocks-world-problem)))
  ((planning-plan-works-p bw '((MoveToTable C A) (Move B Table C)
			       (Move A Table B)))
   t)
  ((setf hc (make-have-cake-problem)))
  ((planning-plan-works-p hc '((Eat Cake))) nil)
  ((planning-plan-works-p hc '((Eat Cake) (Bake Cake))) t)

  "The ground actions reachable from the initial states:"
  ((length (planning-ground-actions st)) 8)
  ((length (planning-ground-actions ac)) 24)
  ((length (planning-ground-actions bw)) 18)
  ((length (planning-ground-actions hc)) 2)

  "Forward (progression) state-space search, with A* and the level heuristic:"
  ((solve (make-forward-planning-problem hc)) *)
  ((setf plan (forward-planning ac)))
  ((length plan) 6)
  ((planning-plan-works-p ac plan) t)
  ((planning-plan-works-p st (forward-planning st)) t)
  ((planning-plan-works-p bw (forward-planning bw)) t)
  ((length (forward-planning st 'breadth-first-search)) 3)

  "Backward (regression) search through subgoals:"
  ((setf plan (backward-planning ac)))
  ((length plan) 6)
  ((planning-plan-works-p ac plan) t)
  ((planning-plan-works-p st (backward-planning st)) t)
  ((planning-plan-works-p bw (backward-planning bw)) t)
  ((backward-planning hc) '((Eat Cake) (Bake Cake)))

  "GRAPHPLAN returns steps of actions that can be done in any order:"
  ((graphplan hc) '(((Eat Cake)) ((Bake Cake))))
  ((planning-plan-works-p st (linearize-plan (graphplan st))) t)
  ((planning-plan-works-p ac (linearize-plan (graphplan ac))) t)
  ((planning-plan-works-p bw (linearize-plan (graphplan bw))) t)

  "Planning as satisfiability (SATPLAN on the transition model):"
  ((sat-planning hc 2) '((Eat Cake) (Bake Cake)))
  ((sat-planning hc 2 :sat-solver #'cdcl-satisfiable) '((Eat Cake) (Bake Cake)))
  ((planning-plan-works-p st (sat-planning st 3)) t)
  "Planning as constraint satisfaction:"
  ((csp-planning hc 2) '((Eat Cake) (Bake Cake)))
  ((planning-plan-works-p st (csp-planning st 3)) t)
  ((planning-plan-works-p bw (csp-planning bw 3)) t)

  "Hierarchical search from the plan [Act], with the refinements of Fig. 11.7:"
  ((setf sfo (make-go-to-sfo-problem)))
  ((hierarchical-search sfo *go-to-sfo-hierarchy*)
   '((Drive Home SFOLongTermParking) (Shuttle SFOLongTermParking SFO)))
  ((hierarchical-search sfo *go-to-sfo-metro-hierarchy*)
   '((Bus Home MetroStop) (Metro1 MetroStop SFO)))
  "On a recursive hierarchy, MAX-LENGTH makes the search terminate:"
  ((setf walk (make-planning-problem
	       :initial '((At Home)) :goal '((At Mars))
	       :schemas (list (make-action-schema :name '(Step)
						  :precond '((At Home))
						  :effect '((At Home)))))))
  ((setf walking (list (make-refinement :hla '(Act) :steps '((Walk)))
		       (make-refinement :hla '(Walk) :steps '((Step) (Walk)))
		       (make-refinement :hla '(Walk) :steps '()))))
  ((nth-value 1 (hierarchical-search walk walking :max-length 8)) nil)
  ((setf (planning-problem-goal walk) '((At Home))))
  ((nth-value 1 (hierarchical-search walk walking :max-length 8)) t)

  "Angelic search, with the angelic description of Go(Home, SFO):"
  ((angelic-effect-sets '((A) (possibly-delete (B))))
   '(((A) (not (B))) ((A))))
  ((length (angelic-effect-sets '((possibly-add-or-delete (A))
				  (possibly-add-or-delete (C)))))
   9)
  ((length (angelic-reach
	    (make-planning-problem)
	    (list (make-angelic-description
		   :hla '(H1) :precond '((B))
		   :optimistic '((possibly-add (A)) (possibly-delete (B)))))
	    '((B)) '((H1)) t))
   4)
  ((angelic-search sfo *go-to-sfo-hierarchy* *go-to-sfo-descriptions*
		   '((Go Home SFO)))
   '((Drive Home SFOLongTermParking) (Shuttle SFOLongTermParking SFO)))
  ((angelic-search sfo *go-to-sfo-metro-hierarchy* *go-to-sfo-descriptions*
		   '((Go Home SFO)))
   '((Bus Home MetroStop) (Metro1 MetroStop SFO)))

  "Job-shop scheduling of the car assembly problem (Fig. 11.13):"
  ((setf cars (make-car-assembly-problem)))
  ((critical-path cars) 85)
  ((let ((e (assoc 'AddEngine1 (nth-value 1 (critical-path cars)))))
     (- (third e) (second e)))
   15)
  ((nth-value 1 (minimum-slack-schedule cars)) 130)
  ((nth-value 1 (optimal-schedule cars)) 115)
  )
