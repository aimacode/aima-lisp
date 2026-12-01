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
  ((multiple-value-list (hierarchical-search walk walking :max-length 8))
   '(nil t))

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
  "Job shops with no job, with one action, and with a consumable resource"
  "that runs out (no schedule exists)."
  ((let ((p (make-job-shop-problem)))
     (list (critical-path p) (multiple-value-list (minimum-slack-schedule p))
	   (multiple-value-list (optimal-schedule p))))
   '(0 (nil 0) (nil 0)))
  ((let ((p (make-job-shop-problem
	     :jobs '((A)) :resources '((R . 1))
	     :actions (list (make-job-shop-action :name 'A :duration 5
						  :use '((R . 1)))))))
     (list (multiple-value-list (critical-path p))
	   (multiple-value-list (minimum-slack-schedule p))
	   (multiple-value-list (optimal-schedule p))))
   '((5 ((A 0 0))) (((A 0 5)) 5) (((A 0 5)) 5)))
  ((let ((p (make-job-shop-problem
	     :jobs '((A)) :resources '((Nuts . 5))
	     :actions (list (make-job-shop-action :name 'A :duration 5
						  :consume '((Nuts . 10)))))))
     (list (minimum-slack-schedule p) (optimal-schedule p)))
   '(:fail :fail))

  "Planning problems are PDDL-like structures of action schemas:"
  ((typep hc 'planning-problem) t)
  ((every #'(lambda (a) (typep a 'action-schema)) (planning-problem-schemas bw))
   t)
  "The three-block tower (the Sussman anomaly) takes 3 steps:"
  ((length (forward-planning (make-blocks-world-problem))) 3)

  "The planning heuristics [Sec. 11.3] are levels of the relaxed planning"
  "graph: Eaten(Cake) needs one step, and the cargo needs a load and an"
  "unload after the flight."
  ((h-cost (make-forward-planning-problem hc) '((Have Cake))) 1)
  ((h-cost (make-forward-planning-problem hc) '((Eaten Cake) (Have Cake))) 0)
  ((h-cost (make-forward-planning-problem ac)
	   (planning-canonical (planning-problem-initial ac)))
   2)

  "The planning graph of the cake problem (Fig. 10.8 of the 3rd edition):"
  "in S1, Have(Cake) and Eaten(Cake) are mutex, in S2 they are not."
  ((setf cake-graph (graphplan-expand (graphplan-initial-graph hc))))
  ((length (graphplan-graph-levels cake-graph)) 2)
  ((graphplan-level-literals (graphplan-last-level cake-graph))
   (and (member '(Eaten Cake) * :test #'equal)
	(member '(not (Have Cake)) * :test #'equal)))
  ((graphplan-mutex-p (graphplan-level-literal-mutexes
		       (graphplan-last-level cake-graph))
		      '(Have Cake) '(Eaten Cake))
   t)
  ((graphplan-goals-possible-p cake-graph '((Have Cake) (Eaten Cake))) nil)
  ((graphplan-goals-possible-p (graphplan-expand cake-graph)
			       '((Have Cake) (Eaten Cake)))
   t)

  "Partial-order planning [Section 11.2.3]: the plans are linearized."
  ((partial-order-planner hc) '((Eat Cake) (Bake Cake)))
  ((planning-plan-works-p st (partial-order-planner st)) t)
  ((setf plan (partial-order-planner bw)))
  ((length plan) 3)
  ((planning-plan-works-p bw plan) t)
  ((setf plan (partial-order-planner ac)))
  ((length plan) 6)
  ((planning-plan-works-p ac plan) t)
  ((partial-order-planner (make-planning-problem :initial '((A))
						 :goal '((B))))
   :fail)
  "Edge cases: a goal that holds in the initial state needs the empty plan."
  ((setf done (make-planning-problem :initial '((A)) :goal '((A)))))
  ((planning-plan-works-p done nil) t)
  ((forward-planning done) nil)
  ((backward-planning done) nil)
  ((graphplan done) nil)
  ((partial-order-planner done) nil)
  ((sat-planning done 2) nil)
  ((sat-planning done 0) nil)
  ((csp-planning done 2) nil)
  ((csp-planning done 0) nil)
  "Edge cases: an unreachable goal, and a horizon too short."
  ((setf stuck (make-planning-problem :initial '((A)) :goal '((B)))))
  ((planning-ground-actions stuck) nil)
  ((nth-value 1 (forward-planning stuck)) nil)
  ((forward-planning stuck) :fail)
  ((backward-planning stuck) :fail)
  ((csp-planning stuck 2) :fail)
  ((sat-planning stuck 2) :fail)
  ((graphplan stuck) :fail)
  ((h-cost (make-forward-planning-problem stuck) '((A)))
   (= * *planning-unreachable-cost*))
  ((sat-planning hc 1) :fail)
  ((sat-planning hc 0) :fail)
  ((csp-planning hc 1) :fail)
  ((csp-planning hc 0) :fail)
  "Edge cases: unknown actions, failed plans and empty HLA plans."
  ((planning-execute hc '((Fly Cake))) :fail)
  ((planning-plan-works-p hc :fail) nil)
  ((linearize-plan :fail) :fail)
  ((linearize-plan nil) nil)
  ((angelic-reach sfo *go-to-sfo-descriptions* '((At Home)) nil t)
   '(((At Home))))
  "The domains of chapter 11 with the initial state as goal need the empty"
  "plan, and with a goal that no action achieves have none."
  ((setf solved-domains
	 (mapcar #'(lambda (p)
		     (setf (planning-problem-goal p) (planning-problem-initial p))
		     p)
		 (list (make-air-cargo-problem) (make-spare-tire-problem)
		       (make-blocks-world-problem) (make-have-cake-problem)))))
  ((mapcar #'forward-planning solved-domains) '(nil nil nil nil))
  ((mapcar #'graphplan solved-domains) '(nil nil nil nil))
  ((mapcar #'(lambda (p goal)
	       (setf (planning-problem-goal p) goal)
	       (graphplan p))
	   (list (make-air-cargo-problem) (make-spare-tire-problem)
		 (make-blocks-world-problem) (make-have-cake-problem))
	   '(((At C1 Nowhere)) ((At Spare Trunk) (At Spare Axle))
	     ((On A B) (On B A)) ((Have Pie))))
   '(:fail :fail :fail :fail))
  ((forward-planning (make-planning-problem :initial '((Have Cake))
					    :goal '((Have Pie))
					    :schemas (planning-problem-schemas hc)))
   :fail)
  "A planning graph that levels off without the goal: GRAPHPLAN gives up."
  ((let ((g (graphplan-initial-graph
	     (make-planning-problem :initial '((Have Cake)) :goal '((Have Pie))
				    :schemas (planning-problem-schemas hc)))))
     (loop repeat 10 until (graphplan-leveled-off-p g) do (graphplan-expand g))
     (list (graphplan-leveled-off-p g) (graphplan-goals-possible-p g '((Have Pie)))))
   '(t nil))
  "Hierarchical search with no hierarchy, or from an unknown high-level"
  "action, fails; from a goal the empty plan is found, as in angelic search,"
  "which fails on an unreachable goal."
  ((multiple-value-list (hierarchical-search sfo nil)) '(nil nil))
  ((multiple-value-list (hierarchical-search sfo *go-to-sfo-hierarchy*
					     :initial-plan '((Teleport Home SFO))))
   '(nil nil))
  ((hla-refinements '(Teleport Home SFO) '((At Home)) *go-to-sfo-hierarchy*) nil)
  ((let ((home (make-go-to-sfo-problem)))
     (setf (planning-problem-goal home) (planning-problem-initial home))
     (list (multiple-value-list (hierarchical-search home *go-to-sfo-hierarchy*
						     :initial-plan nil))
	   (multiple-value-list (angelic-search home *go-to-sfo-hierarchy*
						*go-to-sfo-descriptions* nil))))
   '((nil t) (nil t)))
  ((let ((moon (make-go-to-sfo-problem)))
     (setf (planning-problem-goal moon) '((At Moon)))
     (multiple-value-list (angelic-search moon *go-to-sfo-hierarchy*
					  *go-to-sfo-descriptions*
					  '((Go Home SFO)))))
   '(nil nil))
  )
