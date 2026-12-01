;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/test-exercises-ch10.lisp

;;;; Tests of the exercises of chapter 10

(defun ch10-states (problem plan)
  "The states visited by executing PLAN from the initial state of PROBLEM,
  or :FAIL if some action is unknown or its precondition does not hold."
  (let* ((state (planning-canonical (planning-problem-initial problem)))
	 (states (list state)))
    (dolist (name plan (nreverse states))
      (let ((action (planning-find-action
		     name (planning-problem-schemas problem))))
	(unless (and action (planning-applicable-p action state))
	  (return :fail))
	(setf state (planning-apply action state))
	(push state states)))))

(defun ch10-robot-problem ()
  "A robot that can hold one object at a time, by the EmptyHand atom."
  (make-planning-problem
   :initial '((At Robot R1) (At O1 R1) (At O2 R1) (Obj O1) (Obj O2)
	      (Loc R1) (Loc R2) (EmptyHand))
   :goal '((At O1 R2) (At O2 R2))
   :schemas
   (list (make-action-schema
	  :name '(Go $x $y)
	  :precond '((At Robot $x) (Loc $y) (/= $x $y))
	  :effect '((not (At Robot $x)) (At Robot $y)))
	 (make-action-schema
	  :name '(Pick $o $x)
	  :precond '((At Robot $x) (At $o $x) (Obj $o) (EmptyHand))
	  :effect '((not (At $o $x)) (Holding $o) (not (EmptyHand))))
	 (make-action-schema
	  :name '(Drop $o $x)
	  :precond '((At Robot $x) (Holding $o))
	  :effect '((At $o $x) (not (Holding $o)) (EmptyHand))))))

(defun ch10-monkey-problem ()
  "The monkey and bananas: the monkey at A, the bananas at B, the box at C."
  (make-planning-problem
   :initial '((At Monkey A) (At Bananas B) (At Box C)
	      (Height Monkey Low) (Height Box Low) (Height Bananas High)
	      (Pushable Box) (Climbable Box) (Graspable Bananas)
	      (Place A) (Place B) (Place C))
   :goal '((Holds Monkey Bananas))
   :schemas
   (list (make-action-schema
	  :name '(Go $x $y)
	  :precond '((At Monkey $x) (Height Monkey Low) (Place $y) (/= $x $y))
	  :effect '((not (At Monkey $x)) (At Monkey $y)))
	 (make-action-schema
	  :name '(Push $b $x $y)
	  :precond '((At Monkey $x) (At $b $x) (Pushable $b) (Height Monkey Low)
		     (Place $y) (/= $x $y))
	  :effect '((not (At Monkey $x)) (not (At $b $x))
		    (At Monkey $y) (At $b $y)))
	 (make-action-schema
	  :name '(ClimbUp $b $x)
	  :precond '((At Monkey $x) (At $b $x) (Climbable $b)
		     (Height Monkey Low))
	  :effect '((On Monkey $b) (not (Height Monkey Low))
		    (Height Monkey High)))
	 (make-action-schema
	  :name '(ClimbDown $b)
	  :precond '((On Monkey $b) (Height Monkey High))
	  :effect '((not (On Monkey $b)) (not (Height Monkey High))
		    (Height Monkey Low)))
	 (make-action-schema
	  :name '(Grasp $o $x $h)
	  :precond '((At Monkey $x) (At $o $x) (Height Monkey $h)
		     (Height $o $h) (Graspable $o))
	  :effect '((Holds Monkey $o)))
	 (make-action-schema
	  :name '(Ungrasp $o)
	  :precond '((Holds Monkey $o))
	  :effect '((not (Holds Monkey $o)))))))

(defun ch10-shakey-problem ()
  "A smaller Shakey's world: two rooms joined by a corridor through their
  doors, two boxes in Room1, a light switch in Room1."
  (make-planning-problem
   :initial '((At Shakey Door1) (On Shakey Floor)
	      (At Box1 Center1) (At Box2 Center1) (Box Box1) (Box Box2)
	      (In Center1 Room1) (In Door1 Room1) (In Door1 Corridor)
	      (In Door2 Corridor) (In Door2 Room2) (In Center2 Room2)
	      (In Switch1 Room1) (Switch Switch1) (LightOff Switch1))
   :goal '((At Box2 Center2))
   :schemas
   (list (make-action-schema
	  :name '(Go $x $y $r)
	  :precond '((At Shakey $x) (On Shakey Floor) (In $x $r) (In $y $r)
		     (/= $x $y))
	  :effect '((not (At Shakey $x)) (At Shakey $y)))
	 (make-action-schema
	  :name '(Push $b $x $y $r)
	  :precond '((Box $b) (At Shakey $x) (At $b $x) (On Shakey Floor)
		     (In $x $r) (In $y $r) (/= $x $y))
	  :effect '((not (At Shakey $x)) (At Shakey $y)
		    (not (At $b $x)) (At $b $y)))
	 (make-action-schema
	  :name '(ClimbUp $x $b)
	  :precond '((At Shakey $x) (At $b $x) (Box $b) (On Shakey Floor))
	  :effect '((not (On Shakey Floor)) (On Shakey $b)))
	 (make-action-schema
	  :name '(ClimbDown $b $x)
	  :precond '((On Shakey $b) (At $b $x) (Box $b))
	  :effect '((not (On Shakey $b)) (On Shakey Floor)))
	 (make-action-schema
	  :name '(TurnOn $s $b)
	  :precond '((On Shakey $b) (At $b $s) (Switch $s) (LightOff $s))
	  :effect '((LightOn $s) (not (LightOff $s))))
	 (make-action-schema
	  :name '(TurnOff $s $b)
	  :precond '((On Shakey $b) (At $b $s) (Switch $s) (LightOn $s))
	  :effect '((LightOff $s) (not (LightOn $s)))))))

(defun ch10-blocks-subproblem (state goal)
  "The blocks world from STATE to GOAL."
  (make-planning-problem :initial state :goal goal
			 :schemas (make-blocks-world-schemas)))

(defun ch10-noninterleaved-final-state (g1 g2)
  "Plan for G1 from the initial state of the Sussman anomaly, then for G2
  from the state reached, and return the final state."
  (let* ((s0 (planning-canonical
	      (planning-problem-initial (make-blocks-world-problem))))
	 (s1 (planning-result (ch10-blocks-subproblem s0 g1) s0
			      (forward-planning (ch10-blocks-subproblem s0 g1)))))
    (planning-result (ch10-blocks-subproblem s1 g2) s1
		     (forward-planning (ch10-blocks-subproblem s1 g2)))))

(defun ch10-literal-level (graph literal)
  "The index of the first literal level of GRAPH that contains LITERAL."
  (position-if #'(lambda (level)
		   (member literal (graphplan-level-literals level) :test #'equal))
	       (graphplan-graph-levels graph)))

(defun ch10-bfs-plan-length (problem goal)
  "The length of a shortest plan for GOAL from the initial state of
  PROBLEM, by breadth-first graph search; NIL if GOAL is unreachable."
  (let ((node (no-duplicates-breadth-first-search
	       (make-forward-planning-problem
		(make-planning-problem :initial (planning-problem-initial problem)
				       :goal goal
				       :schemas (planning-problem-schemas problem))))))
    (and node (length (solution-actions node)))))

(defun ch10-leveled-off-graph (problem)
  (let ((graph (graphplan-initial-graph problem)))
    (loop repeat 20 until (graphplan-leveled-off-p graph)
	  do (graphplan-expand graph))
    graph))

(defun ch10-levels-bound-plans-p (problem)
  "For every atom of the planning graph: if it is missing from the last
  level, no plan achieves it; otherwise its level is at most the length of
  a shortest plan achieving it."
  (let* ((graph (ch10-leveled-off-graph problem))
	 (atoms (mapcar #'planning-atom
			(graphplan-level-literals
			 (aref (graphplan-graph-levels graph) 0)))))
    (every #'(lambda (atom)
	       (let ((level (ch10-literal-level graph atom))
		     (length (ch10-bfs-plan-length problem (list atom))))
		 (if level
		     (and length (<= level length))
		   (null length))))
	   atoms)))

;;;; SATPLAN with a disjunctive goal (exercise 10.18): one SAT call whose
;;;; goal holds at some step up to T-MAX.  TRANSITIONS is an alist
;;;; (state . ((action . next-state) ...)).

(defun ch10-sym (kind x time)
  (intern (format nil "~A_~A_~D" kind x time)))

(defun ch10-pairs (xs)
  (loop for (x . rest) on xs nconc (mapcar #'(lambda (y) (list x y)) rest)))

(defun ch10-sat-plan-disjunctive (transitions init goal t-max)
  "The action list of a plan reaching GOAL at some step, or NIL."
  (let* ((states (mapcar #'car transitions))
	 (actions (remove-duplicates
		   (loop for (nil . moves) in transitions
			 append (mapcar #'car moves))))
	 (clauses (cons (ch10-sym 'S init 0)
			(loop for x in states unless (eq x init)
			      collect `(not ,(ch10-sym 'S x 0))))))
    (dotimes (time t-max)
      (push `(or ,@(mapcar #'(lambda (a) (ch10-sym 'A a time)) actions))
	    clauses)
      (dolist (pair (ch10-pairs actions))
	(push `(or (not ,(ch10-sym 'A (first pair) time))
		   (not ,(ch10-sym 'A (second pair) time)))
	      clauses))
      (dolist (x states)
	(dolist (a actions)
	  (let ((next (cdr (assoc a (cdr (assoc x transitions))))))
	    (push (if next
		      `(or (not ,(ch10-sym 'S x time)) (not ,(ch10-sym 'A a time))
			   ,(ch10-sym 'S next (+ time 1)))
		    `(or (not ,(ch10-sym 'S x time))
			 (not ,(ch10-sym 'A a time))))
		  clauses))))
      (dolist (pair (ch10-pairs states))
	(push `(or (not ,(ch10-sym 'S (first pair) (+ time 1)))
		   (not ,(ch10-sym 'S (second pair) (+ time 1))))
	      clauses)))
    (push `(or ,@(loop for time from 0 to t-max
		       collect (ch10-sym 'S goal time)))
	  clauses)
    (let ((model (dpll-satisfiable `(and ,@clauses))))
      (when model
	(loop for time below t-max
	      collect (find-if #'(lambda (a)
				   (and (consp model)
					(eq (cdr (assoc (ch10-sym 'A a time) model))
					    t)))
			       actions))))))

(defun ch10-run-transitions (transitions init plan)
  "The states visited by PLAN from INIT."
  (let ((state init))
    (cons init (loop for a in plan
		     do (setf state (cdr (assoc a (cdr (assoc state transitions)))))
		     collect state))))

(defparameter *ch10-line*
  '((A (Left . A) (Right . B)) (B (Left . A) (Right . C))
    (C (Left . B) (Right . C))))

;;;; Helpers for the values of the community answers

(defun ch10-small-shakey-problem ()
  "The world of the community answer of exercise 10.5: Box2 and Shakey at
  L1 in room R1, the door D12 in both rooms, L2 in room R2."
  (make-planning-problem
   :initial '((At Shakey L1) (At Box2 L1) (In L1 R1) (In D12 R1) (In D12 R2)
	      (In L2 R2) (Box Box2) (On Shakey Floor))
   :goal '((At Box2 L2))
   :schemas (subseq (planning-problem-schemas (ch10-shakey-problem)) 0 2)))

(defun ch10-blocks-subplan (state goal)
  "A shortest plan for GOAL from STATE in the blocks world, and the state
  it reaches."
  (let* ((problem (ch10-blocks-subproblem state goal))
	 (plan (forward-planning problem)))
    (values plan (planning-result problem state plan))))

(defun ch10-positive-literal-counts (graph)
  "The number of positive literals of each level of GRAPH."
  (map 'list #'(lambda (level)
		 (count-if-not #'planning-negative-p
			       (graphplan-level-literals level)))
       (graphplan-graph-levels graph)))

(deftest exercises-ch10
  "Test the exercises of chapter 10"

  ;; 10-Classical-Planning/ex_1
  "ch10-ex01: with EmptyHand the robot never holds two objects at once"
  ((setf ch10-robot (ch10-robot-problem)))
  ((setf ch10-robot-states
	 (ch10-states ch10-robot (forward-planning ch10-robot))))
  ((every #'(lambda (s) (<= (count 'Holding s :key #'first) 1))
	  ch10-robot-states)
   t)
  ((planning-goal-test ch10-robot (car (last ch10-robot-states))) *)
  "As in the community answer: one object at a time, so three trips"
  ((sort (mapcar #'(lambda (a) (symbol-name (first a)))
		 (forward-planning (ch10-robot-problem)))
	 #'string<)
   '("DROP" "DROP" "GO" "GO" "GO" "PICK" "PICK"))

  ;; 10-Classical-Planning/ex_3
  "ch10-ex03: the applicable Fly actions are those the At facts allow"
  ((setf ch10-fly-state '((At P1 JFK) (At P2 SFO) (Plane P1) (Plane P2)
			  (Airport JFK) (Airport SFO))))
  ((let* ((ac (make-air-cargo-problem))
	  (p (make-planning-problem :initial ch10-fly-state
				    :goal (planning-problem-goal ac)
				    :schemas (planning-problem-schemas ac)))
	  (state (planning-canonical ch10-fly-state))
	  (applicable (mapcar #'action-schema-name
			      (remove-if-not
			       #'(lambda (a)
				   (and (eq (first (action-schema-name a)) 'Fly)
					(planning-applicable-p a state)))
			       (planning-ground-actions p))))
	  (expected (loop for (nil plane from) in ch10-fly-state
			  when (and (member (list 'Plane plane) ch10-fly-state
					    :test #'equal)
				    (member (list 'Airport from) ch10-fly-state
					    :test #'equal))
			  nconc (loop for (pred to) in ch10-fly-state
				      when (eq pred 'Airport)
				      collect (list 'Fly plane from to)))))
     (and expected
	  (null (set-exclusive-or applicable expected :test #'equal))))
   *)
  "As in the community answer: two flights, and two more with from = to"
  ((let* ((ac (make-air-cargo-problem))
	  (p (make-planning-problem :initial ch10-fly-state
				    :goal (planning-problem-goal ac)
				    :schemas (planning-problem-schemas ac)))
	  (state (planning-canonical ch10-fly-state)))
     (mapcar #'action-schema-name
	     (remove-if-not #'(lambda (a)
				(and (eq (first (action-schema-name a)) 'Fly)
				     (planning-applicable-p a state)))
			    (planning-ground-actions p))))
   (null (set-exclusive-or * '((Fly P1 JFK SFO) (Fly P2 SFO JFK) (Fly P1 JFK JFK)
			       (Fly P2 SFO SFO))
			   :test #'equal)))

  ;; 10-Classical-Planning/ex_4
  "ch10-ex04: the monkey's plan makes it hold the bananas"
  ((setf ch10-monkey (ch10-monkey-problem)))
  ((planning-plan-works-p ch10-monkey (forward-planning ch10-monkey)) t)
  "As in the community answer: grab the bananas and leave the box where it"
  "was"
  ((forward-planning (make-planning-problem
		      :initial (planning-problem-initial ch10-monkey)
		      :goal '((Holds Monkey Bananas) (At Box C))
		      :schemas (planning-problem-schemas ch10-monkey)))
   '((Go A C) (Push Box C B) (ClimbUp Box B) (Grasp Bananas B High)
     (ClimbDown Box) (Push Box B C)))

  ;; 10-Classical-Planning/ex_5
  "ch10-ex05: Shakey's plan puts Box2 in Room2, every step applicable"
  ((setf ch10-shakey (ch10-shakey-problem)))
  ((setf ch10-shakey-states (ch10-states ch10-shakey
					 (forward-planning ch10-shakey))))
  ((listp ch10-shakey-states) t)
  ((let ((final (car (last ch10-shakey-states))))
     (some #'(lambda (atom)
	       (and (eq (first atom) 'At) (eq (second atom) 'Box2)
		    (member (list 'In (third atom) 'Room2) final :test #'equal)))
	   final))
   *)
  "In the world of the community answer the plan is the one of the answer"
  ((forward-planning (ch10-small-shakey-problem))
   '((Push Box2 L1 D12 R1) (Push Box2 D12 L2 R2)))

  ;; 10-Classical-Planning/ex_8
  "ch10-ex08: the planners solve the Sussman anomaly; plans for the two"
  "subgoals, found one after the other, leave one of them false"
  ((setf ch10-sussman (make-blocks-world-problem)))
  ((planning-plan-works-p ch10-sussman (forward-planning ch10-sussman)) t)
  ((planning-plan-works-p ch10-sussman (backward-planning ch10-sussman)) t)
  ((planning-plan-works-p ch10-sussman
			  (linearize-plan (graphplan ch10-sussman)))
   t)
  ((planning-plan-works-p ch10-sussman (partial-order-planner ch10-sussman)) t)
  ((planning-satisfies-p
    (ch10-noninterleaved-final-state '((On A B)) '((On B C)))
    '((On A B) (On B C)))
   nil)
  ((planning-satisfies-p
    (ch10-noninterleaved-final-state '((On B C)) '((On A B)))
    '((On A B) (On B C)))
   nil)
  "As in the community answer: the three-step plan, and the subplans of"
  "the noninterleaved planner"
  ((forward-planning (make-blocks-world-problem))
   '((MoveToTable C A) (Move B Table C) (Move A Table B)))
  ((mapcar #'(lambda (goals)
	       (let ((state (planning-canonical
			     (planning-problem-initial (make-blocks-world-problem)))))
		 (mapcar #'(lambda (goal)
			     (multiple-value-bind (plan next)
				 (ch10-blocks-subplan state goal)
			       (setf state next)
			       plan))
			 goals)))
	   '((((On A B)) ((On B C))) (((On B C)) ((On A B)))))
   '((((MoveToTable C A) (Move A Table B)) ((MoveToTable A B) (Move B Table C)))
     (((Move B Table C)) ((MoveToTable B C) (MoveToTable C A) (Move A Table B)))))

  ;; 10-Classical-Planning/ex_10
  "ch10-ex10: the planning graph of the air cargo problem: S0 is the"
  "initial state, the levels grow, the mutexes are symmetric"
  ((setf ch10-ac (make-air-cargo-problem)))
  ((setf ch10-graph (graphplan-expand (graphplan-expand
				       (graphplan-initial-graph ch10-ac)))))
  ((setf ch10-levels (coerce (graphplan-graph-levels ch10-graph) 'list)))
  ((length ch10-levels) 3)
  ((null (set-exclusive-or
	  (remove-if #'planning-negative-p
		     (graphplan-level-literals (first ch10-levels)))
	  (planning-problem-initial ch10-ac) :test #'equal))
   t)
  ((loop for (a b) on ch10-levels while b
	 always (subsetp (graphplan-level-literals a)
			 (graphplan-level-literals b) :test #'equal))
   t)
  ((every #'(lambda (level)
	      (let ((ok t))
		(maphash #'(lambda (key value)
			     (declare (ignore value))
			     (unless (gethash (cons (cdr key) (car key))
					      (graphplan-level-literal-mutexes level))
			       (setf ok nil)))
			 (graphplan-level-literal-mutexes level))
		ok))
	  ch10-levels)
   t)
  "As in the community answer: the positive literals of S0, S1 and S2, 10,"
  "14 and 16 (the answer also counts the negative literals, which this"
  "planning graph represents differently, and the actions, among which"
  "this air cargo problem has the flights from an airport to itself), and"
  "the goal first in S3"
  ((ch10-positive-literal-counts ch10-graph) '(10 14 16))
  ((list (ch10-literal-level ch10-graph '(At C1 JFK))
	 (ch10-literal-level ch10-graph '(At C2 SFO))
	 (ch10-literal-level (graphplan-expand ch10-graph) '(At C1 JFK))
	 (ch10-literal-level ch10-graph '(At C2 SFO)))
   '(nil nil 3 3))
  "Counted as in the answer, without the flights from an airport to itself:"
  "the literals of S0, S1 and S2 with the negative literals that some action"
  "(not a persistence) has made true, 10, 18 and 24; the actions of A0 and A1"
  "besides the persistence actions, 4 and 10; and the 16 mutexes of S1"
  "among those literals"
  ((let* ((ac (make-air-cargo-problem))
	  (p (make-planning-problem
	      :initial (planning-problem-initial ac) :goal (planning-problem-goal ac)
	      :schemas (mapcar #'(lambda (a)
				   (if (eq (first (action-schema-name a)) 'Fly)
				       (make-action-schema :name (action-schema-name a)
							   :precond (append (action-schema-precond a)
									    '((/= $from $to)))
							   :effect (action-schema-effect a))
				     a))
			       (planning-problem-schemas ac))))
	  (graph (graphplan-expand (graphplan-expand (graphplan-initial-graph p))))
	  (levels (coerce (graphplan-graph-levels graph) 'list))
	  (made nil)
	  (counted nil))
     (loop for level in levels
	   for i from 0
	   do (push (remove-if-not #'(lambda (l) (or (not (planning-negative-p l))
						     (member l made :test #'equal)))
				   (graphplan-level-literals level))
		    counted)
	      (dolist (a (graphplan-level-actions level))
		(unless (graphplan-noop-p a)
		  (dolist (l (action-schema-effect a))
		    (when (planning-negative-p l) (pushnew l made :test #'equal))))))
     (setq counted (nreverse counted))
     (list (mapcar #'length counted)
	   (mapcar #'(lambda (level) (count-if-not #'graphplan-noop-p (graphplan-level-actions level)))
		   (subseq levels 0 2))
	   (loop for (l1 . rest) on (second counted)
		 sum (count-if #'(lambda (l2) (graphplan-mutex-p
					       (graphplan-level-literal-mutexes (second levels)) l1 l2))
			       rest))))
   '((10 18 24) (4 10) 16))

  ;; 10-Classical-Planning/ex_11
  "ch10-ex11: atoms missing from the leveled-off graph are unreachable, and"
  "the level of the others is at most their optimal plan length"
  ((ch10-levels-bound-plans-p (make-spare-tire-problem)) t)
  ((ch10-levels-bound-plans-p (make-have-cake-problem)) t)
  "As in the community answer: Have(Cake), Eaten(Cake) and ~Have(Cake) in"
  "the leveled-off graph, and one action to eat the cake"
  ((let* ((graph (ch10-leveled-off-graph (make-have-cake-problem)))
	  (levels (graphplan-graph-levels graph))
	  (final (graphplan-level-literals (aref levels (- (length levels) 1)))))
     (list (remove-if #'planning-negative-p final)
	   (not (null (member '(not (Have Cake)) final :test #'equal)))))
   (and (null (set-exclusive-or (first *) '((Have Cake) (Eaten Cake))
				:test #'equal))
	(second *)))
  ((ch10-bfs-plan-length (make-have-cake-problem) '((Eaten Cake))) 1)

  ;; 10-Classical-Planning/ex_16
  "ch10-ex16: an illegal Shoot leaves the arrow and the wumpus as they were"
  ((validity '(=> (and (<=> HaveArrow1 (and HaveArrow0 (not Shoot0)))
		       (<=> WumpusAlive1
			    (and WumpusAlive0 (not (and Shoot0 HaveArrow0))))
		       (not HaveArrow0) Shoot0 WumpusAlive0)
		  (and (not HaveArrow1) WumpusAlive1)))
   'valid)
  "while a legal Shoot does kill the wumpus:"
  ((validity '(=> (and (<=> WumpusAlive1
			    (and WumpusAlive0 (not (and Shoot0 HaveArrow0))))
		       HaveArrow0 Shoot0 WumpusAlive0)
		  (not WumpusAlive1)))
   'valid)
  "As in the community answer: with the arrow the same axioms kill the"
  "wumpus"
  ((validity '(=> (and (<=> HaveArrow1 (and HaveArrow0 (not Shoot0)))
		       (<=> WumpusAlive1
			    (and WumpusAlive0 (not (and Shoot0 HaveArrow0))))
		       HaveArrow0 Shoot0 WumpusAlive0)
		  (and (not HaveArrow1) (not WumpusAlive1))))
   'valid)

  ;; 10-Classical-Planning/ex_18
  "ch10-ex18: one SAT call with the goal at some step up to T-max"
  ((setq ch10-sat-plan (ch10-sat-plan-disjunctive *ch10-line* 'A 'C 4)))
  ((length ch10-sat-plan) 4)
  ((member 'C (ch10-run-transitions *ch10-line* 'A ch10-sat-plan)) *)
  ((ch10-sat-plan-disjunctive *ch10-line* 'A 'C 1) nil)
  "As in the community answer: with T_max = 2 the plan is Right, Right"
  ((ch10-sat-plan-disjunctive *ch10-line* 'A 'C 2) '(Right Right))
  )

