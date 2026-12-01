;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch04.lisp

;;;; Tests of the exercises of chapter 4

;;;; Eight queens, one per column, for local search

(defun ch04-attacking-pairs (rows)
  "The number of pairs of queens that attack each other; ROWS gives the
  row of the queen of each column."
  (loop for (r1 . rest) on rows
	for c1 from 0
	sum (loop for r2 in rest
		  for c2 from (+ c1 1)
		  count (or (= r1 r2) (= (abs (- r1 r2)) (- c2 c1))))))

(defstructure (ch04-queens-problem (:include problem))
  "Move one queen within its column; h is the number of attacking pairs.")

(defmethod successors ((problem ch04-queens-problem) rows)
  (loop for c from 0 below (length rows)
	append (loop for r from 0 below (length rows)
		     unless (= r (nth c rows))
		     collect (let ((new (copy-list rows)))
			       (setf (nth c new) r)
			       (cons (list c r) new)))))

(defmethod h-cost ((problem ch04-queens-problem) rows)
  (ch04-attacking-pairs rows))

(defmethod goal-test ((problem ch04-queens-problem) rows)
  (= 0 (ch04-attacking-pairs rows)))

(defun ch04-random-queens-problem ()
  (make-ch04-queens-problem
   :initial-state (loop repeat 8 collect (random 8))))

;;;; Tours of a TSP map for hill climbing

(defun ch04-tour-cost (tour map)
  "The cost of TOUR, a list of city names, closed back to its first city."
  (loop for (a b) on (append tour (list (first tour)))
	while b
	sum (road-distance (find-city a map) b)))

(defstructure (ch04-tour-problem (:include problem))
  "A state is a tour; the moves swap two cities other than the first."
  (map nil))

(defmethod successors ((problem ch04-tour-problem) tour)
  (loop for i from 1 below (length tour)
	append (loop for j from (+ i 1) below (length tour)
		     collect (let ((new (copy-list tour)))
			       (rotatef (nth i new) (nth j new))
			       (cons (list i j) new)))))

(defmethod h-cost ((problem ch04-tour-problem) tour)
  (ch04-tour-cost tour (ch04-tour-problem-map problem)))

(defun ch04-permutations (list)
  (if (null list)
      (list nil)
    (loop for x in list
	  append (mapcar #'(lambda (p) (cons x p))
			 (ch04-permutations (remove x list))))))

(defun ch04-best-tour-cost (map)
  (let ((names (mapcar #'city-name map)))
    (loop for perm in (ch04-permutations (rest names))
	  minimize (ch04-tour-cost (cons (first names) perm) map))))

;;;; Belief-state search for sensorless problems

(defstructure (ch04-vacuum-problem (:include nondeterministic-problem
					     (initial-state '(A dirty dirty))))
  "The deterministic two-square vacuum world, with states as in the
  erratic vacuum world: (location status-of-A status-of-B).")

(defmethod nondeterministic-actions ((problem ch04-vacuum-problem) state)
  (declare (ignore state))
  '(suck right left))

(defmethod nondeterministic-results ((problem ch04-vacuum-problem)
				     state action)
  (destructuring-bind (loc a b) state
    (list (case action
	    (right (list 'B a b))
	    (left (list 'A a b))
	    (suck (if (eq loc 'A) (list 'A 'clean b) (list 'B a 'clean)))))))

(defmethod goal-test ((problem ch04-vacuum-problem) state)
  (and (eq (second state) 'clean) (eq (third state) 'clean)))

(defun ch04-belief (states)
  "A belief state: the set of STATES in a canonical order."
  (sort (remove-duplicates states :test #'equal) #'string<
	:key #'prin1-to-string))

(defstructure (ch04-belief-problem (:include problem))
  "The sensorless version of the nondeterministic problem PHYSICAL: a state
  is a belief state.  H-TABLE, if given, maps each physical state to its
  cost, and h of a belief is the largest cost of its states."
  (physical nil)
  (h-table nil))

(defmethod successors ((problem ch04-belief-problem) belief)
  (let ((physical (ch04-belief-problem-physical problem)))
    (mapcar #'(lambda (action)
		(cons action
		      (ch04-belief
		       (loop for s in belief
			     append (copy-list (nondeterministic-results
						physical s action))))))
	    (nondeterministic-actions physical (first belief)))))

(defmethod goal-test ((problem ch04-belief-problem) belief)
  (every #'(lambda (s) (goal-test (ch04-belief-problem-physical problem) s))
	 belief))

(defmethod h-cost ((problem ch04-belief-problem) belief)
  (let ((table (ch04-belief-problem-h-table problem)))
    (if table
	(loop for s in belief
	      maximize (cdr (assoc s table :test #'equal)))
      0)))

(defun ch04-all-vacuum-states ()
  (loop for loc in '(A B)
	append (loop for a in '(clean dirty)
		     append (loop for b in '(clean dirty)
				  collect (list loc a b)))))

(defun ch04-belief-cost (physical states &optional (search
						     #'breadth-first-graph-search)
				   h-table)
  "The cost of the best sensorless plan from STATES, or nil if none."
  (let ((node (funcall search
		       (make-ch04-belief-problem
			:initial-state (ch04-belief states)
			:physical physical :h-table h-table))))
    (and node (node-g-cost node))))

;;;; Exercise 5: AND-OR search with a table of solved states

(defun ch04-table-or-search (problem state path solved)
  "Like AND-OR-OR-SEARCH, but the plan found for each state is stored in
  the table SOLVED and reused when the state is met again."
  (cond ((goal-test problem state) nil)
	((gethash state solved))
	((member state path :test #'equal) :failure)
	(t (dolist (action (nondeterministic-actions problem state) :failure)
	     (let ((plan (ch04-table-and-search
			  problem
			  (nondeterministic-results problem state action)
			  (cons state path) solved)))
	       (unless (eq plan :failure)
		 (return (setf (gethash state solved)
			       (list action plan)))))))))

(defun ch04-table-and-search (problem states path solved)
  (let ((plans nil))
    (dolist (s states (nreverse plans))
      (let ((plan (ch04-table-or-search problem s path solved)))
	(when (eq plan :failure) (return :failure))
	(push (cons s plan) plans)))))

(defun ch04-and-or-with-table (problem)
  "Return the plan from the initial state and the table of solved states."
  (let ((solved (make-hash-table :test #'equal)))
    (values (ch04-table-or-search problem (problem-initial-state problem)
				  nil solved)
	    solved)))

;;;; Exercise 6: the slippery vacuum world and a cyclic plan

(defstructure (ch04-slippery-problem
	       (:include nondeterministic-problem
			 (initial-state '(A dirty dirty))))
  "The two-square vacuum world where LEFT and RIGHT may fail and leave the
  agent where it is; SUCK always works.")

(defmethod nondeterministic-actions ((problem ch04-slippery-problem) state)
  (declare (ignore state))
  '(suck left right))

(defmethod nondeterministic-results ((problem ch04-slippery-problem)
				     state action)
  (destructuring-bind (loc a b) state
    (case action
      (suck (list (if (eq loc 'A) (list 'A 'clean b) (list 'B a 'clean))))
      (t (let ((to (if (eq action 'left) 'A 'B)))
	   (if (eq to loc)
	       (list state)
	     (list (list to a b) state)))))))

(defmethod goal-test ((problem ch04-slippery-problem) state)
  (and (eq (second state) 'clean) (eq (third state) 'clean)))

(defun ch04-cyclic-policy (problem states)
  "Strong cyclic planning: label a state with an action whose outcomes all
  stay in the labelled set (or in the state itself) and of which one is
  already labelled.  Return the table of labels and the table of
  distances to the goal."
  (let ((policy (make-hash-table :test #'equal))
	(dist (make-hash-table :test #'equal))
	(changed t))
    (dolist (s states)
      (when (goal-test problem s) (setf (gethash s dist) 0)))
    (loop while changed
	  do (setf changed nil)
	     (dolist (s states)
	       (unless (nth-value 1 (gethash s dist))
		 (dolist (action (nondeterministic-actions problem s))
		   (let* ((outs (nondeterministic-results problem s action))
			  (known (remove-if-not
				  #'(lambda (o) (nth-value 1 (gethash o dist)))
				  outs)))
		     (when (and known
				(every #'(lambda (o)
					   (or (equal o s)
					       (nth-value 1 (gethash o dist))))
				       outs))
		       (setf (gethash s dist)
			     (+ 1 (reduce #'min known
					  :key #'(lambda (o) (gethash o dist))))
			     (gethash s policy) action
			     changed t)
		       (return)))))))
    (values policy dist)))

(defun ch04-policy-closed? (problem policy start)
  "Does every non-goal state reachable from START under POLICY have a
  label?"
  (let ((seen (list start))
	(queue (list start)))
    (loop while queue
	  do (let ((s (pop queue)))
	       (unless (goal-test problem s)
		 (unless (nth-value 1 (gethash s policy))
		   (return-from ch04-policy-closed? nil))
		 (dolist (o (nondeterministic-results problem s
						      (gethash s policy)))
		   (unless (member o seen :test #'equal)
		     (push o seen)
		     (setf queue (append queue (list o))))))))
    t))

(defun ch04-run-policy (problem policy &optional (max-steps 1000))
  "Follow POLICY from the initial state with random outcomes; return the
  final state and the number of steps."
  (let ((s (problem-initial-state problem))
	(steps 0))
    (loop until (or (goal-test problem s) (>= steps max-steps))
	  do (setf s (random-element (nondeterministic-results
				      problem s (gethash s policy))))
	     (incf steps))
    (values s steps)))

;;;; Exercise 15: a pocket that stops hill climbing but not LRTA*

;;; A U-shaped obstacle opens towards the start S: P is the bottom of the
;;; pocket, and the way to the goal G goes round it through A and B.

(defparameter *ch04-scene*
  '((S 0 0) (P 5 0) (A 2 5) (B 8 5) (G 10 0)))

(defun ch04-scene-distance (v w)
  (destructuring-bind (x1 y1) (cdr (assoc v *ch04-scene*))
    (destructuring-bind (x2 y2) (cdr (assoc w *ch04-scene*))
      (sqrt (+ (square (- x1 x2)) (square (- y1 y2)))))))

(defun ch04-make-scene ()
  "The visibility graph of the scene as an online problem: an action is
  the vertex to go to, h is the straight-line distance to G."
  (make-online-graph-problem
   :initial-state 'S :goal 'G
   :graph (mapcar #'(lambda (entry)
		      (cons (first entry)
			    (mapcar #'(lambda (w) (cons w w)) (rest entry))))
		  '((S P A) (P S) (A S B) (B A G) (G B)))
   :h-costs (mapcar #'(lambda (v) (cons (first v)
					(ch04-scene-distance (first v) 'G)))
		    *ch04-scene*)))

;;;; Exercise 16: online search on the infinite grid

(defparameter *ch04-grid-moves*
  '((right 1 0) (up 0 1) (left -1 0) (down 0 -1)))

(defun ch04-grid-step (state action)
  (let ((move (cdr (assoc action *ch04-grid-moves*))))
    (list (+ (first state) (first move)) (+ (second state) (second move)))))

(defstructure (ch04-plane-problem (:include problem (initial-state '(0 0))
					    (goal '(1 -1))))
  "The unbounded grid; the actions are tried in the order right, up,
  left, down.")

(defmethod successors ((problem ch04-plane-problem) state)
  (mapcar #'(lambda (move) (cons (first move)
				 (ch04-grid-step state (first move))))
	  *ch04-grid-moves*))

(defun ch04-deepening-walk (goal max-actions)
  "The walk of an online iterative-deepening agent: depth-bounded
  depth-first search from (0 0) with growing bounds, walking back after
  each branch.  Return its actions, at most MAX-ACTIONS + 1 of them."
  (let ((actions nil)
	(count 0)
	(back '((right . left) (left . right) (up . down) (down . up))))
    (labels ((emit (a)
	       (push a actions)
	       (when (> (incf count) max-actions) (throw 'ch04-walk nil)))
	     (dls (pos depth on-path)
	       (cond ((equal pos goal) t)
		     ((= depth 0) nil)
		     (t (dolist (move *ch04-grid-moves* nil)
			  (let ((next (ch04-grid-step pos (first move))))
			    (unless (member next on-path :test #'equal)
			      (emit (first move))
			      (when (dls next (- depth 1) (cons next on-path))
				(return t))
			      (emit (cdr (assoc (first move) back))))))))))
      (catch 'ch04-walk
	(loop for depth from 0
	      until (dls '(0 0) depth (list '(0 0))))))
    (nreverse actions)))

;;; Exercise 4.12: the world of exercise 3.9, with the goal in the top
;;; right corner, run until the agent has reached the goal EPISODES times.

(defparameter *ch04-polygons*
  '(((2 1) (4 1) (4 4) (2 4)) ((5 2) (7 3) (6 6)) ((1 5) (3 5) (3 7) (1 7))))

(defparameter *ch04-polygon-goal* '(8 7))

(defun ch04-navigate (error-rate recovery seed &key (episodes 20)
				 (max-steps 1000))
  "Run the polygon navigation agent; return the world and the agent."
  (let* ((*random-state* #+sbcl (sb-ext:seed-random-state seed)
			 #-sbcl (progn seed (make-random-state t)))
	 (agent (make-polygon-navigation-agent
		 :polygons *ch04-polygons* :goal *ch04-polygon-goal*
		 :recovery recovery))
	 (world (make-polygon-world
		 :polygons *ch04-polygons* :goal *ch04-polygon-goal*
		 :error-rate error-rate :agents (list agent)
		 :episodes episodes :max-steps max-steps)))
    (run-environment world)
    (values world agent)))

(defun ch04-score-consistent-p (world)
  "Is the score 1000 per goal minus the distance travelled?"
  (< (abs (- (polygon-world-score world)
	     (- (* 1000 (polygon-world-goals-reached world))
		(polygon-world-distance world))))
     1d-6))

(defun ch04-episodes-with-errors (agent n)
  "The number of episodes in which the agent recovered from at least N
  motion errors."
  (let ((errors 0) (episodes 0))
    (dolist (message (reverse (polygon-navigation-agent-messages agent))
		     episodes)
      (cond ((equal message "motion error") (incf errors))
	    ((equal message "at the goal")
	     (when (>= errors n) (incf episodes))
	     (setf errors 0))))))

;;;; Helpers for the values of the community answers

(defun ch04-a*-graph (problem)
  "A* graph search: graph search ordered by f."
  (graph-search problem #'(lambda (q nodes)
			    (enqueue-by-priority q nodes #'node-f-cost))))

(defparameter *ch04-answer-cities*
  '(((0.23796462709189137d0 0.5442292252959519d0) (0.36995516654807925d0 0.6039200385961945d0) (0.625720304108054d0 0.06552885923981311d0) (0.013167991554874137d0 0.83746908209646d0) (0.25935401432800764d0 0.23433096104669637d0) (0.9956448355104628d0 0.47026350752244794d0) (0.8364614512743888d0 0.47635320869933495d0))
    ((0.7953777363901549d0 0.7710533444242457d0) (0.2936375589891831d0 0.3999248364301772d0) (0.7572331227919857d0 0.373923000357958d0) (0.35061715748682687d0 0.536956842403011d0) (0.07617061945251735d0 0.2614725429393774d0) (0.9867893552508322d0 0.2487353446641133d0) (0.806722542500113d0 0.005807666171849912d0))
    ((0.05889783655064684d0 0.20075055214988602d0) (0.44029332129081866d0 0.5713271788858642d0) (0.41979170818884726d0 0.6723452075327679d0) (0.9906606717844875d0 0.1260285590323753d0) (0.1624145537526681d0 0.4821152789124664d0) (0.644515434616931d0 0.7563054392595282d0) (0.4996130806972451d0 0.8830574894234556d0)))
  "The three sets of 7 cities of the community answer of exercise 4.3 (the
  random points it drew, written out).")

(defun ch04-optimal-tour-length (points)
  "The length of the shortest closed tour of POINTS, by brute force."
  (flet ((d (p q) (sqrt (+ (square (- (first p) (first q)))
			   (square (- (second p) (second q)))))))
    (loop for perm in (ch04-permutations (rest points))
	  minimize (loop for (a b) on (append (list (first points)) perm
					      (list (first points)))
			 while b
			 sum (d a b)))))

(defun ch04-reachable-beliefs (problem)
  "The belief states reachable from the initial one of PROBLEM."
  (let ((seen (list (problem-initial-state problem)))
	(frontier (list (problem-initial-state problem))))
    (loop while frontier do
	  (dolist (pair (successors problem (pop frontier)))
	    (unless (member (cdr pair) seen :test #'equal)
	      (push (cdr pair) seen)
	      (push (cdr pair) frontier))))
    seen))

(defun ch04-subsets (list)
  "The nonempty subsets of LIST."
  (if (null list)
      nil
    (let ((rest (ch04-subsets (rest list))))
      (append (list (list (first list)))
	      (mapcar #'(lambda (s) (cons (first list) s)) rest)
	      rest))))

;;; Exercise 14: the depth-first contingency plan from (3 3) to (1 1) in the
;;; 3x3 maze with unknown internal walls, trying Left, Down, Right, Up.  The
;;; percept is the list of the legal moves.

(defparameter *ch04-maze-cells*
  (loop for x from 1 to 3 append (loop for y from 1 to 3 collect (list x y))))

(defparameter *ch04-maze-edges*
  (append (loop for c in *ch04-maze-cells*
		when (< (first c) 3)
		collect (list c (list (+ (first c) 1) (second c))))
	  (loop for c in *ch04-maze-cells*
		when (< (second c) 3)
		collect (list c (list (first c) (+ (second c) 1))))))

(defun ch04-maze-run (walls)
  "The percepts and the number of moves of the depth-first walk."
  (flet ((legal (c)
	   (loop for m in '((-1 0) (0 -1) (1 0) (0 1))
		 for n = (mapcar #'+ c m)
		 when (and (member n *ch04-maze-cells* :test #'equal)
			   (not (member (list c n) walls :test #'equal))
			   (not (member (list n c) walls :test #'equal)))
		 collect m)))
    (let* ((c '(3 3)) (visited (list c)) (path (list c))
	   (percepts (list (legal c))) (moves 0))
      (loop until (equal c '(1 1)) do
	    (let ((new (loop for m in (legal c)
			     for n = (mapcar #'+ c m)
			     unless (member n visited :test #'equal)
			     collect n)))
	      (if new
		  (progn (setf c (first new))
			 (push c visited)
			 (push c path))
		(progn (pop path)
		       (when (null path) (return))
		       (setf c (first path))))
	      (incf moves)
	      (push (legal c) percepts)))
      (values (reverse percepts) moves))))

(defun ch04-maze-plan-size ()
  "Over the 2^12 wall configurations: the number of distinct first percepts,
  of leaves and of nodes of the plan, and the largest number of moves."
  (let ((leaves (make-hash-table :test #'equal))
	(nodes (make-hash-table :test #'equal))
	(firsts nil)
	(longest 0))
    (dotimes (bits 4096)
      (multiple-value-bind (percepts moves)
	  (ch04-maze-run (loop for e in *ch04-maze-edges*
			       for i from 0
			       when (logbitp i bits) collect e))
	(setf (gethash percepts leaves) t
	      longest (max longest moves))
	(pushnew (first percepts) firsts :test #'equal)))
    (loop for p being the hash-keys of leaves
	  do (loop for i from 0 to (length p)
		   do (setf (gethash (subseq p 0 i) nodes) t)))
    (list (length firsts) (hash-table-count leaves) (hash-table-count nodes)
	  longest)))

;;; Exercise 15: the scene of the figure, in the units of its drawing.

(defparameter *ch04-figure-polygons*
  '(((1255.16d0 585.992d0) (1073.1d0 1214.09d0) (909.242d0 585.992d0))
    ((1592.2d0 792.758d0) (1716.1d0 221.57d0) (1979.44d0 470.551d0))
    ((1878.71d0 672.465d0) (1878.71d0 1491.73d0) (2402.12d0 1491.73d0) (2402.12d0 672.465d0))
    ((281.148d0 26.1602d0) (281.148d0 422.141d0) (1532.79d0 422.141d0) (1532.79d0 26.1602d0))
    ((221.973d0 717.98d0) (656.637d0 617.848d0) (893.313d0 1136.71d0) (602.016d0 1537.24d0) (146.875d0 1127.61d0))
    ((2677.48d0 444.898d0) (2679.76d0 133.121d0) (2424.87d0 5.67969d0) (2179.1d0 151.328d0) (2179.1d0 442.621d0) (2461.29d0 633.781d0))
    ((2661.84d0 1505.6d0) (2807.69d0 1350.64d0) (2734.77d0 584.961d0) (2470.41d0 1387.1d0))
    ((1590.6d0 1537.33d0) (1809.38d0 1309.44d0) (1280.67d0 999.52d0) (1280.67d0 1500.86d0))))

(defparameter *ch04-figure-start* '(165.02d0 204.059d0))
(defparameter *ch04-figure-goal* '(2880.02d0 1479.07d0))

(defun ch04-greedy-figure-path ()
  "The path of the agent that always goes to the visible vertex nearest to
  the goal, or nil if it gets stuck."
  (let* ((problem (make-polygon-navigation-problem
		   *ch04-figure-start* *ch04-figure-goal* *ch04-figure-polygons*))
	 (goal (problem-goal problem))
	 (state (problem-initial-state problem))
	 (path (list state)))
    (loop until (equal state goal) do
	  (let ((best (first (sort (mapcar #'cdr (successors problem state)) #'<
				   :key #'(lambda (q) (polygon-distance q goal))))))
	    (unless (< (polygon-distance best goal) (polygon-distance state goal))
	      (return-from ch04-greedy-figure-path nil))
	    (setf state best)
	    (push state path)))
    (reverse path)))

(defun ch04-path-length (path)
  (loop for (a b) on path while b sum (polygon-distance a b)))

;;; Exercise 16: the complete agent of the community answer, depth-limited
;;; walks of growing limit that goal-test the observed successors.

(defun ch04-answer-deepening (goal)
  "The states the agent of the community answer visits, from (0 0)."
  (let ((visited (list '(0 0))))
    (labels ((succs (s) (mapcar #'(lambda (m) (ch04-grid-step s (first m)))
				*ch04-grid-moves*))
	     (dls (s limit path)
	       (let ((g (find goal (succs s) :test #'equal)))
		 (when g (push g visited) (return-from dls t)))
	       (when (= limit 0) (return-from dls nil))
	       (dolist (s2 (succs s) nil)
		 (unless (member s2 path :test #'equal)
		   (push s2 visited)
		   (when (dls s2 (- limit 1) (cons s2 path))
		     (return t))
		   (push s visited)))))
      (loop for limit from 0
	    until (or (equal goal '(0 0)) (dls '(0 0) limit (list '(0 0))))))
    (reverse visited)))

(deftest exercises-ch04
  "Test the exercises of chapter 4"

  ;; 4-Beyond-Classical-Search/ex_1
  "ch04-ex1: local beam search with k=1 is steepest-ascent hill climbing,"
  "and simulated annealing at zero temperature does not move"
  ((setq ch04-grid '((1 2 3 4) (12 13 14 5) (11 16 15 6) (10 9 8 7))))
  ((every #'(lambda (start)
	      (let ((p1 (make-peak-finding-problem :initial-state start
						   :grid ch04-grid))
		    (p2 (make-peak-finding-problem :initial-state start
						   :grid ch04-grid)))
		(equal (node-state (nth-value 1 (local-beam-search p1 :k 1)))
		       (node-state (nth-value 1 (hill-climbing-search p2))))))
	  '((0 0) (3 3) (0 3) (2 2)))
   *)
  ((let* ((p (make-peak-finding-problem :initial-state '(0 0) :grid ch04-grid))
	  (top (node-state (nth-value 1 (hill-climbing-search p)))))
     (every #'(lambda (pair) (<= (peak-value p (cdr pair)) (peak-value p top)))
	    (successors p top)))
   *)
  ((node-state (nth-value 1 (simulated-annealing-search
			     (make-peak-finding-problem :initial-state '(1 0)
							:grid ch04-grid)
			     #'(lambda (time) (declare (ignore time)) 0))))
   '(1 0))

  ;; 4-Beyond-Classical-Search/ex_3
  "ch04-ex3: hill climbing on TSP tours returns a tour no better than the"
  "optimum"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 43))
	  (every #'(lambda (map)
		     (let* ((names (mapcar #'city-name map))
			    (node (nth-value 1 (hill-climbing-search
						(make-ch04-tour-problem
						 :initial-state names
						 :map map))))
			    (tour (node-state node)))
		       (and (= (length tour) (length names))
			    (null (set-exclusive-or tour names))
			    (eq (first tour) (first names))
			    (= (node-h-cost node) (ch04-tour-cost tour map))
			    (>= (node-h-cost node)
				(ch04-best-tour-cost map)))))
		 (loop repeat 3 collect (random-tsp-map :n-cities 6))))
   *)
  "The optimal tours of the three instances of the community answer"
  ((mapcar #'(lambda (points)
	       (/ (round (* 10000 (ch04-optimal-tour-length points))) 10000))
	   *ch04-answer-cities*)
   (every #'(lambda (x y) (< (abs (- x y)) 1d-9)) * '(2.7012d0 2.6456d0 2.7664d0)))

  ;; 4-Beyond-Classical-Search/ex_4
  "ch04-ex4: hill climbing on 8 queens stops where no neighbour is better;"
  "random restarts find a solution"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 44))
	  (every #'(lambda (p)
		     (let ((rows (node-state
				  (nth-value 1 (hill-climbing-search p)))))
		       (every #'(lambda (pair)
				  (>= (ch04-attacking-pairs (cdr pair))
				      (ch04-attacking-pairs rows)))
			      (successors p rows))))
		 (loop repeat 5 collect (ch04-random-queens-problem))))
   *)
  ((ch04-attacking-pairs
    (node-state (random-restart-search #'ch04-random-queens-problem 100)))
   0)
  "Every state has 56 neighbours, as in the community answer"
  ((length (successors (make-ch04-queens-problem :initial-state nil)
		      '(0 0 0 0 0 0 0 0))) 56)

  ;; 4-Beyond-Classical-Search/ex_7
  "ch04-ex7: in the sensorless vacuum world, h(b) = max of h*(s) over b is"
  "admissible, and A* with it finds the cost of breadth-first search"
  ((setq ch04-physical (make-ch04-vacuum-problem)))
  ((setq ch04-h (mapcar #'(lambda (s)
			    (cons s (ch04-belief-cost ch04-physical (list s))))
			(ch04-all-vacuum-states))))
  ((setq ch04-cost (ch04-belief-cost ch04-physical (ch04-all-vacuum-states)))
   *)
  ((<= (h-cost (make-ch04-belief-problem :initial-state nil
					 :physical ch04-physical
					 :h-table ch04-h)
	       (ch04-belief (ch04-all-vacuum-states)))
       ch04-cost)
   *)
  ((ch04-belief-cost ch04-physical (ch04-all-vacuum-states) #'A*-search ch04-h)
   (eql * ch04-cost))
  "As in the community answer: the values of h*, h of the initial belief"
  "and its cost, and the 95 beliefs for which h is exact"
  ((sort (mapcar #'cdr ch04-h) #'<) '(0 0 1 1 2 2 3 3))
  ((list (h-cost (make-ch04-belief-problem :initial-state nil
					   :physical ch04-physical :h-table ch04-h)
		 (ch04-belief (ch04-all-vacuum-states)))
	 ch04-cost)
   '(3 4))
  ((count-if #'(lambda (b)
		 (= (h-cost (make-ch04-belief-problem :initial-state nil
						      :physical ch04-physical
						      :h-table ch04-h)
			    (ch04-belief b))
		    (ch04-belief-cost ch04-physical b)))
	     (ch04-subsets (ch04-all-vacuum-states)))
   95)
  "A* graph search expands 10 nodes with h = 0, as in the community"
  "answer, and no more with h (the answer reports 10 also with h: its"
  "search breaks the ties among the nodes of f = 4 in another order)"
  ((mapcar #'(lambda (table)
	       (let ((p (make-ch04-belief-problem
			 :initial-state (ch04-belief (ch04-all-vacuum-states))
			 :physical ch04-physical :h-table table)))
		 (ch04-a*-graph p)
		 (problem-num-expanded p)))
	   (list ch04-h nil))
   (and (<= (first *) (second *)) (= (second *) 10)))

  ;; 4-Beyond-Classical-Search/ex_10
  "ch04-ex10: the sensorless erratic vacuum world from all 8 states has no"
  "plan"
  ((ch04-belief-cost (make-erratic-vacuum-problem) (ch04-all-vacuum-states))
   (null *))
  "As in the community answer: only three belief states are reachable,"
  "the whole set and the four states in A and in B, and Suck leaves each"
  "unchanged"
  ((setq ch04-erratic (make-ch04-belief-problem
		       :initial-state (ch04-belief (ch04-all-vacuum-states))
		       :physical (make-erratic-vacuum-problem))
	 ch04-left (ch04-belief (remove 'B (ch04-all-vacuum-states) :key #'first))
	 ch04-right (ch04-belief (remove 'A (ch04-all-vacuum-states)
					 :key #'first))))
  ((ch04-reachable-beliefs ch04-erratic)
   (and (= (length *) 3)
	(every #'(lambda (b) (member b * :test #'equal))
	       (list (problem-initial-state ch04-erratic) ch04-left ch04-right))))
  ((every #'(lambda (b)
	      (equal (cdr (assoc 'suck (successors ch04-erratic b))) b))
	  (list (problem-initial-state ch04-erratic) ch04-left ch04-right))
   *)

  ;; 4-Beyond-Classical-Search/ex_11
  "ch04-ex11: nor from the 4 states with the agent in A"
  ((ch04-belief-cost (make-erratic-vacuum-problem)
		     (remove 'B (ch04-all-vacuum-states) :key #'first))
   (null *))
  "Two belief states, Suck leaves each unchanged, and Right and Left go"
  "from one to the other, as in the community answer"
  ((setq ch04-erratic (make-ch04-belief-problem
		       :initial-state ch04-left
		       :physical (make-erratic-vacuum-problem))))
  ((ch04-reachable-beliefs ch04-erratic)
   (and (= (length *) 2)
	(member ch04-left * :test #'equal) (member ch04-right * :test #'equal)))
  ((mapcar #'(lambda (b action)
	       (cdr (assoc action (successors ch04-erratic b))))
	   (list ch04-left ch04-right ch04-left ch04-right)
	   '(suck suck right left))
   (equal * (list ch04-left ch04-right ch04-right ch04-left)))

  ;; 4-Beyond-Classical-Search/ex_5
  "ch04-ex5: AND-OR search with a table of solved states: its plans, and"
  "every plan in the table, work in the erratic vacuum world"
  ((every #'(lambda (state)
	      (let ((p (make-erratic-vacuum-problem :initial-state state)))
		(multiple-value-bind (plan solved) (ch04-and-or-with-table p)
		  (and (and-or-plan-succeeds? p state plan)
		       (and-or-plan-succeeds? p state (and-or-graph-search p))
		       (loop for s being the hash-keys of solved
			     using (hash-value sp)
			     always (and-or-plan-succeeds? p s sp))))))
	  (ch04-all-vacuum-states))
   *)

  ;; 4-Beyond-Classical-Search/ex_6
  "ch04-ex6: the slippery vacuum world has no acyclic plan, but a cyclic"
  "one that ends clean with probability 1"
  ((setq ch04-slippery (make-ch04-slippery-problem)))
  ((and-or-graph-search ch04-slippery) :failure)
  ((multiple-value-setq (ch04-policy ch04-dist)
     (ch04-cyclic-policy ch04-slippery (ch04-all-vacuum-states))))
  ((hash-table-count ch04-dist) (= * (length (ch04-all-vacuum-states))))
  "[Suck, L: Right, if State = 5 then L else Suck], as in the community"
  "answer"
  ((mapcar #'(lambda (s) (gethash s ch04-policy))
	   '((A dirty dirty) (A clean dirty) (B clean dirty)))
   '(suck right suck))
  ((ch04-policy-closed? ch04-slippery ch04-policy
			(problem-initial-state ch04-slippery))
   *)
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 6))
	  (multiple-value-list (ch04-run-policy ch04-slippery ch04-policy)))
   (and (goal-test ch04-slippery (first *)) (>= (second *) 3)))

  ;; 4-Beyond-Classical-Search/ex_12
  "ch04-ex12: the problem-solving agent in the polygon world reaches the goal"
  "after every teleport; without errors each run is a shortest path, and"
  "with motion errors every recovery scheme still reaches the goal"
  ((loop for seed from 1 to 3
	 always (multiple-value-bind (world agent) (ch04-navigate 0 'replan seed)
		  (declare (ignore agent))
		  (and (= (polygon-world-goals-reached world) 20)
		       (= (length (polygon-world-runs world)) 20)
		       (ch04-score-consistent-p world)
		       (every #'(lambda (run)
				  (destructuring-bind (start . travelled) run
				    (and (< (abs (- travelled
						    (node-g-cost
						     (A*-search
						      (make-polygon-navigation-problem
						       start *ch04-polygon-goal*
						       *ch04-polygons*)))))
					    1d-6)
					 (>= travelled
					     (- (polygon-distance
						 start (polygon-point
							*ch04-polygon-goal*))
						1d-9)))))
			      (polygon-world-runs world)))))
   t)
  ((setq ch04-totals
	 (loop for recovery in '(back route replan)
	       collect
	       (let ((total 0) (two-errors 0) (ok t))
		 (loop for seed from 0 below 6
		       do (multiple-value-bind (world agent)
			      (ch04-navigate 0.3 recovery seed)
			    (unless (and (= (polygon-world-goals-reached world) 20)
					 (ch04-score-consistent-p world))
			      (setf ok nil))
			    (incf total (polygon-world-distance world))
			    (incf two-errors (ch04-episodes-with-errors agent 2))))
		 (list recovery ok two-errors total)))))
  "Every scheme reaches the goal 20 times on every seed, overcoming two"
  "motion errors in some run:"
  ((every #'(lambda (r) (and (second r) (> (third r) 0))) ch04-totals) t)
  "Going back to where the error happened costs more than replanning:"
  ((< (fourth (assoc 'replan ch04-totals)) (fourth (assoc 'back ch04-totals)))
   t)

  ;; 4-Beyond-Classical-Search/ex_15
  "ch04-ex15: hill climbing stops in the pocket, LRTA* gets round it"
  ((multiple-value-list (hill-climbing-search (ch04-make-scene)))
   (and (null (first *)) (eq (node-state (second *)) 'P)))
  ((multiple-value-list
    (run-online-agent (make-lrta*-agent-program (ch04-make-scene))
		      (ch04-make-scene) 50))
   (and (eq (first *) 'G) (< (length (second *)) 50)))
  "On the scene of the figure of the community answer, the agent that"
  "always goes to the visible vertex nearest to the goal is never stuck:"
  "it goes to the left and top vertices of the pentagon, the top-left"
  "corner of the quadrilateral, the top of the thin quadrilateral, and G,"
  "about 3816 against the 3344 of the shortest path, 14% longer"
  ((setq ch04-path (ch04-greedy-figure-path))
   (equal * (mapcar #'polygon-point
		    (list *ch04-figure-start* '(146.875d0 1127.61d0)
			  '(602.016d0 1537.24d0) '(1590.6d0 1537.33d0)
			  '(2661.84d0 1505.6d0) *ch04-figure-goal*))))
  ((list (round (ch04-path-length ch04-path))
	 (round (node-g-cost (A*-search (make-polygon-navigation-problem
					 *ch04-figure-start* *ch04-figure-goal*
					 *ch04-figure-polygons*))))
	 (/ (round (* 100 (- (/ (ch04-path-length ch04-path)
				(node-g-cost (A*-search (make-polygon-navigation-problem
							 *ch04-figure-start* *ch04-figure-goal*
							 *ch04-figure-polygons*))))
			     1)))
	    100))
   '(3816 3344 7/50))

  ;; 4-Beyond-Classical-Search/ex_16
  "ch04-ex16: online DFS on the infinite grid never reaches (1 -1): it only"
  "walks along the positive x axis, as in the community answer; online"
  "iterative deepening does"
  ((run-online-agent (make-online-dfs-agent-program (make-ch04-plane-problem))
		     (make-ch04-plane-problem) 200)
   '(200 0))
  ((setq ch04-walk (ch04-deepening-walk '(1 -1) 200)))
  ((<= (length ch04-walk) 200) *)
  ((run-online-agent #'(lambda (state)
			 (declare (ignore state))
			 (pop ch04-walk))
		     (make-ch04-plane-problem) 200)
   '(1 -1))
  "The agent of the community answer visits (0 0), (1 0), (1 -1)"
  ((ch04-answer-deepening '(1 -1)) '((0 0) (1 0) (1 -1)))

  ;; 4-Beyond-Classical-Search/ex_13
  "ch04-ex13: the 3x3 maze with unknown internal walls, as in the"
  "community answer: 12 possible walls, 2^12 configurations, 36864 belief"
  "states of one location, 3^12 * 9 sets of them, and 4 percepts at (1 1)"
  ((length *ch04-maze-edges*) 12)
  ((expt 2 (length *ch04-maze-edges*)) 4096)
  ((* 9 (expt 2 (length *ch04-maze-edges*))) 36864)
  ((* 9 (expt 3 (length *ch04-maze-edges*))) 4782969)
  ((count-if #'(lambda (e) (member '(1 1) e :test #'equal)) *ch04-maze-edges*)
   (and (= * 2) (= (expt 2 *) 4)))

  ;; 4-Beyond-Classical-Search/ex_14
  "ch04-ex14: as in the community answer, the depth-first contingency plan"
  "from (3 3) to (1 1) over all 2^12 wall configurations: 4 first percepts,"
  "706 leaves, 2989 nodes, and at most 14 moves"
  ((ch04-maze-plan-size) '(4 706 2989 14))
  )
