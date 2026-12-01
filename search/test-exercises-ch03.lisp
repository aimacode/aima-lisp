;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch03.lisp

;;;; Tests of the exercises of chapter 3

;;;; Search helpers

(defun ch03-ucs-graph (problem)
  "Uniform-cost graph search: graph search ordered by path cost."
  (graph-search problem #'(lambda (q nodes)
			    (enqueue-by-priority q nodes #'node-g-cost))))

(defun ch03-a*-graph (problem)
  "A* graph search: graph search ordered by f, with no reopening."
  (graph-search problem #'(lambda (q nodes)
			    (enqueue-by-priority q nodes #'node-f-cost))))

(defun ch03-greedy-graph (problem)
  "Greedy best-first graph search, ordered by h."
  (graph-search problem #'(lambda (q nodes)
			    (enqueue-by-priority q nodes #'node-h-cost))))

(defun ch03-cost (node)
  "The path cost of a solution node, or nil for a failure."
  (and node (node-g-cost node)))

(defun ch03-path (node)
  "The states along the path of a solution node."
  (mapcar #'node-state (solution-nodes node)))

(defun ch03-legal-path? (problem node)
  "Is every step of the path of NODE a successor of the step before it?"
  (let ((nodes (solution-nodes node)))
    (every #'(lambda (n1 n2)
	       (member (node-state n2) (successors problem (node-state n1))
		       :key #'cdr :test #'equal))
	   nodes (rest nodes))))

;;;; A problem on an explicit graph

(defstructure (ch03-graph-problem (:include problem))
  "A problem on an explicit graph: GRAPH is an alist from each state to a
  list of (next-state . cost) pairs, and H an alist of heuristic values."
  (graph nil)
  (h nil))

(defmethod successors ((problem ch03-graph-problem) state)
  (mapcar #'(lambda (pair) (cons (car pair) (car pair)))
	  (cdr (assoc state (ch03-graph-problem-graph problem)))))

(defmethod edge-cost ((problem ch03-graph-problem) node action state)
  (declare (ignore action))
  (cdr (assoc state (cdr (assoc (node-state node)
				(ch03-graph-problem-graph problem))))))

(defmethod h-cost ((problem ch03-graph-problem) state)
  (or (cdr (assoc state (ch03-graph-problem-h problem))) 0))

;;;; The state space of exercise 18: k has successors 2k and 2k+1

(defstructure (ch03-binary-problem (:include problem (initial-state 1)
					     (goal 11)))
  "States are positive integers; VISITED records the goal tests, in order."
  (visited nil))

(defmethod successors ((problem ch03-binary-problem) k)
  ;; EXPAND reverses this list, so the node of 2k comes first.
  (list (cons 'right (+ (* 2 k) 1)) (cons 'left (* 2 k))))

(defmethod goal-test ((problem ch03-binary-problem) state)
  (push state (ch03-binary-problem-visited problem))
  (call-next-method))

(defun ch03-dls-order (limit goal)
  "The order in which depth-limited search visits the binary state space."
  (let ((stack (list (cons 1 0)))
	(order nil))
    (loop while stack do
	  (let* ((entry (pop stack))
		 (k (car entry))
		 (d (cdr entry)))
	    (push k order)
	    (when (= k goal) (return))
	    (when (< d limit)
	      (push (cons (+ (* 2 k) 1) (+ d 1)) stack)
	      (push (cons (* 2 k) (+ d 1)) stack))))
    (nreverse order)))

;;;; A chain of states 0, 1, ..., GOAL (exercise 22)

(defstructure (ch03-chain-problem (:include problem (initial-state 0)))
  "Each state k < goal has the single successor k+1.")

(defmethod successors ((problem ch03-chain-problem) k)
  (if (< k (problem-goal problem)) (list (cons 'next (+ k 1))) nil))

;;;; 8-puzzle variants

(defstructure (ch03-zero-8-puzzle (:include 8-puzzle-problem))
  "The 8-puzzle with h = 0.")

(defmethod h-cost ((problem ch03-zero-8-puzzle) state)
  (declare (ignore state))
  0)

(defstructure (ch03-misplaced-8-puzzle (:include 8-puzzle-problem))
  "The 8-puzzle with the misplaced-tiles heuristic.")

(defmethod h-cost ((problem ch03-misplaced-8-puzzle) state)
  (misplaced-tiles state))

(defstructure (ch03-double-8-puzzle (:include 8-puzzle-problem))
  "The 8-puzzle with twice the Manhattan distance, which overestimates.")

(defmethod h-cost ((problem ch03-double-8-puzzle) state)
  (* 2 (call-next-method)))

(defun ch03-random-8-puzzles (n moves)
  "N random 8-puzzle states, MOVES random moves away from the goal."
  (loop repeat n collect (random-8-puzzle-state moves)))

(defun ch03-tiles (state)
  "The tiles of STATE in reading order, without the blank."
  (remove 0 (loop for square from 0 to 8 collect (8-puzzle-ref state square))))

(defun ch03-inversions (tiles)
  (loop for (a . rest) on tiles
	sum (count-if #'(lambda (b) (< b a)) rest)))

(defun ch03-same-parity-as-goal? (state)
  "The inversion-parity test: is STATE in the same class as the goal?"
  (= (mod (ch03-inversions (ch03-tiles state)) 2)
     (mod (ch03-inversions (ch03-tiles *8-puzzle-goal*)) 2)))

(defun ch03-reachable-8-puzzle-states ()
  "A table of the states reachable from the goal, by breadth-first search."
  (let ((seen (make-hash-table))
	(problem (make-8-puzzle-problem :initial-state *8-puzzle-goal*))
	(frontier (list *8-puzzle-goal*)))
    (setf (gethash *8-puzzle-goal* seen) t)
    (loop while frontier do
	  (let ((next nil))
	    (dolist (state frontier)
	      (dolist (pair (successors problem state))
		(unless (gethash (cdr pair) seen)
		  (setf (gethash (cdr pair) seen) t)
		  (push (cdr pair) next))))
	    (setf frontier next)))
    seen))

(defun ch03-shuffle (list)
  "A random permutation of LIST."
  (let ((v (coerce list 'vector)))
    (loop for i from (- (length v) 1) downto 1
	  do (rotatef (aref v i) (aref v (random (+ i 1)))))
    (coerce v 'list)))

(defun ch03-gaschnig (state)
  "Gaschnig's heuristic: the moves needed when a tile may move to the blank
  from any square."
  (let ((s (coerce (loop for i from 0 to 8 collect (8-puzzle-ref state i))
		   'vector))
	(g (coerce (loop for i from 0 to 8
			 collect (8-puzzle-ref *8-puzzle-goal* i))
		   'vector))
	(moves 0))
    (loop
     (let ((b (position 0 s)))
       (if (/= (aref g b) 0)
	   (let ((p (position (aref g b) s)))
	     (rotatef (aref s b) (aref s p))
	     (incf moves))
	 (let ((p (loop for i from 0 to 8
			when (and (/= (aref s i) 0) (/= (aref s i) (aref g i)))
			return i)))
	   (if p
	       (progn (rotatef (aref s b) (aref s p))
		      (incf moves))
	     (return moves))))))))

;;;; Iterative lengthening search (exercise 21)

(defun ch03-cost-limited-search (problem node limit)
  "Depth-first search of the paths of cost at most LIMIT.  Return a
  solution node, or nil and the smallest path cost beyond LIMIT."
  (cond ((> (node-g-cost node) limit) (values nil (node-g-cost node)))
	((goal-test problem (node-state node)) (values node limit))
	(t (let ((next infinity))
	     (dolist (child (expand node problem) (values nil next))
	       (multiple-value-bind (solution cost)
		   (ch03-cost-limited-search problem child limit)
		 (when solution (return (values solution cost)))
		 (setf next (min next cost))))))))

(defvar *ch03-iterations* 0
  "The number of cost-limited searches done by the last call of
  CH03-ITERATIVE-LENGTHENING-SEARCH.")

(defun ch03-iterative-lengthening-search (problem)
  "Cost-limited searches with increasing limits: each new limit is the
  smallest path cost that exceeded the previous one."
  (setf (problem-iterative? problem) t
	*ch03-iterations* 0)
  (let ((limit 0))
    (loop repeat 1000 do
	  (incf *ch03-iterations*)
	  (multiple-value-bind (solution next)
	      (ch03-cost-limited-search problem (create-start-node problem)
					limit)
	    (when solution (return solution))
	    (when (>= next infinity) (return nil))
	    (setf limit next)))))

;;;; Romania: tracing A*, two friends, heuristics

(defstructure (ch03-traced-romanian-problem (:include romanian-problem))
  "Records the f cost and the state of each expanded node, latest first."
  (fs nil)
  (states nil))

(defmethod display-expand ((problem ch03-traced-romanian-problem) node)
  (push (node-f-cost node) (ch03-traced-romanian-problem-fs problem))
  (push (node-state node) (ch03-traced-romanian-problem-states problem)))

(defun ch03-romania-cost (from to)
  "The cost of the shortest road path, by uniform-cost graph search."
  (ch03-cost (ch03-ucs-graph (make-romanian-problem :initial-state from
						    :goal to))))

(defun ch03-sld (from to)
  "The straight-line distance between two cities of Romania."
  (straight-distance (find-city from *romania-map*)
		     (find-city to *romania-map*)))

(defun ch03-road (from to)
  (road-distance (find-city from *romania-map*) to))

(defstructure (ch03-friends-problem (:include problem))
  "Two friends on the Romania map move at the same time to neighboring
  cities; a turn lasts as long as the longer of the two roads.  A state is
  the list of their two cities, and the goal is to be in the same city.
  The heuristic is FACTOR times the straight-line distance between them."
  (factor 1/2))

(defun ch03-neighbors (city)
  (mapcar #'car (city-neighbors (find-city city *romania-map*))))

(defmethod successors ((problem ch03-friends-problem) state)
  (loop for i in (ch03-neighbors (first state))
	append (loop for j in (ch03-neighbors (second state))
		     collect (cons (list i j) (list i j)))))

(defmethod edge-cost ((problem ch03-friends-problem) node action state)
  (declare (ignore action))
  (let ((from (node-state node)))
    (max (ch03-road (first from) (first state))
	 (ch03-road (second from) (second state)))))

(defmethod goal-test ((problem ch03-friends-problem) state)
  (eq (first state) (second state)))

(defmethod h-cost ((problem ch03-friends-problem) state)
  (* (ch03-friends-problem-factor problem)
     (ch03-sld (first state) (second state))))

;;;; Two knights on a 6x6 board (exercise 34)

(defparameter *ch03-knight-moves*
  '((1 2) (2 1) (2 -1) (1 -2) (-1 -2) (-2 -1) (-2 1) (-1 2)))

(defvar *ch03-knight-board* 6
  "The side of the board of the knights.")

(defun ch03-knight-steps (square)
  "The squares of the board a knight reaches from SQUARE."
  (loop for (dx dy) in *ch03-knight-moves*
	for x = (+ (first square) dx)
	for y = (+ (second square) dy)
	when (and (< -1 x *ch03-knight-board*) (< -1 y *ch03-knight-board*))
	collect (list x y)))

(defun ch03-knight-distances (goal)
  "A table of the number of moves of a single knight to GOAL."
  (let ((table (make-hash-table :test #'equal))
	(frontier (list goal)))
    (setf (gethash goal table) 0)
    (loop for d from 1
	  while frontier do
	  (let ((next nil))
	    (dolist (square frontier)
	      (dolist (s (ch03-knight-steps square))
		(unless (gethash s table)
		  (setf (gethash s table) d)
		  (push s next))))
	    (setf frontier next)))
    table))

(defstructure (ch03-knights-problem (:include problem))
  "Move two knights to their goal squares, moving one or both at each step,
  never onto the same square.  H is the max of the single-knight distances."
  (tables nil))

(defmethod successors ((problem ch03-knights-problem) state)
  (let ((result nil))
    (dolist (a (cons (first state) (ch03-knight-steps (first state))))
      (dolist (b (cons (second state) (ch03-knight-steps (second state))))
	(unless (or (equal a b)
		    (and (equal a (first state)) (equal b (second state))))
	  (push (cons (list a b) (list a b)) result))))
    result))

(defmethod h-cost ((problem ch03-knights-problem) state)
  (let ((tables (ch03-knights-problem-tables problem)))
    (if tables
	(max (gethash (first state) (first tables))
	     (gethash (second state) (second tables)))
      0)))

;;;; TSP with the minimum-spanning-tree heuristic (exercise 38)

(defun ch03-mst-weight (names map)
  "The weight of a minimum spanning tree of the cities NAMES (Prim)."
  (if (null names)
      0
    (let ((in (list (first names)))
	  (out (rest names))
	  (total 0))
      (loop while out do
	    (let ((best nil) (best-d nil))
	      (dolist (a in)
		(dolist (b out)
		  (let ((d (road-distance (find-city a map) b)))
		    (when (or (null best-d) (< d best-d))
		      (setf best b best-d d)))))
	      (incf total best-d)
	      (push best in)
	      (setf out (remove best out))))
      total)))

(defun ch03-mst-cities (state)
  "The current city, the start and the cities left to visit."
  (remove-duplicates (list* (tsp-city-name state) (tsp-start state)
			    (tsp-to-visit state))))

(defstructure (ch03-mst-tsp-problem (:include tsp-problem))
  "The TSP with the MST heuristic.")

(defmethod h-cost ((problem ch03-mst-tsp-problem) state)
  (ch03-mst-weight (ch03-mst-cities state) (tsp-problem-map problem)))

(defun ch03-make-mst-tsp (map)
  (let ((p (make-tsp-problem :map map)))
    (make-ch03-mst-tsp-problem :initial-state (problem-initial-state p)
			       :map map)))

(defun ch03-permutations (list)
  (if (null list)
      (list nil)
    (loop for x in list
	  append (mapcar #'(lambda (p) (cons x p))
			 (ch03-permutations (remove x list))))))

(defun ch03-best-tour-cost (map)
  "The cost of the best tour from the first city, by enumeration."
  (let ((start (city-name (first map))))
    (loop for perm in (ch03-permutations (rest (mapcar #'city-name map)))
	  minimize (let ((tour (append (list start) perm (list start))))
		     (loop for (a b) on tour
			   while b
			   sum (road-distance (find-city a map) b))))))

;;;; The 3x3 vacuum world (exercise 24)

(defun ch03-vacuum-3x3 ()
  "Dirt in the three top squares, the agent in the center."
  (create-vacuum-problem
   :initial-state (make-vacuum-state :orientation (@ 1 0)
				     :dirt (list (@ 0 2) (@ 1 2) (@ 2 2))
				     :m 3 :n 3 :on t :location (@ 1 1))))

(defun ch03-vacuum-execute (state actions)
  "The state reached by doing ACTIONS from STATE."
  (dolist (action actions state)
    (setf state (cdr (assoc action (vacuum-successors state) :test #'equal)))))

;;;; Coloring the nine 3x3 sub-squares (exercise 4)

(defstructure (ch03-coloring-problem (:include problem (initial-state nil)))
  "Color the sub-squares 0..8 (row-major) one at a time.")

(defmethod successors ((problem ch03-coloring-problem) state)
  (if (< (length state) 9)
      (list (cons 'red (append state '(red)))
	    (cons 'blue (append state '(blue))))
    nil))

(defmethod goal-test ((problem ch03-coloring-problem) state)
  (and (= (length state) 9)
       (loop for i from 0 to 8
	     always (loop for j from 0 to 8
			  always (or (/= 1 (+ (abs (- (floor i 3) (floor j 3)))
					      (abs (- (mod i 3) (mod j 3)))))
				     (not (eq (nth i state) (nth j state))))))))

(defun ch03-all-states (problem)
  "Every state reachable from the initial state (a tree of states)."
  (let ((states nil)
	(frontier (list (problem-initial-state problem))))
    (loop while frontier do
	  (let ((state (pop frontier)))
	    (push state states)
	    (dolist (pair (successors problem state))
	      (push (cdr pair) frontier))))
    states))

(defun ch03-checkerboards ()
  (loop for (c1 c2) in '((red blue) (blue red))
	collect (loop for i from 0 to 8
		      collect (if (evenp (+ (floor i 3) (mod i 3))) c1 c2))))

;;;; Tour neighbours and other small problems

(defstructure (ch03-traced-grid-problem (:include grid-problem))
  "Records the expanded states."
  (expanded nil))

(defmethod display-expand ((problem ch03-traced-grid-problem) node)
  (push (node-state node) (ch03-traced-grid-problem-expanded problem)))

;;;; Exercise 2: the sequence-rewriting puzzle

;;; The equalities are used left to right (and AB = BC both ways), so a
;;; sequence never grows and the reachable space is finite.

(defparameter *ch03-rewrite-rules*
  '(("AC" . "E") ("AB" . "BC") ("BB" . "E") ("BC" . "AB")))

(defstructure (ch03-rewriting-problem (:include problem (goal "E")))
  "States are strings over A, B, C and E; an action is (i from to).")

(defun ch03-rewrite (s i from to)
  (concatenate 'string (subseq s 0 i) to (subseq s (+ i (length from)))))

(defmethod successors ((problem ch03-rewriting-problem) s)
  (let ((result nil))
    (dolist (rule *ch03-rewrite-rules*)
      (loop for i = (search (car rule) s)
	      then (search (car rule) s :start2 (+ i 1))
	    while i
	    do (push (cons (list i (car rule) (cdr rule))
			   (ch03-rewrite s i (car rule) (cdr rule)))
		     result)))
    ;; E is an identity: Ex becomes x
    (loop for i from 0 below (- (length s) 1)
	  when (char= (char s i) #\E)
	  do (let ((from (subseq s i (+ i 2)))
		   (to (subseq s (+ i 1) (+ i 2))))
	       (push (cons (list i from to) (ch03-rewrite s i from to))
		     result)))
    (nreverse result)))

;;;; Exercise 3: a maze, by cells and by turning points

(defparameter *ch03-maze*
  '("#########"
    "#.......#"
    "#.#####.#"
    "#.#...#.#"
    "#.#.#.#.."
    "#...#...#"
    "#########"))

(defparameter *ch03-maze-dirs* '((N 0 -1) (E 1 0) (S 0 1) (W -1 0)))

(defun ch03-maze-open? (x y)
  (and (<= 0 y) (< y (length *ch03-maze*))
       (<= 0 x) (< x (length (first *ch03-maze*)))
       (char= (char (nth y *ch03-maze*) x) #\.)))

(defun ch03-maze-key (x y)
  "A cell (x y) as an integer, so that EQL compares cells."
  (+ x (* 100 y)))

(defun ch03-maze-open-dirs (x y)
  (loop for (d dx dy) in *ch03-maze-dirs*
	when (ch03-maze-open? (+ x dx) (+ y dy)) collect d))

(defun ch03-maze-cells ()
  (loop for y from 0 below (length *ch03-maze*)
	append (loop for x from 0 below (length (first *ch03-maze*))
		     when (ch03-maze-open? x y) collect (list x y))))

(defstructure (ch03-maze-problem (:include problem))
  "The full formulation: a state is the key of the current cell.")

(defmethod successors ((problem ch03-maze-problem) key)
  (let ((x (mod key 100)) (y (floor key 100)))
    (loop for (d dx dy) in *ch03-maze-dirs*
	  when (ch03-maze-open? (+ x dx) (+ y dy))
	  collect (cons d (ch03-maze-key (+ x dx) (+ y dy))))))

(defun ch03-turning-point? (x y start exit)
  "A cell that is not the middle of a straight corridor, or an end."
  (or (not (member (ch03-maze-open-dirs x y) '((N S) (E W)) :test #'equal))
      (= (ch03-maze-key x y) start)
      (= (ch03-maze-key x y) exit)))

(defun ch03-turning-graph (start exit)
  "The reduced formulation: turning points joined by straight corridors,
  as a graph for CH03-GRAPH-PROBLEM with the corridor lengths as costs."
  (let ((graph nil))
    (loop for (x y) in (ch03-maze-cells)
	  when (ch03-turning-point? x y start exit)
	  do (let ((edges nil))
	       (loop for (nil dx dy) in *ch03-maze-dirs*
		     when (ch03-maze-open? (+ x dx) (+ y dy))
		     do (let ((cx (+ x dx)) (cy (+ y dy)) (n 1))
			  (loop until (ch03-turning-point? cx cy start exit)
				do (incf cx dx) (incf cy dy) (incf n))
			  (let* ((key (ch03-maze-key cx cy))
				 (old (assoc key edges)))
			    (if old
				(setf (cdr old) (min (cdr old) n))
			      (push (cons key n) edges)))))
	       (push (cons (ch03-maze-key x y) edges) graph)))
    graph))

;;;; Exercise 20: iterative deepening with an in-place RESULT and undo

(defun ch03-squares (state)
  "The tiles of an 8-puzzle STATE, square by square, in a fresh vector."
  (coerce (loop for square from 0 to 8 collect (8-puzzle-ref state square))
	  'simple-vector))

(defun ch03-in-place-ids (state)
  "The solution depth found by iterative deepening on one board that each
  move changes in place and undoes on the way back."
  (let ((board (ch03-squares state))
	(goal (ch03-squares *8-puzzle-goal*)))
    (labels ((dls (limit)
	       (cond ((equalp board goal) 0)
		     ((= limit 0) nil)
		     (t (let ((blank (position 0 board)))
			  (dolist (square (neighbors blank) nil)
			    (rotatef (svref board blank) (svref board square))
			    (let ((depth (dls (- limit 1))))
			      (rotatef (svref board blank)
				       (svref board square))
			      (when depth (return (+ depth 1))))))))))
      (loop for limit from 0 to 31
	    do (let ((depth (dls limit)))
		 (when depth (return depth)))))))

;;;; Exercise 33: n vehicles on an n x n grid

;;; Each vehicle moves one square or stays; it may instead hop over an
;;; adjacent vehicle that stays.  No two vehicles share a square, swap
;;; squares, or hop over the same vehicle.

(defparameter *ch03-vehicle-steps* '((0 0) (1 0) (-1 0) (0 1) (0 -1)))

(defstructure (ch03-vehicles-problem (:include problem))
  "A state is the list of the (x y) squares of the vehicles.  With HALF,
  h is the largest ceiling of half a vehicle's Manhattan distance (a hop
  covers two squares); otherwise the largest Manhattan distance."
  (n 2)
  (half nil))

(defun ch03-make-vehicles (n &optional half)
  (make-ch03-vehicles-problem
   :n n :half half
   :initial-state (loop for i from 0 below n collect (list i 0))
   :goal (loop for i from 0 below n collect (list (- n 1 i) (- n 1)))))

(defun ch03-vehicle-options (state i n)
  "The moves of vehicle I: (x y) for a step, (x y j) for a hop over J."
  (flet ((inside? (x y) (and (< -1 x n) (< -1 y n))))
    (destructuring-bind (x y) (nth i state)
      (append
       (loop for (dx dy) in *ch03-vehicle-steps*
	     when (inside? (+ x dx) (+ y dy))
	     collect (list (+ x dx) (+ y dy)))
       (loop for (dx dy) in (rest *ch03-vehicle-steps*)
	     for j = (position (list (+ x dx) (+ y dy)) state :test #'equal)
	     when (and j (inside? (+ x dx dx) (+ y dy dy)))
	     collect (list (+ x dx dx) (+ y dy dy) j))))))

(defun ch03-joint-move-legal? (state moves)
  (let ((squares (mapcar #'(lambda (m) (subseq m 0 2)) moves))
	(jumped (remove nil (mapcar #'third moves))))
    (and (= (length (remove-duplicates squares :test #'equal))
	    (length squares))
	 (= (length (remove-duplicates jumped)) (length jumped))
	 (every #'(lambda (j) (equal (nth j squares) (nth j state))) jumped)
	 (loop for a from 0 below (length state)
	       never (loop for b from (+ a 1) below (length state)
			   thereis (and (equal (nth a squares) (nth b state))
					(equal (nth b squares)
					       (nth a state))))))))

(defmethod successors ((problem ch03-vehicles-problem) state)
  (let ((n (ch03-vehicles-problem-n problem))
	(result nil))
    (labels ((choose (i chosen)
	       (if (= i (length state))
		   (let ((moves (reverse chosen)))
		     (when (ch03-joint-move-legal? state moves)
		       (let ((next (mapcar #'(lambda (m) (subseq m 0 2))
					   moves)))
			 (push (cons next next) result))))
		 (dolist (option (ch03-vehicle-options state i n))
		   (choose (+ i 1) (cons option chosen))))))
      (choose 0 nil))
    (nreverse result)))

(defun ch03-vehicle-distances (problem state)
  (loop for (x y) in state
	for (gx gy) in (problem-goal problem)
	collect (+ (abs (- x gx)) (abs (- y gy)))))

(defmethod h-cost ((problem ch03-vehicles-problem) state)
  (reduce #'max (mapcar #'(lambda (d)
			    (if (ch03-vehicles-problem-half problem)
				(ceiling d 2)
			      d))
			(ch03-vehicle-distances problem state))))

(defun ch03-vehicle-costs (problem)
  "A table from each state reachable from the start to its true cost to
  the goal, by breadth-first search backwards from the goal."
  (let ((preds (make-hash-table :test #'equal))
	(seen (make-hash-table :test #'equal))
	(costs (make-hash-table :test #'equal))
	(queue (list (problem-initial-state problem))))
    (setf (gethash (problem-initial-state problem) seen) t)
    (loop while queue
	  do (let ((s (pop queue)))
	       (dolist (pair (successors problem s))
		 (push s (gethash (cdr pair) preds))
		 (unless (gethash (cdr pair) seen)
		   (setf (gethash (cdr pair) seen) t)
		   (setf queue (nconc queue (list (cdr pair))))))))
    (let ((frontier (list (problem-goal problem))))
      (setf (gethash (problem-goal problem) costs) 0)
      (loop while frontier
	    do (let ((s (pop frontier)))
		 (dolist (p (gethash s preds))
		   (unless (nth-value 1 (gethash p costs))
		     (setf (gethash p costs) (+ 1 (gethash s costs)))
		     (setf frontier (nconc frontier (list p))))))))
    (values costs seen)))

;;;; Helpers for the values of the community answers

(defun ch03-reachable-count (problem)
  "The number of states reachable from the initial state of PROBLEM."
  (let ((seen (make-hash-table :test #'equal))
	(frontier (list (problem-initial-state problem))))
    (setf (gethash (problem-initial-state problem) seen) t)
    (loop while frontier do
	  (dolist (pair (successors problem (pop frontier)))
	    (unless (gethash (cdr pair) seen)
	      (setf (gethash (cdr pair) seen) t)
	      (push (cdr pair) frontier))))
    (hash-table-count seen)))

(defun ch03-path-of-states? (problem states)
  "Is each of STATES a successor of the one before it?"
  (every #'(lambda (s1 s2)
	     (member s2 (successors problem s1) :key #'cdr :test #'equal))
	 states (rest states)))

(defun ch03-factorial (n)
  (if (< n 2) 1 (* n (ch03-factorial (- n 1)))))

(defun ch03-with-8-puzzle-goal (goal fn)
  "Call FN with GOAL as the goal of the 8-puzzle, then restore the goal."
  (let ((old *8-puzzle-goal*))
    (unwind-protect (progn (use-8-puzzle-goal goal) (funcall fn))
      (use-8-puzzle-goal old))))

(defparameter *ch03-python-goal* (8-puzzle-state 1 2 3 4 5 6 7 8 0)
  "The goal of the 8-puzzle in the community answers: the blank last.")

;;; Exercise 5: a chain A-B-C-D and a triangle D-E-F.  A state is the two
;;; cities and the cities each friend has visited.

(defparameter *ch03-chain-triangle*
  '((A B) (B A C) (C B D) (D C E F) (E D F) (F D E)))

(defstructure (ch03-chain-triangle-problem (:include problem))
  "Two friends move at the same time; with REVISITS nil neither may enter
  a city twice."
  (revisits t))

(defmethod successors ((problem ch03-chain-triangle-problem) state)
  (destructuring-bind (i j seen-i seen-j) state
    (let ((result nil))
      (dolist (a (rest (assoc i *ch03-chain-triangle*)))
	(dolist (b (rest (assoc j *ch03-chain-triangle*)))
	  (when (or (ch03-chain-triangle-problem-revisits problem)
		    (not (or (member a seen-i) (member b seen-j))))
	    (let ((next (list a b
			      (sort (adjoin a (copy-list seen-i)) #'string<)
			      (sort (adjoin b (copy-list seen-j)) #'string<))))
	      (push (cons (list a b) next) result)))))
      (nreverse result))))

(defmethod goal-test ((problem ch03-chain-triangle-problem) state)
  (eq (first state) (second state)))

;;; Exercise 7: the incremental formulation of n queens, one queen in the
;;; leftmost empty column, in a row no queen attacks.

(defun ch03-queens-states (n &optional placed)
  "The number of states reachable from the board with the queens PLACED
  (the rows, the last column first)."
  (1+ (if (= (length placed) n)
	  0
	(loop for row from 0 below n
	      when (loop for r in placed
			 for d from 1
			 never (or (= r row) (= (abs (- r row)) d)))
	      sum (ch03-queens-states n (cons row placed))))))

;;; Exercise 24: the 3x3 vacuum world of the answer.  A state is the (row
;;; column) of the agent, row 0 at the top, and the sorted dirty squares.

(defparameter *ch03-grid-vacuum-moves*
  '((up -1 0) (down 1 0) (left 0 -1) (right 0 1)))

(defstructure (ch03-grid-vacuum-problem (:include problem))
  "H is one Suck per dirty square plus the distance to the farthest one."
  (generated 0))

(defmethod successors ((problem ch03-grid-vacuum-problem) state)
  (destructuring-bind (loc dirt) state
    (let ((result
	   (append
	    (when (member loc dirt :test #'equal)
	      (list (cons 'suck (list loc (remove loc dirt :test #'equal)))))
	    (loop for (action dr dc) in *ch03-grid-vacuum-moves*
		  for r = (+ (first loc) dr)
		  for c = (+ (second loc) dc)
		  when (and (< -1 r 3) (< -1 c 3))
		  collect (cons action (list (list r c) dirt))))))
      (incf (ch03-grid-vacuum-problem-generated problem) (length result))
      result)))

(defmethod goal-test ((problem ch03-grid-vacuum-problem) state)
  (null (second state)))

(defmethod h-cost ((problem ch03-grid-vacuum-problem) state)
  (destructuring-bind ((r c) dirt) state
    (+ (length dirt)
       (if dirt
	   (loop for (x y) in dirt maximize (+ (abs (- r x)) (abs (- c y))))
	 0))))

(defun ch03-grid-vacuum ()
  (make-ch03-grid-vacuum-problem :initial-state '((1 1) ((0 0) (0 1) (0 2)))))

;;; Exercise 30: a binary tree of depth D with steps of cost 2, every leaf
;;; a goal, and h = h* - 1 off the goals.

(defstructure (ch03-binary-tree-problem (:include problem (initial-state nil)))
  (d 1))

(defmethod successors ((problem ch03-binary-tree-problem) state)
  (if (< (length state) (ch03-binary-tree-problem-d problem))
      (list (cons 0 (append state '(0))) (cons 1 (append state '(1))))
    nil))

(defmethod goal-test ((problem ch03-binary-tree-problem) state)
  (= (length state) (ch03-binary-tree-problem-d problem)))

(defmethod edge-cost ((problem ch03-binary-tree-problem) node action state)
  (declare (ignore node action state))
  2)

(defmethod h-cost ((problem ch03-binary-tree-problem) state)
  (max (- (* 2 (- (ch03-binary-tree-problem-d problem) (length state))) 1)
       0))

;;; Exercise 40: the depth of the farthest states from the goal.

(defun ch03-8-puzzle-radius ()
  "The number of states reachable from the goal, and the number of moves
  of the farthest ones."
  (let ((seen (make-hash-table))
	(problem (make-8-puzzle-problem :initial-state *8-puzzle-goal*))
	(frontier (list *8-puzzle-goal*))
	(depth 0))
    (setf (gethash *8-puzzle-goal* seen) t)
    (loop (let ((next nil))
	    (dolist (state frontier)
	      (dolist (pair (successors problem state))
		(unless (gethash (cdr pair) seen)
		  (setf (gethash (cdr pair) seen) t)
		  (push (cdr pair) next))))
	    (when (null next) (return (list (hash-table-count seen) depth)))
	    (setf frontier next)
	    (incf depth)))))

(deftest exercises-ch03
  "Test the exercises of chapter 3"

  ;; 3-Solving-Problems-By-Searching/ex_4
  "ch03-ex4: the uniform sub-square formulation has the two checkerboards"
  ((remove-if-not #'(lambda (s) (goal-test (make-ch03-coloring-problem) s))
		  (ch03-all-states (make-ch03-coloring-problem)))
   (and (= (length *) 2)
	(null (set-difference * (ch03-checkerboards) :test #'equal))))
  "The two checkerboards have 5 and 4 red sub-squares, i.e., 45 and 36"
  "recolourings of the all-blue grid, as in the community answer"
  ((sort (mapcar #'(lambda (s) (* 9 (count 'red s))) (ch03-checkerboards))
	 #'<)
   '(36 45))

  ;; 3-Solving-Problems-By-Searching/ex_5
  "ch03-ex5: two friends meeting on Romania: D/2 is admissible, 2D is not"
  ((setq ch03-friends
	 (mapcar #'(lambda (city)
		     (let ((state (list 'Arad city)))
		       (list state
			     (ch03-cost (ch03-ucs-graph
					 (make-ch03-friends-problem
					  :initial-state state))))))
		 (remove 'Arad (mapcar #'car *romania-map*)))))
  ((every #'(lambda (entry)
	      (and (second entry)
		   (<= (/ (ch03-sld 'Arad (second (first entry))) 2)
		       (second entry))))
	  ch03-friends)
   *)
  ((some #'(lambda (entry)
	     (> (* 2 (ch03-sld 'Arad (second (first entry)))) (second entry)))
	 ch03-friends)
   *)
  ((every #'(lambda (state)
	      (= (ch03-cost (A*-search (make-ch03-friends-problem
					:initial-state state)))
		 (ch03-cost (ch03-ucs-graph (make-ch03-friends-problem
					     :initial-state state)))))
	  '((Arad Bucharest) (Timisoara Neamt) (Oradea Eforie)))
   *)
  "A chain A-B-C-D and a triangle D-E-F, the friends in D and A: they meet"
  "after 3 turns, and only if some friend visits a city twice, as in the"
  "community answer"
  ((node-depth (breadth-first-graph-search
		(make-ch03-chain-triangle-problem
		 :initial-state '(D A (D) (A)))))
   3)
  ((breadth-first-graph-search
    (make-ch03-chain-triangle-problem :initial-state '(D A (D) (A))
				      :revisits nil))
   nil)

  ;; 3-Solving-Problems-By-Searching/ex_6
  "ch03-ex6: the inversion parity decides reachability; 9!/2 states reachable"
  ((setq ch03-reachable (ch03-reachable-8-puzzle-states)))
  ((hash-table-count ch03-reachable) (= * (/ (* 9 8 7 6 5 4 3 2) 2)))
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 6))
	  (loop for i from 1 to 50
		for state = (apply #'8-puzzle-state (ch03-shuffle (iota 9)))
		always (eq (ch03-same-parity-as-goal? state)
			   (not (null (gethash state ch03-reachable))))))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_8
  "ch03-ex8: the jugs 12, 8 and 3 measure out one gallon"
  ((setq ch03-pour (make-pour-problem :initial-state '(0 0 0)
				      :capacities '(12 8 3) :goals '(1))))
  ((setq ch03-node (breadth-first-graph-search ch03-pour)) *)
  ((member 1 (node-state ch03-node)) *)
  ((ch03-legal-path? ch03-pour ch03-node) *)
  "At most 13 * 9 * 4 = 468 states, and a solution of 3 actions, as in the"
  "community answer"
  ((ch03-reachable-count ch03-pour) (<= * 468))
  ((node-depth ch03-node) 3)
  ((ch03-path-of-states? ch03-pour '((0 0 0) (12 0 0) (4 8 0) (1 8 3))) *)

  ;; 3-Solving-Problems-By-Searching/ex_9
  "ch03-ex9: A* on the visibility graph of a polygon scene is optimal"
  ((abs (- (ch03-cost (A*-search
		       (make-path-planning-problem :scene *scene-4.17*)))
	   (ch03-cost (ch03-ucs-graph
		       (make-path-planning-problem :scene *scene-4.17*)))))
   (< * 1e-6))

  ;; 3-Solving-Problems-By-Searching/ex_11
  "ch03-ex11: missionaries and cannibals in 11 safe crossings"
  ((setq ch03-node (breadth-first-graph-search (make-cannibal-problem))))
  ((node-depth ch03-node) 11)
  ((every #'(lambda (s) (not (cannibals-can-eat? s))) (ch03-path ch03-node))
   *)
  ((node-depth (ch03-ucs-graph (make-cannibal-problem))) 11)
  "As in the community answer: 20 safe states, 16 reachable, and this"
  "optimal path, (m c b) on the starting bank"
  ((loop for m from 0 to 3
	 sum (loop for c from 0 to 3
		   sum (loop for b from 0 to 1
			     count (not (cannibals-can-eat?
					 (list m c b (- 3 m) (- 3 c) (- 1 b)))))))
   20)
  ((ch03-reachable-count (make-cannibal-problem)) 16)
  ((ch03-path-of-states?
    (make-cannibal-problem)
    (mapcar #'(lambda (s)
		(destructuring-bind (m c b) s
		  (list m c b (- 3 m) (- 3 c) (- 1 b))))
	    '((3 3 1) (3 1 0) (3 2 1) (3 0 0) (3 1 1) (1 1 0) (2 2 1) (0 2 0)
	      (0 3 1) (0 1 0) (1 1 1) (0 0 0))))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_17
  "ch03-ex17: depth-first can expand fewer nodes than A*; h = 0 is admissible"
  ((setq ch03-graph '((S (A . 1) (G . 10)) (A (B . 1) (G . 10)) (B) (G))))
  ((let ((dfs (make-ch03-graph-problem :initial-state 'S :goal 'G
				       :graph ch03-graph))
	 (astar (make-ch03-graph-problem :initial-state 'S :goal 'G
					 :graph ch03-graph)))
     (list (ch03-cost (depth-first-search dfs)) (ch03-cost (A*-search astar))
	   (problem-num-expanded dfs) (problem-num-expanded astar)))
   (and (= (second *) 10) (< (third *) (fourth *))))
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 17))
	  (every #'(lambda (s)
		     (= (ch03-cost (A*-search (make-ch03-zero-8-puzzle
					       :initial-state s)))
			(ch03-cost (A*-search (make-8-puzzle-problem
					       :initial-state s)))))
		 (ch03-random-8-puzzles 3 10)))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_18
  "ch03-ex18: the 2k/2k+1 state space with goal 11"
  ((setq ch03-p (make-ch03-binary-problem)))
  ((ch03-path (breadth-first-search ch03-p)) '(1 2 5 11))
  ((reverse (ch03-binary-problem-visited ch03-p))
   (equal * (iota 11 1)))
  ((setq ch03-p (make-ch03-binary-problem)))
  ((ch03-path (depth-limited-search ch03-p 3)) '(1 2 5 11))
  ((reverse (ch03-binary-problem-visited ch03-p))
   (equal * (ch03-dls-order 3 11)))
  ((setq ch03-p (make-ch03-binary-problem)))
  ((ch03-path (iterative-deepening-search ch03-p)) '(1 2 5 11))
  ((reverse (ch03-binary-problem-visited ch03-p))
   (equal * (loop for limit from 0 to 3
		  append (ch03-dls-order limit 11))))
  ((depth-limited-search (make-ch03-binary-problem) 2) :cut-off)

  ;; 3-Solving-Problems-By-Searching/ex_21
  "ch03-ex21: iterative lengthening search is optimal"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 21))
	  (every #'(lambda (s)
		     (= (ch03-cost (ch03-iterative-lengthening-search
				    (make-8-puzzle-problem :initial-state s)))
			(ch03-cost (uniform-cost-search
				    (make-8-puzzle-problem :initial-state s)))))
		 (ch03-random-8-puzzles 3 8)))
   *)
  ((every #'(lambda (map)
	      (= (ch03-cost (ch03-iterative-lengthening-search
			     (make-tsp-problem :map map)))
		 (ch03-cost (uniform-cost-search (make-tsp-problem :map map)))
		 (ch03-best-tour-cost map)))
	  (loop repeat 3 collect (random-tsp-map :n-cities 5)))
   *)
  "With unit costs the limits are 0, 1, ..., d: d + 1 iterations, as in the"
  "community answer (on its two instances, of cost 2 and 6)"
  ((ch03-with-8-puzzle-goal
    *ch03-python-goal*
    #'(lambda ()
	(mapcar #'(lambda (tiles)
		    (let ((node (ch03-iterative-lengthening-search
				 (make-8-puzzle-problem
				  :initial-state (apply #'8-puzzle-state tiles)))))
		      (list (ch03-cost node) *ch03-iterations*)))
		'((1 2 3 4 5 6 0 7 8) (4 1 3 7 2 5 0 8 6)))))
   '((2 3) (6 7)))

  ;; 3-Solving-Problems-By-Searching/ex_22
  "ch03-ex22: on a chain, iterative deepening expands n(n+1)/2 nodes and"
  "depth-first n"
  ((every #'(lambda (n)
	      (let ((dfs (make-ch03-chain-problem :goal n))
		    (ids (make-ch03-chain-problem :goal n)))
		(depth-first-search dfs)
		(iterative-deepening-search ids)
		(and (= (problem-num-expanded dfs) n)
		     (= (problem-num-expanded ids) (/ (* n (+ n 1)) 2)))))
	  '(1 5 10 20))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_24
  "ch03-ex24: the 3x3 vacuum world with dirt on the top row"
  ((setq ch03-node (A*-search (ch03-vacuum-3x3))) *)
  ((ch03-cost ch03-node)
   (= * (ch03-cost (ch03-ucs-graph (ch03-vacuum-3x3)))))
  ((ch03-vacuum-execute (problem-initial-state (ch03-vacuum-3x3))
			(solution-actions ch03-node))
   (and (null (vacuum-state-dirt *)) (vacuum-goalp *)))
  "The formulation of the community answer: rows and columns, Up, Down,"
  "Left, Right, and h the dirty squares plus the distance to the farthest"
  ((ch03-cost (ch03-a*-graph (ch03-grid-vacuum))) 7)
  ((ch03-cost (ch03-ucs-graph (ch03-grid-vacuum))) 7)
  ((h-cost (ch03-grid-vacuum) (problem-initial-state (ch03-grid-vacuum))) 5)
  "The plan of the community answer, (up suck left suck right right suck),"
  "is optimal; A* returns another plan of 7 actions, which differs from it"
  "only in the tie between going left or right first"
  ((let ((p (ch03-grid-vacuum)) (state nil))
     (setf state (problem-initial-state p))
     (dolist (a '(up suck left suck right right suck) (goal-test p state))
       (setf state (cdr (assoc a (successors p state))))))
   *)
  ((length (solution-actions (ch03-a*-graph (ch03-grid-vacuum)))) 7)
  "A* generates fewer nodes than breadth-first and uniform-cost graph"
  "search, as in the community answer (its counts, 64, 114 and 145, are"
  "those of the searches of aima-python, which test the goal and handle"
  "the frontier differently)"
  ((mapcar #'(lambda (search)
	       (let ((p (ch03-grid-vacuum)))
		 (funcall search p)
		 (ch03-grid-vacuum-problem-generated p)))
	   (list #'ch03-a*-graph #'breadth-first-graph-search #'ch03-ucs-graph))
   (and (< (first *) (second *)) (< (first *) (third *))))

  ;; 3-Solving-Problems-By-Searching/ex_26
  "ch03-ex26: RBFS and A* find solutions of equal cost"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 26))
	  (every #'(lambda (s)
		     (= (ch03-cost (recursive-best-first-search
				    (make-8-puzzle-problem :initial-state s)))
			(ch03-cost (A*-search
				    (make-8-puzzle-problem :initial-state s)))))
		 (ch03-random-8-puzzles 5 14)))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_27
  "ch03-ex27: A* from Lugoj to Bucharest"
  ((setq ch03-p (make-ch03-traced-romanian-problem :initial-state 'Lugoj)))
  ((ch03-cost (A*-search ch03-p))
   (= * (ch03-cost (uniform-cost-search
		    (make-romanian-problem :initial-state 'Lugoj)))))
  ((apply #'<= (reverse (ch03-traced-romanian-problem-fs ch03-p))) *)
  "As in the community answer: the order of expansion (this map spells"
  "Drobeta as Dobreta), and the cost"
  ((reverse (ch03-traced-romanian-problem-states ch03-p))
   '(Lugoj Mehadia Dobreta Craiova Timisoara Pitesti))
  ((ch03-cost (A*-search (make-romanian-problem :initial-state 'Lugoj))) 504)

  ;; 3-Solving-Problems-By-Searching/ex_29
  "ch03-ex29: with an admissible but inconsistent h, A* graph search"
  "returns a costlier path than uniform-cost search"
  ((setq ch03-graph '((S (A . 1) (C . 3)) (A (C . 1)) (C (G . 3)) (G))
	 ch03-h '((S . 0) (A . 4) (C . 0) (G . 0))))
  ((every #'(lambda (s)
	      (<= (cdr (assoc s ch03-h))
		  (ch03-cost (ch03-ucs-graph
			      (make-ch03-graph-problem :initial-state s :goal 'G
						       :graph ch03-graph)))))
	  '(S A C G))
   *)
  ((> (cdr (assoc 'A ch03-h)) (+ 1 (cdr (assoc 'C ch03-h)))) *)
  ((list (ch03-cost (ch03-a*-graph
		     (make-ch03-graph-problem :initial-state 'S :goal 'G
					      :graph ch03-graph :h ch03-h)))
	 (ch03-cost (ch03-ucs-graph
		     (make-ch03-graph-problem :initial-state 'S :goal 'G
					      :graph ch03-graph))))
   (> (first *) (second *)))

  ;; 3-Solving-Problems-By-Searching/ex_31
  "The graph of the community answer: h(A) = 11 is admissible but"
  "inconsistent on the edge A -> C, and A* returns 14 instead of 12 along"
  "S, B, C, G"
  ((setq ch03-graph '((S (A . 1) (B . 1)) (A (C . 1)) (B (C . 3)) (C (G . 10))
		      (G))
	 ch03-h '((S . 0) (A . 11) (B . 0) (C . 0) (G . 0))))
  ((ch03-cost (ch03-ucs-graph (make-ch03-graph-problem
			       :initial-state 'S :goal 'G :graph ch03-graph)))
   12)
  ((ch03-path (ch03-a*-graph (make-ch03-graph-problem
			      :initial-state 'S :goal 'G :graph ch03-graph
			      :h ch03-h)))
   '(S B C G))
  ((ch03-cost (ch03-a*-graph (make-ch03-graph-problem
			      :initial-state 'S :goal 'G :graph ch03-graph
			      :h ch03-h)))
   14)
  "ch03-ex31: f = (2-w)g + wh is uniform-cost search at w=0 and A* at w=1"
  ((flet ((weighted (w)
	    (ch03-cost (best-first-search
			(make-romanian-problem)
			#'(lambda (n) (+ (* (- 2 w) (node-g-cost n))
					 (* w (node-h-cost n))))))))
     (list (weighted 0) (weighted 1)))
   (equal * (list (ch03-cost (uniform-cost-search (make-romanian-problem)))
		  (ch03-cost (A*-search (make-romanian-problem))))))

  ;; 3-Solving-Problems-By-Searching/ex_32
  "ch03-ex32: on an open grid, A* expands only the bounding rectangle"
  ((setq ch03-p (make-ch03-traced-grid-problem :width 30 :height 30
					      :initial-state '(10 10)
					      :goal '(14 13))))
  ((ch03-cost (A*-search ch03-p))
   (= * (x+y-distance '(10 10) '(14 13))
      (node-depth (breadth-first-graph-search
		   (make-grid-problem :width 30 :height 30
				      :initial-state '(10 10)
				      :goal '(14 13))))))
  ((every #'(lambda (s) (and (<= 10 (first s) 14) (<= 10 (second s) 13)))
	  (ch03-traced-grid-problem-expanded ch03-p))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_34
  "ch03-ex34: two knights, A* with the max of single-knight distances"
  ((let* ((start '((0 0) (5 5)))
	  (goal '((5 5) (0 0)))
	  (tables (mapcar #'ch03-knight-distances goal)))
     (list (ch03-cost (A*-search (make-ch03-knights-problem
				  :initial-state start :goal goal
				  :tables tables)))
	   (node-depth (breadth-first-graph-search
			(make-ch03-knights-problem :initial-state start
						   :goal goal)))))
   (= (first *) (second *)))

  ;; 3-Solving-Problems-By-Searching/ex_35
  "On the 5x5 board of the community answer both instances take 4 actions,"
  "and the sum of the single-knight costs, 6, overestimates"
  ((let ((*ch03-knight-board* 5))
     (mapcar #'(lambda (pair)
		 (node-depth (breadth-first-graph-search
			      (make-ch03-knights-problem
			       :initial-state (first pair) :goal (second pair)))))
	     '((((0 0) (1 0)) ((4 4) (3 4))) (((0 0) (4 4)) ((4 4) (0 0))))))
   '(4 4))
  ((let ((*ch03-knight-board* 5))
     (+ (gethash '(0 0) (ch03-knight-distances '(4 4)))
	(gethash '(1 0) (ch03-knight-distances '(3 4)))))
   6)
  "ch03-ex35: greedy best-first between Iasi and Fagaras: both directions"
  "find the optimal cost, but from Iasi the search first goes astray (to"
  "Neamt), while from Fagaras it expands only the nodes of the path."
  ((setq ch03-if (make-romanian-problem :initial-state 'Iasi :goal 'Fagaras)
	 ch03-fi (make-romanian-problem :initial-state 'Fagaras :goal 'Iasi)))
  ((list (ch03-greedy-graph ch03-if) (ch03-greedy-graph ch03-fi))
   (and (= (ch03-cost (first *)) (ch03-romania-cost 'Iasi 'Fagaras))
	(= (ch03-cost (second *)) (ch03-romania-cost 'Fagaras 'Iasi))
	(> (problem-num-expanded ch03-if) (node-depth (first *)))
	(= (problem-num-expanded ch03-fi) (node-depth (second *)))))
  "As in the community answer: graph search still finds the optimal 530"
  ((list (ch03-cost (ch03-greedy-graph
		     (make-romanian-problem :initial-state 'Iasi :goal 'Fagaras)))
	 (ch03-romania-cost 'Iasi 'Fagaras))
   '(530 530))

  ;; 3-Solving-Problems-By-Searching/ex_36
  "ch03-ex36: A* with twice the Manhattan distance can be suboptimal"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 36))
	  (setq ch03-pairs
		(loop for i from 1 to 30
		      for s = (random-8-puzzle-state 40)
		      collect (list (ch03-cost (A*-search
						(make-ch03-double-8-puzzle
						 :initial-state s)))
				    (ch03-cost (A*-search
						(make-8-puzzle-problem
						 :initial-state s))))))))
  ((every #'(lambda (pair) (<= (second pair) (first pair) (* 2 (second pair))))
	  ch03-pairs)
   *)
  ((some #'(lambda (pair) (> (first pair) (second pair))) ch03-pairs) *)
  "As in the community answer, on its instance (4 3 0 5 2 8 7 6 1): the"
  "Manhattan distance 12, the optimal cost 16, and 18 with twice h"
  ((ch03-with-8-puzzle-goal
    *ch03-python-goal*
    #'(lambda ()
	(let ((s (8-puzzle-state 4 3 0 5 2 8 7 6 1)))
	  (list (h-cost (make-8-puzzle-problem :initial-state s) s)
		(ch03-cost (A*-search (make-8-puzzle-problem :initial-state s)))
		(ch03-cost (A*-search (make-ch03-double-8-puzzle
				       :initial-state s)))))))
   '(12 16 18))

  ;; 3-Solving-Problems-By-Searching/ex_37
  "ch03-ex37: the straight-line distance is consistent and admissible on"
  "Romania; raising one value to the true cost makes it inconsistent"
  ((setq ch03-cities (mapcar #'car *romania-map*)))
  ((every #'(lambda (a)
	      (every #'(lambda (b)
			 (<= (ch03-sld a 'Bucharest)
			     (+ (ch03-road a b) (ch03-sld b 'Bucharest))))
		     (ch03-neighbors a)))
	  ch03-cities)
   *)
  ((setq ch03-true (mapcar #'(lambda (c)
			       (cons c (ch03-romania-cost c 'Bucharest)))
			   ch03-cities)))
  ((every #'(lambda (c) (<= (ch03-sld c 'Bucharest) (cdr (assoc c ch03-true))))
	  ch03-cities)
   *)
  ((setq ch03-h (mapcar #'(lambda (c)
			    (cons c (if (eq c 'Arad)
					(cdr (assoc c ch03-true))
				      (ch03-sld c 'Bucharest))))
			ch03-cities)))
  ((every #'(lambda (c) (<= (cdr (assoc c ch03-h)) (cdr (assoc c ch03-true))))
	  ch03-cities)
   *)
  ((some #'(lambda (b) (> (cdr (assoc 'Arad ch03-h))
			  (+ (ch03-road 'Arad b) (cdr (assoc b ch03-h)))))
	 (ch03-neighbors 'Arad))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_38
  "ch03-ex38: A* with the MST heuristic finds the best tour"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 38))
	  (setq ch03-maps (loop repeat 3 collect (random-tsp-map :n-cities 5)))))
  ((every #'(lambda (map)
	      (= (ch03-cost (A*-search (ch03-make-mst-tsp map)))
		 (ch03-best-tour-cost map)))
	  ch03-maps)
   *)
  ((every #'(lambda (map)
	      (let ((node (A*-search (ch03-make-mst-tsp map))))
		(every #'(lambda (state)
			   (let ((cities (ch03-mst-cities state)))
			     (>= (+ (ch03-mst-weight cities map)
				    (/ (length cities) 2))
				 (straight-distance
				  (find-city (tsp-city-name state) map)
				  (find-city (tsp-start state) map)))))
		       (ch03-path node))))
	  ch03-maps)
   *)

  ;; 3-Solving-Problems-By-Searching/ex_39
  "ch03-ex39: Gaschnig's heuristic lies between misplaced tiles and the cost"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 39))
	  (every #'(lambda (s)
		     (<= (misplaced-tiles s)
			 (ch03-gaschnig s)
			 (ch03-cost (A*-search (make-8-puzzle-problem
						:initial-state s)))))
		 (ch03-random-8-puzzles 10 20)))
   *)
  ((ch03-gaschnig *8-puzzle-goal*) 0)
  "As in the community answer, on its instance (1 5 6 4 2 3 7 0 8): the"
  "misplaced tiles, Manhattan, Gaschnig and the optimal cost"
  ((ch03-with-8-puzzle-goal
    *ch03-python-goal*
    #'(lambda ()
	(let ((s (8-puzzle-state 1 5 6 4 2 3 7 0 8)))
	  (list (misplaced-tiles s)
		(h-cost (make-8-puzzle-problem :initial-state s) s)
		(ch03-gaschnig s)
		(ch03-cost (A*-search (make-8-puzzle-problem :initial-state s)))))))
   '(5 5 7 13))

  ;; 3-Solving-Problems-By-Searching/ex_40
  "ch03-ex40: every 8-puzzle heuristic gives the optimal cost; Manhattan"
  "expands the fewest nodes"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 40))
	  (setq ch03-runs
		(mapcar #'(lambda (s)
			    (mapcar #'(lambda (p)
					(list (ch03-cost (A*-search p))
					      (problem-num-expanded p)))
				    (list (make-8-puzzle-problem :initial-state s)
					  (make-ch03-misplaced-8-puzzle
					   :initial-state s)
					  (make-ch03-zero-8-puzzle
					   :initial-state s))))
			(ch03-random-8-puzzles 4 12)))))
  ((every #'(lambda (run) (= (first (first run)) (first (second run))
			     (first (third run))))
	  ch03-runs)
   *)
  ((mapcar #'(lambda (i) (reduce #'+ ch03-runs
				 :key #'(lambda (run) (second (nth i run)))))
	   '(0 1 2))
   (<= (first *) (second *) (third *)))
  "With the goal of Nilsson's sequence score (the blank in the centre, the"
  "goal of this code), 181440 states are reachable and the farthest are 30"
  "moves away, as in the community answer"
  ((ch03-8-puzzle-radius) '(181440 30))

  ;; 3-Solving-Problems-By-Searching/ex_2
  "ch03-ex2: the sequence-rewriting puzzle by breadth-first search"
  ((setq ch03-rw (make-ch03-rewriting-problem :initial-state "ABBC")))
  ((ch03-path (breadth-first-graph-search ch03-rw)) '("ABBC" "AEC" "AC" "E"))
  "The path above is the one of the community answer, which uses the"
  "equalities left to right only: then 58 strings are reachable from"
  "ABABAECCEC"
  ((let ((*ch03-rewrite-rules* '(("AC" . "E") ("AB" . "BC") ("BB" . "E"))))
     (ch03-reachable-count
      (make-ch03-rewriting-problem :initial-state "ABABAECCEC")))
   58)
  ((ch03-legal-path? ch03-rw (breadth-first-graph-search ch03-rw)) *)
  "From ABABAECCEC the reachable space is finite and does not contain E:"
  ((breadth-first-graph-search
    (make-ch03-rewriting-problem :initial-state "ABABAECCEC"))
   nil)

  ;; 3-Solving-Problems-By-Searching/ex_3
  "ch03-ex3: a maze by cells and by turning points: same exit cost, fewer"
  "states"
  ((setq ch03-maze-start (ch03-maze-key 3 3)
	 ch03-maze-exit (ch03-maze-key 8 4)))
  ((setq ch03-maze-cost
	 (ch03-cost (ch03-ucs-graph
		     (make-ch03-maze-problem :initial-state ch03-maze-start
					     :goal ch03-maze-exit))))
   *)
  ((node-depth (breadth-first-graph-search
		(make-ch03-maze-problem :initial-state ch03-maze-start
					:goal ch03-maze-exit)))
   (eql * ch03-maze-cost))
  ((ch03-cost (ch03-ucs-graph
	       (make-ch03-graph-problem
		:initial-state ch03-maze-start :goal ch03-maze-exit
		:graph (ch03-turning-graph ch03-maze-start ch03-maze-exit))))
   (eql * ch03-maze-cost))
  ((< (length (ch03-turning-graph ch03-maze-start ch03-maze-exit))
      (length (ch03-maze-cells)))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_20
  "ch03-ex20: iterative deepening with an in-place RESULT and undo finds the"
  "depth of the copying version"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 20))
	  (every #'(lambda (s)
		     (eql (ch03-in-place-ids s)
			  (node-depth (iterative-deepening-search
				       (make-8-puzzle-problem
					:initial-state s)))))
		 (ch03-random-8-puzzles 4 8)))
   *)

  ;; 3-Solving-Problems-By-Searching/ex_33
  "ch03-ex33: n vehicles: A* with the largest per-vehicle bound returns the"
  "breadth-first cost; the plain Manhattan bound overestimates for n = 3"
  ((setq ch03-v2-depth (node-depth (breadth-first-graph-search
				     (ch03-make-vehicles 2)))
	 ch03-v3-depth (node-depth (breadth-first-graph-search
				     (ch03-make-vehicles 3))))
   *)
  ((ch03-cost (A*-search (ch03-make-vehicles 2 t))) (eql * ch03-v2-depth))
  ((ch03-cost (A*-search (ch03-make-vehicles 3 t))) (eql * ch03-v3-depth))
  ((ch03-cost (A*-search (ch03-make-vehicles 2))) (eql * ch03-v2-depth))
  ((setq ch03-vcosts (ch03-vehicle-costs (ch03-make-vehicles 3))))
  ((gethash (problem-initial-state (ch03-make-vehicles 3)) ch03-vcosts)
   (eql * ch03-v3-depth))
  ((let ((p (ch03-make-vehicles 3 t)))
     (loop for s being the hash-keys of ch03-vcosts
	   always (<= (h-cost p s) (gethash s ch03-vcosts))))
   *)
  ((let ((p (ch03-make-vehicles 3)))
     (loop for s being the hash-keys of ch03-vcosts
	   thereis (> (h-cost p s) (gethash s ch03-vcosts))))
   *)
  "As in the community answer, for n = 3: with vehicle 2 on its goal,"
  "vehicle 1 hops over it while vehicle 3 moves up, so the true cost 1 is"
  "below the largest Manhattan distance 2"
  ((setq ch03-p (ch03-make-vehicles 3)
	 ch03-v '((0 2) (1 2) (0 1))))
  ((member (problem-goal ch03-p) (successors ch03-p ch03-v)
	   :key #'cdr :test #'equal)
   *)
  ((ch03-vehicle-distances ch03-p ch03-v) '(2 0 1))
  ;; 3-Solving-Problems-By-Searching/ex_7
  "ch03-ex7: the states of the incremental n-queens formulation, and the"
  "cube root of n!, a lower bound of the states of the better formulation"
  ((ch03-queens-states 8) 2057)		; as in the community answer
  ((ch03-queens-states 10) 35539)	; as in the community answer
  ((round (expt (float (ch03-factorial 8) 1d0) (/ 1d0 3))) 34)
  ((round (expt (float (ch03-factorial 10) 1d0) (/ 1d0 3))) 154)
  ((loop for n from 1 below 40
	 always (>= (expt (loop for i from 0 below (floor (+ n 2) 3)
				for f = (- n (* 3 i))
				for p = f then (* p f)
				finally (return p))
			  3)
		    (ch03-factorial n)))
   *)
  "6.7e9, 6.4e10 and 6.4e11 for n = 28, 30, 32, as in the community answer"
  ((mapcar #'(lambda (n e)
	       (round (expt (float (ch03-factorial n) 1d0) (/ 1d0 3))
		      (expt 10d0 e)))
	   '(28 30 32) '(8 9 10))
   '(67 64 64))

  ;; 3-Solving-Problems-By-Searching/ex_19
  "ch03-ex19: the wooden railway pieces, as in the community answer:"
  "pegs and holes, the open connectors, and the bound on the layouts"
  ((setq ch03-pieces '((straight 12 1 1) (curved 16 1 1) (fork1 2 2 1)
		       (fork2 2 1 2))
	 ch03-pegs (loop for (nil n p) in ch03-pieces sum (* n p))
	 ch03-holes (loop for (nil n nil h) in ch03-pieces sum (* n h))))
  ((list ch03-pegs ch03-holes) '(34 34))
  ((list (- ch03-pegs 2) (- ch03-holes 1)) '(32 33))
  ((list (- ch03-pegs 1) (- ch03-holes 2)) '(33 32))
  ((setq ch03-open (+ 2 (second (assoc 'fork1 ch03-pieces))
		      (second (assoc 'fork2 ch03-pieces))))
   6)
  ((setq ch03-bound (loop for k from 1 below 32
			  for f = (* ch03-open 4 (- 32 k))
			  for p = f then (* p f)
			  finally (return p)))
   (= * (* (expt 24 31) (ch03-factorial 31))))
  ((round ch03-bound (expt 10 76)) 5)
  ((setq ch03-identical (* (ch03-factorial 12) (ch03-factorial 16) 2 2))
   (= (round * (expt 10 22)) 4))
  ((round (/ ch03-bound ch03-identical) (expt 10 54)) 1)

  ;; 3-Solving-Problems-By-Searching/ex_30
  "ch03-ex30: as in the community answer, on a binary tree of depth d with"
  "steps of cost 2 and every leaf a goal, with h = h* - 1 off the goals A*"
  "expands all the 2^d - 1 nodes above the goals"
  ((loop for d from 1 to 7
	 always (let* ((p (make-ch03-binary-tree-problem :d d))
		       (node (ch03-a*-graph p)))
		  (and (= (ch03-cost node) (* 2 d))
		       (= (problem-num-expanded p) (- (expt 2 d) 1)))))
   *)
  )
