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

  ;; 4-Beyond-Classical-Search/ex_10
  "ch04-ex10: the sensorless erratic vacuum world from all 8 states has no"
  "plan"
  ((ch04-belief-cost (make-erratic-vacuum-problem) (ch04-all-vacuum-states))
   (null *))

  ;; 4-Beyond-Classical-Search/ex_11
  "ch04-ex11: nor from the 4 states with the agent in A"
  ((ch04-belief-cost (make-erratic-vacuum-problem)
		     (remove 'B (ch04-all-vacuum-states) :key #'first))
   (null *))
  )
