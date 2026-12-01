;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: robotics/test-exercises-ch25.lisp

;;;; Tests of the exercises of chapter 25

(defun ch25-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed)

;;; One resampling step: N particles drawn uniformly from the states A and
;;; B, weighted by the likelihoods 0.8 and 0.2 of the evidence, and one
;;; particle resampled; the true posterior of A is 0.8.

(defun ch25-binomial (n k)
  (let ((c 1))
    (loop for i from 1 to k
	  do (setf c (/ (* c (+ (- n k) i)) i)))
    c))

(defun ch25-resampled-a-probability (n)
  "P(the resampled particle is A), exactly, summing over the number k of
  particles in A."
  (loop for k from 1 to n
	sum (* (/ (ch25-binomial n k) (expt 2 n))
	       (/ (* 4/5 k) (+ (* 4/5 k) (* 1/5 (- n k)))))))

(defun ch25-resample-once (n)
  (let ((particles (loop repeat n collect (if (< (random 1.0) 0.5) 'a 'b))))
    (first (weighted-sample-with-replacement
	    1 particles (mapcar #'(lambda (p) (if (eq p 'a) 0.8 0.2)) particles)))))

;;; A small map, with the motion and sensor models of the robotics tests

(defparameter *ch25-map*
  (make-array '(6 7) :initial-contents '((0 0 0 0 0 0 0)
					 (0 1 1 0 0 1 0)
					 (0 0 0 0 0 1 0)
					 (0 1 0 0 0 0 0)
					 (0 1 0 1 1 0 0)
					 (0 0 0 0 0 0 1))))

(defun ch25-motion (state v w)
  "Turn W quarter turns clockwise, then move by V, relative to the new
  orientation."
  (let ((orientation (mod (+ (third state) w) 4)))
    (let ((step (rotate-clockwise v orientation)))
      (list (+ (first state) (first step)) (+ (second state) (second step))
	    orientation))))

(defun ch25-sensor (z z*)
  (cond ((= z z*) 0.8) ((<= (abs (- z z*)) 2) 0.05) (t 0)))

(defun ch25-scan (state)
  (loop for j below 4 collect (grid-ray-cast j state *ch25-map*)))

(defun ch25-localize (pose moves n)
  "Run Monte Carlo localization with N particles while the robot, starting
  at POSE, makes the MOVES ((v w) ...), sensing exactly after each; return
  the true final pose and the particles."
  (let ((particles nil))
    (dolist (a moves (values pose particles))
      (setf pose (ch25-motion pose (first a) (second a))
	    particles (monte-carlo-localization a (ch25-scan pose) n #'ch25-motion
						#'ch25-sensor *ch25-map* particles)))))

;;; Occupancy grids: 2-D arrays of booleans, t for an obstacle.

(defun ch25-random-grid (rows cols p)
  (let ((grid (make-array (list rows cols))))
    (dotimes (r rows grid)
      (dotimes (c cols)
	(setf (aref grid r c) (< (random 1.0) p))))))

(defun ch25-neighbours (grid cell)
  "The 4-neighbours of CELL inside GRID."
  (destructuring-bind (r c) cell
    (loop for (dr dc) in '((1 0) (-1 0) (0 1) (0 -1))
	  for n = (list (+ r dr) (+ c dc))
	  when (and (< -1 (first n) (array-dimension grid 0))
		    (< -1 (second n) (array-dimension grid 1)))
	    collect n)))

(defun ch25-components (grid)
  "A hash table from each obstacle cell to the label of its 4-connected
  obstacle."
  (let ((labels (make-hash-table :test #'equal))
	(k 0))
    (dotimes (r (array-dimension grid 0) labels)
      (dotimes (c (array-dimension grid 1))
	(when (and (aref grid r c) (not (gethash (list r c) labels)))
	  (incf k)
	  (setf (gethash (list r c) labels) k)
	  (let ((frontier (list (list r c))))
	    (loop while frontier
		  do (dolist (n (ch25-neighbours grid (pop frontier)))
		       (when (and (aref grid (first n) (second n))
				  (not (gethash n labels)))
			 (setf (gethash n labels) k)
			 (push n frontier))))))))))

(defun ch25-voronoi (grid)
  "The free cells as far, in grid steps, from two different obstacles as
  from the nearest one: a wavefront from every obstacle cell, labelled by
  obstacle."
  (let ((labels (ch25-components grid))
	(dist (make-hash-table :test #'equal))
	(owner (make-hash-table :test #'equal))
	(queue (make-empty-queue)))
    (maphash #'(lambda (cell k)
		 (setf (gethash cell dist) 0
		       (gethash cell owner) (list k))
		 (enqueue-at-end queue (list cell)))
	     labels)
    (loop until (empty-queue? queue)
	  do (let ((cell (remove-front queue)))
	       (dolist (n (ch25-neighbours grid cell))
		 (multiple-value-bind (d found) (gethash n dist)
		   (cond ((not found)
			  (setf (gethash n dist) (+ 1 (gethash cell dist))
				(gethash n owner) (copy-list (gethash cell owner)))
			  (enqueue-at-end queue (list n)))
			 ((= d (+ 1 (gethash cell dist)))
			  (setf (gethash n owner)
				(union (gethash n owner) (gethash cell owner)))))))))
    (let ((cells nil))
      (maphash #'(lambda (cell owners)
		   (when (and (not (aref grid (first cell) (second cell)))
			      (> (length owners) 1))
		     (push cell cells)))
	       owner)
      cells)))

(defun ch25-equidistant-p (grid labels r c)
  "By brute force: is the free cell (R C) at the same Manhattan distance
  from its two nearest obstacles?"
  (declare (ignore grid))
  (let ((nearest (make-hash-table)))
    (maphash #'(lambda (cell k)
		 (let ((d (+ (abs (- (first cell) r)) (abs (- (second cell) c)))))
		   (setf (gethash k nearest) (min d (gethash k nearest d)))))
	     labels)
    (let ((best (sort (loop for d being the hash-values of nearest collect d) #'<)))
      (and (> (length best) 1) (= (first best) (second best))))))

(defun ch25-voronoi-agrees-p (grid)
  (let ((labels (ch25-components grid))
	(cells (ch25-voronoi grid)))
    (loop for r below (array-dimension grid 0)
	  always (loop for c below (array-dimension grid 1)
		       always (or (aref grid r c)
				  (eq (not (member (list r c) cells :test #'equal))
				      (not (ch25-equidistant-p grid labels r c))))))))

;;; An unknown maze as an online search problem: in each free cell the robot
;;; senses which of its neighbours are free (the applicable actions).

(defstructure (ch25-maze-problem (:include problem))
  (grid nil))

(defmethod successors ((problem ch25-maze-problem) state)
  (let ((grid (ch25-maze-problem-grid problem)))
    (loop for action in '(down up right left)
	  for (dr dc) in '((1 0) (-1 0) (0 1) (0 -1))
	  for n = (list (+ (first state) dr) (+ (second state) dc))
	  when (and (< -1 (first n) (array-dimension grid 0))
		    (< -1 (second n) (array-dimension grid 1))
		    (not (aref grid (first n) (second n))))
	    collect (cons action n))))

(defun ch25-reachable (problem start)
  (let ((seen (list start))
	(frontier (list start)))
    (loop while frontier
	  do (dolist (n (mapcar #'cdr (successors problem (pop frontier))))
	       (unless (member n seen :test #'equal)
		 (push n seen)
		 (push n frontier))))
    seen))

(defun ch25-maze-runs (count)
  "Run online DFS on COUNT random 8x8 mazes where the goal is reachable;
  return, for each, the final state, the goal, the number of steps and the
  bound 2 * (moves between reachable cells): each move is tried once and
  backtracked at most once."
  (loop with runs = nil
	until (= (length runs) count)
	do (let ((grid (ch25-random-grid 8 8 0.3)))
	     (setf (aref grid 0 0) nil (aref grid 7 7) nil)
	     (let* ((problem (make-ch25-maze-problem :initial-state '(0 0)
						     :goal '(7 7) :grid grid))
		    (free (ch25-reachable problem '(0 0))))
	       (when (member '(7 7) free :test #'equal)
		 (let ((bound (* 2 (loop for cell in free
					 sum (length (successors problem cell))))))
		   (multiple-value-bind (state actions)
		       (run-online-agent (make-online-dfs-agent-program problem)
					 problem (+ bound 1))
		     (push (list state '(7 7) (length actions) bound) runs))))))
	finally (return runs)))

;;; Exercise 25.4: the sliding blocks with the potential of the exercise,
;;; and with an extra term that rewards A for leaving the path of B
;;; (|x| >= 5/2) while B has not gone past A.

(defparameter *ch25-sliding*
  (make-sliding-manipulators-problem '(-1/2 7) '(-1/2 -7)))

(defparameter *ch25-sliding-helped*
  (make-sliding-manipulators-problem
   '(-1/2 7) '(-1/2 -7)
   :potential #'(lambda (state)
		  (+ (sliding-manipulators-default-potential *ch25-sliding* state)
		     (if (> (second state) -2)
			 (* 10 (max 0 (- 5/2 (abs (first state)))))
		       0)))))

(defun ch25-climb (problem)
  "The state where hill climbing stops."
  (node-state (nth-value 1 (hill-climbing-search problem))))

;;;; Helpers for the values of the community answers

(defparameter *ch25-sensor* '(4/5 2/5 1/10 1/10)
  "P(z | x_i) of the four states of the community answer of exercise 25.1.")

(defun ch25-compositions (n k)
  "The lists of K nonnegative integers adding up to N."
  (if (= k 1)
      (list (list n))
    (loop for first from 0 to n
	  nconc (mapcar #'(lambda (rest) (cons first rest)) (ch25-compositions (- n first) (- k 1))))))

(defun ch25-resampled-distribution (n)
  "The exact distribution of one particle resampled from N particles drawn
  uniformly among the four states and weighted by P(z | x), summing over
  the counts of the particles in each state."
  (let ((dist (make-list 4 :initial-element 0)))
    (dolist (counts (ch25-compositions n 4) dist)
      (let ((ways (/ (ch25-multinomial n counts) (expt 4 n)))
	    (total (loop for c in counts for s in *ch25-sensor* sum (* c s))))
	(setf dist (loop for d in dist for c in counts for s in *ch25-sensor*
			 collect (+ d (* ways (/ (* c s) total)))))))))

(defun ch25-multinomial (n counts)
  "The multinomial coefficient n! / (c_1! ... c_k!)."
  (let ((result 1) (m 0))
    (dolist (c counts result)
      (loop for i from 1 to c
	    do (incf m)
	       (setf result (/ (* result m) i))))))

(defun ch25-greedy-walk (problem limit)
  "The steps of the memoryless controller that moves to a free neighbour
  closer to the goal, else to the first free one, or nil within LIMIT."
  (let ((state (problem-initial-state problem)) (goal (problem-goal problem)))
    (flet ((distance (cell) (+ (abs (- (first cell) (first goal))) (abs (- (second cell) (second goal))))))
      (loop for steps from 0 below limit
	    do (when (equal state goal) (return steps))
	       (let* ((next (mapcar #'cdr (successors problem state)))
		      (closer (remove-if-not #'(lambda (n) (< (distance n) (distance state))) next)))
		 (setf state (first (or closer next))))
	    finally (return nil)))))

(defun ch25-free-space-steps (problem)
  "The steps of the deliberate controller: plan by breadth-first search with
  the cells not yet sensed as occupied taken as free, take one step, sense,
  replan."
  (let* ((grid (ch25-maze-problem-grid problem))
	 (rows (array-dimension grid 0)) (cols (array-dimension grid 1))
	 (goal (problem-goal problem))
	 (state (problem-initial-state problem))
	 (occupied nil) (steps 0))
    (flet ((neighbours (cell)
	     (loop for (dr dc) in '((1 0) (-1 0) (0 1) (0 -1))
		   for n = (list (+ (first cell) dr) (+ (second cell) dc))
		   when (and (< -1 (first n) rows) (< -1 (second n) cols)) collect n)))
      (loop until (equal state goal)
	    do (dolist (n (neighbours state))
		 (when (aref grid (first n) (second n)) (pushnew n occupied :test #'equal)))
	       (let ((parent (list (cons state nil))) (frontier (list state)))
		 (loop while frontier
		       do (let ((cell (pop frontier)))
			    (dolist (n (neighbours cell))
			      (unless (or (member n occupied :test #'equal) (assoc n parent :test #'equal))
				(push (cons n cell) parent)
				(setf frontier (append frontier (list n)))))))
		 (unless (assoc goal parent :test #'equal) (return-from ch25-free-space-steps nil))
		 (let ((cell goal))
		   (loop until (equal (cdr (assoc cell parent :test #'equal)) state)
			 do (setf cell (cdr (assoc cell parent :test #'equal))))
		   (setf state cell)
		   (incf steps))))
      steps)))

(deftest exercises-ch25
  "Test the exercises of chapter 25"

  ;; 25-Robotics/ex_1
  "ch25-ex01: the resampled particle follows the exact distribution, which"
  "approaches the posterior as N grows"
  ((mapcar #'ch25-resampled-a-probability '(1 2 3 10 50))
   (and (= (first *) 1/2)
	(loop for (p q) on * while q always (< p q))
	(< (abs (- (car (last *)) 4/5)) 0.01)))
  ((progn
     (ch25-seed 1)
     (loop for n in '(1 2 3 5)
	   always (< (abs (- (/ (loop repeat 4000 count (eq (ch25-resample-once n) 'a)) 4000)
			     (ch25-resampled-a-probability n)))
		     0.03)))
   t)

  "As in the community answer, with the four states of likelihoods 0.8,"
  "0.4, 0.1, 0.1: Q_N and KL(Q_N, P), KL(P, Q_N) for N = 2, 5, 10"
  ((let ((posterior (mapcar #'(lambda (s) (/ s 7/5)) *ch25-sensor*)))
     (mapcar #'(lambda (n)
		 (let ((q (ch25-resampled-distribution n)))
		   (list (mapcar #'(lambda (x) (/ (round (* 10000 x)) 10000)) q)
			 (/ (round (* 10000 (loop for a in q for b in posterior sum (* a (log (float (/ a b) 1d0))))))
			    10000)
			 (/ (round (* 10000 (loop for a in q for b in posterior sum (* b (log (float (/ b a) 1d0))))))
			    10000))))
	     '(2 5 10)))
   '(((3681/10000 3042/10000 1639/10000 1639/10000) 1293/10000 1149/10000)
     ((4886/10000 3115/10000 1000/10000 1000/10000) 176/10000 168/10000)
     ((5328/10000 3006/10000 833/10000 833/10000) 36/10000 35/10000)))

  ;; 25-Robotics/ex_2
  "ch25-ex02: Monte Carlo localization concentrates the particles at the pose"
  ((progn
     (ch25-seed 2)
     (multiple-value-list
      (ch25-localize '(5 0 0) '(((0 0) 0) ((-1 0) 0) ((-1 0) 0) ((-1 0) 0) ((-1 0) 1))
		     2000)))
   (destructuring-bind (pose particles) *
     (and (equal pose '(2 1 1))
	  (> (/ (count-if #'(lambda (s) (and (= (first s) (first pose))
					     (= (second s) (second pose))))
			  particles)
		(length particles))
	     0.5))))

  ;; 25-Robotics/ex_4
  "ch25-ex04: hill climbing on the potential stops with B above A, at a"
  "local minimum, while the extra term leads it to the goal; ties are broken"
  "at random, so on 20 seeds"
  ((loop for seed from 0 below 20
	 always (progn
		  (ch25-seed seed)
		  (let ((stuck (ch25-climb *ch25-sliding*)))
		    (and (not (equal stuck '(-1/2 -7)))
			 (> (second stuck) 2)
			 (every #'(lambda (successor)
				    (> (h-cost *ch25-sliding* (cdr successor))
				       (h-cost *ch25-sliding* stuck)))
				(successors *ch25-sliding* stuck))
			 (equal (ch25-climb *ch25-sliding-helped*)
				'(-1/2 -7))))))
   t)

  "As in the community answer: B stops just above A, at (-1/2, 5/2) of"
  "potential 94.25, from the start of potential 196.04"
  ((progn (ch25-seed 0)
	  (let ((stuck (ch25-climb *ch25-sliding*)))
	    (list stuck (h-cost *ch25-sliding* stuck)
		  (h-cost *ch25-sliding* '(-1/2 7)))))
   (and (equal (first *) '(-1/2 5/2)) (approximately-equal (second *) 94.25 1e-6)
	(approximately-equal (third *) 196.04 0.005)))

  ;; 25-Robotics/ex_7
  "ch25-ex07: the wavefront Voronoi cells are exactly the free cells"
  "equidistant from their two nearest obstacles"
  ((progn
     (ch25-seed 7)
     (loop repeat 10
	   for grid = (ch25-random-grid 9 9 0.15)
	   when (> (length (remove-duplicates
			    (loop for k being the hash-values of (ch25-components grid)
				  collect k)))
		   1)
	     collect (ch25-voronoi-agrees-p grid)))
   (and * (every #'identity *)))
  "Two single-cell obstacles in a row: the cells halfway between them"
  ((let ((grid (make-array '(3 5) :initial-element nil)))
     (setf (aref grid 1 0) t (aref grid 1 4) t)
     (sort (ch25-voronoi grid) #'< :key #'(lambda (cell) (+ (* 10 (first cell)) (second cell)))))
   '((0 2) (1 2) (2 2)))

  ;; 25-Robotics/ex_10
  "ch25-ex10: online DFS reaches the goal of every random maze within"
  "twice the moves between its reachable cells"
  ((progn (ch25-seed 10) (ch25-maze-runs 10))
   (every #'(lambda (run)
	      (destructuring-bind (state goal steps bound) run
		(and (equal state goal) (<= steps bound))))
	  *))
  "As in the community answer, in the cup: the greedy controller goes back"
  "and forth forever, while the deliberate one plans on the free space and"
  "takes 10 steps"
  ((let ((grid (make-array '(5 5) :initial-element nil)))
     (dolist (cell '((1 1) (2 1) (2 2) (2 3) (1 3))) (setf (aref grid (first cell) (second cell)) t))
     (let ((problem (make-ch25-maze-problem :initial-state '(0 2) :goal '(4 2) :grid grid)))
       (list (ch25-greedy-walk problem 1000) (ch25-free-space-steps problem))))
   '(nil 10))

  ;; 25-Robotics/ex_5
  "ch25-ex5: as in the community answer, the arm with a base of 60 cm and"
  "two links of 40 cm reaches each point of its range with the elbow up and"
  "with the elbow down, a point at the full reach rho = 80 in one way only,"
  "and none beyond it"
  ((flet ((forward (s e) (list (+ (* 40 (cos s)) (* 40 (cos (+ s e))))
			       (+ 60 (* 40 (sin s)) (* 40 (sin (+ s e))))))
	  (inverse (x z)
	    (let ((rho (sqrt (+ (* x x) (square (- z 60))))) (gamma (atan (- z 60) x)))
	      (if (> rho 80)
		  nil
		(let ((e (* 2 (acos (min 1d0 (/ rho 80))))))
		  (remove-duplicates (list (list (- gamma (/ e 2)) e) (list (+ gamma (/ e 2)) (- e)))
				     :test #'(lambda (a b) (approximately-equal a b 1d-9))))))))
     (list (progn (ch25-seed 5)
		  (loop repeat 200
			always (let* ((s (- (random (* 2 pi)) pi)) (e (- (random 6d0) 3))
				      (point (forward s e)) (solutions (apply #'inverse point)))
				 (and (= (length solutions) 2)
				      (every #'(lambda (se) (approximately-equal (apply #'forward se) point 1d-6))
					     solutions)))))
	   (length (inverse (* 80 (cos 0.3d0)) (+ 60 (* 80 (sin 0.3d0)))))
	   (inverse 81 60)))
   '(t 1 nil))

  ;; 25-Robotics/ex_9
  "ch25-ex9: as in the community answer, the final position after the"
  "rotations of 60 and 85 degrees, the ranges of x, y and of the final"
  "orientation with errors of 10 degrees, and the y of the corners"
  ((flet ((final (p1 p2) (let ((r1 (* pi (/ p1 180))) (r2 (* pi (/ p2 180))))
			   (list (+ (cos r1) (* 2 (cos r2))) (+ (sin r1) (* 2 (sin r2)))))))
     (let ((states (loop for a from -100 to 100
			 nconc (loop for b from -100 to 100
				     collect (cons (+ 85 (/ a 10) (/ b 10))
						   (final (+ 60 (/ a 10)) (+ 85 (/ a 10) (/ b 10))))))))
       (list (mapcar #'(lambda (v) (/ (round (* 1000 v)) 1000)) (final 60 85))
	     (mapcar #'(lambda (v) (/ (round (* 1000 v)) 1000))
		     (list (loop for s in states minimize (second s)) (loop for s in states maximize (second s))
			   (loop for s in states minimize (third s)) (loop for s in states maximize (third s))))
	     (list (loop for s in states minimize (first s)) (loop for s in states maximize (first s)))
	     (mapcar #'(lambda (c) (/ (round (* 1000 (second (apply #'final c)))) 1000))
		     '((50 65) (50 85) (70 85) (70 105))))))
   '((674/1000 2858/1000) (-176/1000 1488/1000 2579/1000 2940/1000) (65 105)
     (2579/1000 2758/1000 2932/1000 2872/1000)))
  )
