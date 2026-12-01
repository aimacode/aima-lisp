;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/domains/polygon-world.lisp

;;;; Navigation Among Convex Polygonal Obstacles, as a Problem and as an
;;;; Environment with Motion Errors [Exercises 3.9 and 4.12]

;;; A point is a list (x y) of double floats, and a polygon is the list of
;;; its vertices in order.  The geometric tests assume convex polygons.
;;; Unlike the scene of path-planning.lisp, nothing here is cached in the
;;; vertices, so the same polygons serve a search problem, an environment
;;; and an agent that knows only the map.

(defun polygon-point (p)
  "The point P with double-float coordinates."
  (list (float (first p) 1d0) (float (second p) 1d0)))

(defun polygon-distance (p q)
  "The straight-line distance between the points P and Q."
  (sqrt (+ (square (- (first p) (first q)))
	   (square (- (second p) (second q))))))

(defun polygon-edges (polygon)
  "The sides of the polygon, as lists of two consecutive vertices."
  (mapcar #'list polygon (append (rest polygon) (list (first polygon)))))

(defun polygon-orientation (polygon)
  "1 if the vertices go counterclockwise, -1 otherwise."
  (if (plusp (loop for ((x1 y1) (x2 y2)) in (polygon-edges polygon)
		   sum (- (* x1 y2) (* x2 y1))))
      1
    -1))

(defun polygon-entry (polygon p q &optional (eps 1d-9))
  "The fraction t of the segment from P to Q at which it first enters the
  interior of the polygon, or nil if it never does (touching a side or a
  vertex is not entering).  The point p + t (q - p) is inside if and only
  if a + t b > 0 for every side (Cyrus-Beck clipping)."
  (let ((orientation (polygon-orientation polygon))
	(dx (- (first q) (first p)))
	(dy (- (second q) (second p)))
	(lo 0d0)
	(hi 1d0))
    (loop for ((x1 y1) (x2 y2)) in (polygon-edges polygon)
	  do (let* ((ex (- x2 x1))
		    (ey (- y2 y1))
		    (a (* orientation (- (* ex (- (second p) y1))
					 (* ey (- (first p) x1)))))
		    (b (* orientation (- (* ex dy) (* ey dx)))))
	       (cond ((< (abs b) 1d-12)
		      (when (<= a eps)
			(return-from polygon-entry nil)))
		     ((plusp b) (setf lo (max lo (/ (- eps a) b))))
		     (t (setf hi (min hi (/ (- eps a) b)))))))
    (when (< lo (- hi 1d-9))
      lo)))

(defun polygon-contains-p (polygon point)
  "Is the point strictly inside the polygon?"
  (let ((orientation (polygon-orientation polygon)))
    (every #'(lambda (edge)
	       (destructuring-bind ((x1 y1) (x2 y2)) edge
		 (> (* orientation (- (* (- x2 x1) (- (second point) y1))
				      (* (- y2 y1) (- (first point) x1))))
		    1d-9)))
	   (polygon-edges polygon))))

(defun polygon-visible-p (polygons p q)
  "Can one go from P to Q in a straight line without entering a polygon?"
  (notany #'(lambda (polygon) (polygon-entry polygon p q)) polygons))

(defun polygons-vertices (polygons)
  "All the vertices of the polygons."
  (apply #'append polygons))

(defun polygons-visible-vertices (polygons p)
  "The vertices of the polygons that can be seen from P."
  (remove-if-not #'(lambda (v) (polygon-visible-p polygons p v))
		 (polygons-vertices polygons)))

;;;; The Shortest Path as a Search Problem [Exercise 3.9]

(defstructure (polygon-navigation-problem
	       (:include problem)
	       (:constructor create-polygon-navigation-problem))
  "The states are the start, the goal and the vertices of the polygons, and
  an action goes straight to a state that is visible from the current one;
  its cost is the distance."
  polygons
  points)

(defun make-polygon-navigation-problem (start goal polygons)
  "The problem of going from START to GOAL among POLYGONS."
  (let ((polygons (mapcar #'(lambda (polygon)
			      (mapcar #'polygon-point polygon))
			  polygons))
	(goal (polygon-point goal)))
    (create-polygon-navigation-problem
     :initial-state (polygon-point start) :goal goal :polygons polygons
     :points (cons goal (polygons-vertices polygons)))))

(defmethod successors ((problem polygon-navigation-problem) state)
  (let ((polygons (polygon-navigation-problem-polygons problem)))
    (loop for q in (polygon-navigation-problem-points problem)
	  when (and (not (equal q state)) (polygon-visible-p polygons state q))
	  collect (cons q q))))

(defmethod edge-cost ((problem polygon-navigation-problem) node action state)
  (declare (ignore action))
  (polygon-distance (node-state node) state))

(defmethod h-cost ((problem polygon-navigation-problem) state)
  (polygon-distance state (problem-goal problem)))

;;;; The Environment [Exercise 4.12]

;;; The percept is the list of the positions, relative to the agent, of the
;;; visible vertices, and an action is a vector (dx dy): the agent moves along
;;; it until it first meets an obstacle.  With probability ERROR it ends
;;; instead at another visible vertex chosen at random (or does not move, if
;;; there is none).  An agent at the goal that does (0 0) gains 1000 and is
;;; teleported to a random point outside the obstacles; every unit of distance
;;; costs 1.  The environment holds one agent, and it records each episode
;;; (the start of the agent and the distance it travelled to the goal).

(defstructure (polygon-world (:include environment)
			     (:constructor create-polygon-world))
  polygons
  goal
  (width 10)
  (height 10)
  (error-rate 0)
  (location nil)          ; where the agent is
  (score 0)               ; the agent's performance
  (goals-reached 0)
  (distance 0d0)          ; the distance travelled in all
  (episodes nil)          ; stop after this number of goals, if not nil
  (runs nil)              ; ((start . distance) ...), the latest first
  (run-start nil)
  (run-distance 0d0))

(defun make-polygon-world (&key polygons goal (error-rate 0) (width 10)
				(height 10) agents episodes (max-steps 1000)
				(stream nil))
  "A world with the given obstacles and goal.  The agents (one) start at a
  random point outside the obstacles."
  (create-polygon-world
   :polygons (mapcar #'(lambda (polygon) (mapcar #'polygon-point polygon))
		     polygons)
   :goal (polygon-point goal) :error-rate error-rate
   :width width :height height
   :agents agents :episodes episodes :max-steps max-steps :stream stream))

(defun polygon-world-random-location (env)
  "A random point of the world that is not inside an obstacle."
  (loop (let ((point (list (random (float (polygon-world-width env) 1d0))
			   (random (float (polygon-world-height env) 1d0)))))
	  (unless (some #'(lambda (polygon) (polygon-contains-p polygon point))
			(polygon-world-polygons env))
	    (return point)))))

(defmethod initialize ((env polygon-world))
  (unless (polygon-world-location env)
    (setf (polygon-world-location env) (polygon-world-random-location env)))
  (setf (polygon-world-run-start env) (polygon-world-location env)
	(polygon-world-run-distance env) (polygon-world-distance env))
  (call-next-method))

(defmethod get-percept ((env polygon-world) agent)
  "The visible vertices, relative to the agent."
  (declare (ignore agent))
  (destructuring-bind (x y) (polygon-world-location env)
    (mapcar #'(lambda (v) (list (- (first v) x) (- (second v) y)))
	    (polygons-visible-vertices (polygon-world-polygons env)
				       (polygon-world-location env)))))

(defmethod update-fn ((env polygon-world))
  (let ((agent (first (environment-agents env))))
    (when agent
      (polygon-world-execute env (agent-action agent)))))

(defun polygon-world-execute (env action)
  "Do the action (dx dy) of the agent."
  (let ((p (polygon-world-location env))
	(polygons (polygon-world-polygons env)))
    (cond ((null action) nil)
	  ((and (zerop (first action)) (zerop (second action)))
	   (when (< (polygon-distance p (polygon-world-goal env)) 1d-6)
	     (incf (polygon-world-score env) 1000)
	     (incf (polygon-world-goals-reached env))
	     (push (cons (polygon-world-run-start env)
			 (- (polygon-world-distance env)
			    (polygon-world-run-distance env)))
		   (polygon-world-runs env))
	     (setf (polygon-world-location env)
		   (polygon-world-random-location env)
		   (polygon-world-run-start env) (polygon-world-location env)
		   (polygon-world-run-distance env)
		   (polygon-world-distance env))))
	  (t
	   (let ((q (list (+ (first p) (first action))
			  (+ (second p) (second action)))))
	     (when (< (random 1d0) (polygon-world-error-rate env))
	       (let ((others (remove-if #'(lambda (v)
					    (or (< (polygon-distance v q) 1d-6)
						(equal v p)))
					(polygons-visible-vertices polygons p))))
		 (setf q (if others (random-element others) p))))
	     (let* ((tt (reduce #'min
				(remove nil (mapcar #'(lambda (polygon)
							(polygon-entry polygon p q))
						    polygons))
				:initial-value 1d0))
		    (destination (list (+ (first p) (* tt (- (first q) (first p))))
				       (+ (second p) (* tt (- (second q) (second p))))))
		    (travelled (polygon-distance p destination)))
	       (decf (polygon-world-score env) travelled)
	       (incf (polygon-world-distance env) travelled)
	       (setf (polygon-world-location env) destination)))))))

(defmethod performance-measure ((env polygon-world) agent)
  (declare (ignore agent))
  (polygon-world-score env))

(defmethod termination? ((env polygon-world))
  (and (polygon-world-episodes env)
       (>= (polygon-world-goals-reached env) (polygon-world-episodes env))))

;;;; A Problem-Solving Agent for the Polygon World [Exercise 4.12]

;;; The agent knows the obstacles and the goal but not its own position,
;;; which it finds by matching the percept with the map; it then follows the
;;; shortest path to the goal, and at the goal does (0 0).  When it finds
;;; itself where it did not plan to be (a motion error), it recovers by one of
;;; three schemes: BACK goes back to where the failed move started and resumes
;;; the old plan, ROUTE heads for the closest point of the old route and
;;; resumes from there, and REPLAN plans a new route to the goal.  The agent
;;; writes its commentary in its MESSAGES, latest first.

(defstructure (polygon-navigation-agent
	       (:include agent)
	       (:constructor create-polygon-navigation-agent))
  polygons
  goal
  (recovery 'replan)
  (tolerance 1d-6)
  (estimate nil)          ; where the agent thinks it is
  (route nil)             ; the points still to visit
  (expected nil)          ; where the last move should have taken it
  (previous nil)          ; where the last move started
  (messages nil))

(defun make-polygon-navigation-agent (&key polygons goal (recovery 'replan)
					   (tolerance 1d-6))
  "An agent for the polygon world, with the recovery scheme BACK, ROUTE or
  REPLAN."
  (let ((agent (create-polygon-navigation-agent
		:polygons (mapcar #'(lambda (polygon)
				      (mapcar #'polygon-point polygon))
				  polygons)
		:goal (polygon-point goal) :recovery recovery
		:tolerance tolerance)))
    (setf (agent-program agent)
	  #'(lambda (percept) (polygon-navigation-agent-step agent percept)))
    agent))

(defun polygon-point< (p q)
  (or (< (first p) (first q))
      (and (= (first p) (first q)) (< (second p) (second q)))))

(defun polygon-localize (polygons percept tolerance)
  "The position p such that the vertices visible from p, relative to p, are
  the percept, or nil (each location is assumed to have a different view)."
  (when percept
    (let ((seen (sort (copy-list percept) #'polygon-point<))
	  (vertices (polygons-vertices polygons)))
      (dolist (v vertices nil)
	(let* ((p (list (- (first v) (first (first seen)))
			(- (second v) (second (first seen)))))
	       (view (sort (mapcar #'(lambda (w)
				       (list (- (first w) (first p))
					     (- (second w) (second p))))
				   (polygons-visible-vertices polygons p))
			   #'polygon-point<)))
	  (when (and (= (length view) (length seen))
		     (every #'(lambda (a b) (< (polygon-distance a b) tolerance))
			    view seen))
	    (return p)))))))

(defun polygon-shortest-path (polygons start goal)
  "The points after START on the shortest path from START to GOAL."
  (let ((node (A*-search
	       (make-polygon-navigation-problem start goal polygons))))
    (when node
      (mapcar #'node-state (rest (solution-nodes node))))))

(defun polygon-navigation-agent-step (agent percept)
  "The agent program: localise, recover from a motion error if needed, and
  return the vector to the next point of the route."
  (let* ((polygons (polygon-navigation-agent-polygons agent))
	 (goal (polygon-navigation-agent-goal agent))
	 (tolerance (polygon-navigation-agent-tolerance agent))
	 (here (or (polygon-localize polygons percept tolerance)
		       (polygon-navigation-agent-estimate agent)))
	 (at #'(lambda (p q) (and q (< (polygon-distance p q) tolerance)))))
    (setf (polygon-navigation-agent-estimate agent) here)
    (when (funcall at here goal)
      (push "at the goal" (polygon-navigation-agent-messages agent))
      (setf (polygon-navigation-agent-route agent) nil
	    (polygon-navigation-agent-expected agent) nil)
      (return-from polygon-navigation-agent-step (list 0 0)))
    (let ((expected (polygon-navigation-agent-expected agent)))
      (when (and expected (not (funcall at here expected)))
	(let ((old (cons expected (polygon-navigation-agent-route agent))))
	  (setf (polygon-navigation-agent-route agent)
		(ecase (polygon-navigation-agent-recovery agent)
		  (back (append (polygon-shortest-path
				 polygons here
				 (polygon-navigation-agent-previous agent))
				old))
		  (route (let ((closest (position (the-smallest
						   #'(lambda (p)
						       (polygon-distance here p))
						   old)
						  old)))
			   (append (polygon-shortest-path polygons here
							  (nth closest old))
				   (nthcdr (+ closest 1) old))))
		  (replan (polygon-shortest-path polygons here goal))))
	  (push "motion error" (polygon-navigation-agent-messages agent)))))
    (unless (polygon-navigation-agent-route agent)
      (push "planning" (polygon-navigation-agent-messages agent))
      (setf (polygon-navigation-agent-route agent)
	    (polygon-shortest-path polygons here goal)))
    (let ((next (pop (polygon-navigation-agent-route agent))))
      (setf (polygon-navigation-agent-previous agent) here
	    (polygon-navigation-agent-expected agent) next)
      (list (- (first next) (first here))
	    (- (second next) (second here))))))
