;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: agents/test-exercises-ch02.lisp

;;;; Tests of the exercises of chapter 2

;;; A two-square vacuum world that records, after each step, the action of
;;; the agent and the number of clean squares.

(defstructure (ch02-recording-world (:include two-square-vacuum-world))
  "A two-square vacuum world that keeps the history of the run."
  (history nil))

(defmethod update-fn :after ((env ch02-recording-world))
  (push (list (agent-action (first (environment-agents env)))
	      (count 'clean (two-square-vacuum-world-status env) :key #'cdr))
	(ch02-recording-world-history env)))

(defstructure (ch02-penalty-world (:include ch02-recording-world))
  "A two-square vacuum world where each move costs one point.")

(defmethod performance-measure ((env ch02-penalty-world) agent)
  (- (call-next-method)
     (if (member (agent-action agent) '(left right)) 1 0)))

(defun ch02-configurations ()
  "The 8 initial configurations (location status-of-A status-of-B)."
  (loop for loc in '(A B)
	append (loop for a in '(clean dirty)
		     append (loop for b in '(clean dirty)
				  collect (list loc a b)))))

(defun ch02-run (config aspec &key (steps 10) (constructor
						  #'make-ch02-recording-world))
  "Run an agent of type ASPEC for STEPS steps from CONFIG."
  (let ((env (funcall constructor
		      :stream nil :max-steps steps :aspec (list aspec)
		      :location (first config)
		      :status (list (cons 'A (second config))
				    (cons 'B (third config))))))
    (run-environment env)
    env))

(defun ch02-score (env)
  (agent-score (first (environment-agents env))))

(defun ch02-history-score (env)
  "The score recomputed from the history: the clean squares of each step."
  (reduce #'+ (ch02-recording-world-history env) :key #'second))

;;; An independent model of the two-square world, to find by brute force the
;;; best score of any sequence of actions.

(defun ch02-step (state action)
  (destructuring-bind (loc a b) state
    (case action
      (left (list 'A a b))
      (right (list 'B a b))
      (suck (if (eq loc 'A) (list loc 'clean b) (list loc a 'clean)))
      (t state))))

(defun ch02-best-score (state steps)
  "The best total score over all action sequences of length STEPS."
  (if (= steps 0)
      0
    (loop for action in '(left right suck no-op)
	  maximize (let ((next (ch02-step state action)))
		     (+ (count 'clean (rest next))
			(ch02-best-score next (- steps 1)))))))

;;; Agents for a grid vacuum world with obstacles.

(defstructure (ch02-trace-world (:include vacuum-world))
  "A grid vacuum world that records the squares visited by its agent."
  (visited nil))

(defmethod update-fn :after ((env ch02-trace-world))
  (pushnew (object-loc (agent-body (first (environment-agents env))))
	   (ch02-trace-world-visited env) :test #'equal))

(defstructure (ch02-random-reflex-agent
   (:include agent
    (program #'(lambda (percept)
		 (if (second percept)
		     'suck
		   (random-element '(forward forward (turn right)
					     (turn left))))))))
  "Sucks if there is dirt, otherwise moves at random.")

(defstructure (ch02-wall-follower-agent
   (:include agent
    (program #'(lambda (percept)
		 (cond ((second percept) 'suck)
		       ((first percept) '(turn right))
		       (t 'forward))))))
  "A deterministic reflex agent: suck, turn right on a bump, else forward.")

(defstructure (ch02-bump-agent
   (:include agent
    (program #'(lambda (percept)
		 (if (first percept)
		     (random-element '((turn right) (turn left)))
		   (random-element '(forward forward forward (turn right)
					     (turn left))))))))
  "An agent that uses only the bump percept.")

(defun ch02-grid-world (aspec &key (steps 3000) (cspec '((at all dirt))))
  "A 5x5 room (walls on the edges of a 7x7 grid) with an obstacle at (3 3)."
  (make-ch02-trace-world :size (@ 7 7) :stream nil :max-steps steps
			 :bspec '((at edge wall) (at (3 3) wall))
			 :cspec cspec :aspec (list aspec)))

(defun ch02-room-squares ()
  "The free squares of the room of CH02-GRID-WORLD."
  (loop for x from 1 to 5
	append (loop for y from 1 to 5
		     unless (equal (list x y) '(3 3))
		     collect (list x y))))

(defun ch02-dirty-squares (env)
  (remove-if-not #'(lambda (loc) (find-object-if #'dirt-p loc env))
		 (ch02-room-squares)))

;;; The agent of exercise 2.15: a reflex agent with state that uses only the
;;; dirt and bump percepts.  It keeps its position relative to the start by
;;; dead reckoning and explores depth first, trying right, left, up and down
;;; in this order, and its headings (U R D L) are clockwise.

(defun ch02-bump-only-explorer ()
  "The program of a depth-first explorer that sees only dirt and bumps."
  (let ((pos '(0 0)) (heading 'R) (visited (list '(0 0))) (blocked nil)
	(path nil) (pending nil) (plan nil)
	(moves '((R 1 0) (L -1 0) (U 0 -1) (D 0 1)))
	(order '(U R D L)))
    (labels ((turn-towards (target)
	       (let ((k (mod (- (position target order)
				(position heading order))
			     4)))
		 (if (= k 3)
		     (list '(turn left))
		   (make-list k :initial-element '(turn right)))))
	     (head-for (direction backtracking)
	       (setf plan (append (turn-towards direction) (list 'forward))
		     pending (list direction backtracking)))
	     (new? (move)
	       (let ((n (mapcar #'+ pos (rest move))))
		 (not (or (member n visited :test #'equal)
			  (member n blocked :test #'equal)))))
	     (program (percept)
	       (cond
		((second percept) 'suck)
		(plan
		 (let ((action (pop plan)))
		   (cond ((equal action '(turn right))
			  (setf heading (elt order (mod (+ (position heading order)
							   1)
							4))))
			 ((equal action '(turn left))
			  (setf heading (elt order (mod (+ (position heading order)
							   3)
							4)))))
		   action))
		(t
		 (when pending
		   (destructuring-bind (direction backtracking) pending
		     (setf pending nil)
		     (let ((target (mapcar #'+ pos
					   (rest (assoc direction moves)))))
		       (if (first percept)
			   (push target blocked)
			 (progn (unless backtracking (push pos path))
				(setf pos target)
				(push target visited))))))
		 (let ((next (find-if #'new? moves)))
		   (cond (next (head-for (first next) nil)
			       (program percept))
			 ((null path) 'no-op)
			 (t (let ((back (pop path)))
			      (head-for (first (find (mapcar #'- back pos) moves
						     :key #'rest :test #'equal))
					t)
			      (program percept)))))))))
      #'program)))

(defstructure (ch02-explorer-agent
   (:include agent (program (ch02-bump-only-explorer))))
  "The depth-first explorer of exercise 2.15.")

(defparameter *ch02-layouts*
  '((6 6 () ((2 2) (3 3) (1 4)))
    (7 5 ((3 1) (3 2)) ((4 1) (2 3) (5 3)))
    (8 6 ((2 2) (3 2) (5 3) (5 4)) ((4 3) (6 1) (1 4))))
  "Rooms (width height inner-walls dirt), walls on the edges, with the y
  axis pointing down as in the community answer; the agent starts in (1 1)
  facing right.")

(defun ch02-reachable (width height walls)
  "The free squares of a room reachable from (1 1)."
  (let ((seen (list '(1 1))) (frontier (list '(1 1))))
    (loop while frontier do
	  (let ((loc (pop frontier)))
	    (dolist (d '((1 0) (-1 0) (0 1) (0 -1)))
	      (let ((n (mapcar #'+ loc d)))
		(unless (or (member n seen :test #'equal)
			    (member n walls :test #'equal)
			    (<= (first n) 0) (>= (first n) (- width 1))
			    (<= (second n) 0) (>= (second n) (- height 1)))
		  (push n seen)
		  (push n frontier))))))
    seen))

(defun ch02-explore (layout)
  "Run the explorer in LAYOUT; return the number of reachable squares and
  the first step after which all are visited and no dirt is left.  A right
  turn in the grid world goes from (1 0) to (0 -1), so the layout is
  mirrored to keep the y axis of the answer pointing down."
  (destructuring-bind (width height walls dirt) layout
    (flet ((flip (loc) (list (first loc) (- height 1 (second loc)))))
      (let* ((env (make-ch02-trace-world
		   :size (@ width height) :stream nil
		   :start (flip '(1 1)) :aspec '(ch02-explorer-agent)
		   :bspec (cons '(at edge wall)
				(mapcar #'(lambda (l) `(at ,(flip l) wall))
					walls))
		   :cspec (mapcar #'(lambda (l) `(at ,(flip l) dirt)) dirt)))
	     (cells (ch02-reachable width height walls))
	     (done nil))
	(initialize env)
	(loop for step from 1 to (* 16 (length cells))
	      do (run-environment-step env)
	      when (and (null done)
			(null (set-difference
			       cells
			       (cons '(1 1) (mapcar #'flip (ch02-trace-world-visited
							     env)))
			       :test #'equal))
			(notany #'(lambda (l)
				    (find-object-if #'dirt-p (flip l) env))
				dirt))
	      do (setf done step))
	(list (length cells) done)))))

(defstructure (ch02-plan-agent
   (:include agent
    (program (let ((plan (list 'right 'suck 'left 'suck)))
	       #'(lambda (percept)
		   (declare (ignore percept))
		   (if plan (pop plan) 'no-op))))))
  "Goes to B first and sucks there, then back to A, then waits.")

(defparameter *ch02-answer-order*
  '((A clean clean) (B clean clean) (A clean dirty) (B clean dirty)
    (A dirty clean) (B dirty clean) (A dirty dirty) (B dirty dirty))
  "The 8 configurations (location status-of-A status-of-B) in the order of
  the community answer.")

(deftest exercises-ch02
  "Test the exercises of chapter 2"

  ;; 2-Intelligent-Agent/ex_2
  "ch02-ex2: the reflex vacuum agent gets the best score of any action sequence"
  ((every #'(lambda (config)
	      (= (ch02-score (ch02-run config 'simple-reflex-vacuum-agent
				       :steps 6))
		 (ch02-best-score config 6)))
	  (ch02-configurations))
   *)
  "Over 1000 steps from A, as in the community answer"
  ((mapcar #'(lambda (config)
	       (ch02-score (ch02-run config 'simple-reflex-vacuum-agent
				     :steps 1000)))
	   '((A clean clean) (A dirty clean) (A clean dirty) (A dirty dirty)))
   '(2000 2000 1999 1998))
  "Going to B first when both are dirty scores 1996, as in the community"
  "answer"
  ((ch02-score (ch02-run '(A dirty dirty) 'ch02-plan-agent :steps 1000))
   1996)

  ;; 2-Intelligent-Agent/ex_11
  "ch02-ex11: the score is one point per clean square per step"
  ((every #'(lambda (config)
	      (let ((env (ch02-run config 'simple-reflex-vacuum-agent)))
		(and (= (length (ch02-recording-world-history env)) 10)
		     (= (ch02-score env) (ch02-history-score env)))))
	  (ch02-configurations))
   *)
  ((let ((env (ch02-run '(A dirty dirty) 'random-two-square-vacuum-agent)))
     (= (ch02-score env) (ch02-history-score env)))
   *)
  "The reflex agent averages 1999.25 over the 8 configurations, as in the"
  "community answer"
  ((average (mapcar #'(lambda (config)
			(ch02-score (ch02-run config 'simple-reflex-vacuum-agent
					      :steps 1000)))
		    (ch02-configurations)))
   (= * 1999.25))

  ;; 2-Intelligent-Agent/ex_12
  "ch02-ex12: the reflex agent cleans every configuration"
  ((setq ch02-envs (mapcar #'(lambda (config)
			       (ch02-run config 'simple-reflex-vacuum-agent))
			   (ch02-configurations))))
  ((every #'two-square-vacuum-clean? ch02-envs) *)
  ((= (average (mapcar #'ch02-score ch02-envs))
      (average (mapcar #'ch02-history-score ch02-envs)))
   *)
  "As in the community answer"
  ((mapcar #'(lambda (config)
	       (ch02-score (ch02-run config 'simple-reflex-vacuum-agent
				     :steps 1000)))
	   *ch02-answer-order*)
   '(2000 2000 1999 2000 2000 1999 1998 1998))

  ;; 2-Intelligent-Agent/ex_13
  "ch02-ex13: with a move penalty the model-based agent stops moving"
  ((every #'(lambda (config)
	      (let* ((env (ch02-run config 'model-based-vacuum-agent
				    :constructor #'make-ch02-penalty-world))
		     (actions (reverse (mapcar #'first
					       (ch02-recording-world-history
						env))))
		     (stop (position 'no-op actions)))
		(and stop
		     (two-square-vacuum-clean? env)
		     (every #'(lambda (a) (eq a 'no-op))
			    (nthcdr stop actions)))))
	  (ch02-configurations))
   *)
  ((every #'(lambda (config)
	      (>= (ch02-score (ch02-run config 'model-based-vacuum-agent
					:constructor
					#'make-ch02-penalty-world))
		  (ch02-score (ch02-run config 'simple-reflex-vacuum-agent
					:constructor
					#'make-ch02-penalty-world))))
	  (ch02-configurations))
   *)

  ;; 2-Intelligent-Agent/ex_14
  "ch02-ex14: a randomized reflex agent cleans a room with an obstacle, while"
  "a deterministic one loops along the walls and leaves the inside dirty."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
	  (setq ch02-env (ch02-grid-world 'ch02-random-reflex-agent))
	  (run-environment ch02-env)
	  (ch02-dirty-squares ch02-env))
   (null *))
  ((setq ch02-env (ch02-grid-world 'ch02-wall-follower-agent :steps 500)))
  ((progn (run-environment ch02-env) (ch02-dirty-squares ch02-env))
   (member '(2 2) * :test #'equal))
  ((every #'(lambda (loc) (or (= (first loc) 1) (= (first loc) 5)
			      (= (second loc) 1) (= (second loc) 5)))
	  (ch02-trace-world-visited ch02-env))
   *)

  ;; 2-Intelligent-Agent/ex_15
  "ch02-ex15: an agent using only the bump percept visits every square"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 7))
	  (setq ch02-env (ch02-grid-world 'ch02-bump-agent :cspec nil))
	  (run-environment ch02-env)
	  (set-difference (ch02-room-squares)
			  (cons '(1 1) (ch02-trace-world-visited ch02-env))
			  :test #'equal))
   (null *))
  ((member '(3 3) (ch02-trace-world-visited ch02-env) :test #'equal)
   (null *))
  "The depth-first explorer cleans the three rooms: (squares, steps), as in"
  "the community answer"
  ((mapcar #'ch02-explore *ch02-layouts*) '((16 36) (13 35) (20 79)))
  )
