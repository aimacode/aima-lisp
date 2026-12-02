;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/test-exercises-ch21.lisp

;;;; Tests of the exercises of chapter 21

(defun ch21-true-utilities ()
  "The utilities of the random walk of the passive 4x3 world, by policy
  evaluation on its true model."
  (let ((mdp *4x3-passive-mdp*))
    (value-determination (passive-policy (mdp-model mdp))
			 (copy-hash-table (mdp-rewards mdp) #'identity)
			 (mdp-model mdp) (mdp-rewards mdp))))

(defun ch21-learn (make-program trials seed)
  "The table of utilities that the passive learner made by MAKE-PROGRAM (a
  function of the table) has after TRIALS trials of the passive 4x3 world."
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed
  (let* ((u (make-hash-table :test #'equal))
	 (agent (make-mdp-agent :name 'learner :program (funcall make-program u)))
	 (env (make-mdp-environment :mdp *4x3-passive-mdp* :agents (list agent)
				    :epochs-left trials :max-steps 1000000
				    :stream nil)))
    (run-environment env)
    u))

(defun ch21-mean-error (u true)
  "The mean absolute difference of the utilities U and TRUE over the
  states of TRUE."
  (let ((total 0) (n 0))
    (maphash #'(lambda (s v)
		 (incf n)
		 (incf total (abs (- (gethash s u 0) v))))
	     true)
    (/ total n)))

;;; Running several passive programs on the same trials

(defun ch21-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed)

(defun ch21-run (mdp program epochs)
  "Run an agent with PROGRAM on MDP for EPOCHS trials."
  (run-environment
   (make-mdp-environment :mdp mdp :epochs-left epochs :max-steps 1000000 :stream nil
			 :agents (list (make-mdp-agent :name 'learner :program program)))))

(defun ch21-tee (&rest programs)
  "A passive program that hands every percept to each of PROGRAMS."
  #'(lambda (e) (dolist (program programs) (funcall program e)) 'no-op))

(defun ch21-recorder (cell)
  "A passive program that pushes on the car of CELL every percept it sees."
  #'(lambda (e) (push e (car cell)) 'no-op))

;;; Passive ADP with prioritized sweeping (exercise 21.3): after each percept
;;; at most BUDGET Bellman updates, of the states whose utility is most likely
;;; to change; the predecessors of an updated state get the change times the
;;; probability of reaching it as priority.

(defun ch21-top-priority (priority)
  (let ((best nil) (best-p 0))
    (maphash #'(lambda (s p) (when (or (null best) (> p best-p)) (setf best s best-p p)))
	     priority)
    best))

(defun ch21-make-sweeping-learner (U budget updates)
  "UPDATES is a list whose car counts the Bellman updates made."
  (let ((percepts nil)
	(N (make-hash-table :test #'equal))
	(M (make-hash-table :test #'equal))
	(R (make-hash-table :test #'equal))
	(priority (make-hash-table :test #'equal)))
    #'(lambda (e)
	(push e percepts)
	(let ((s (mdp-percept-state e)))
	  (unless (gethash s N)
	    (setf (gethash s N) 0
		  (gethash s U) (mdp-percept-reward e)
		  (gethash s M) (list (cons 'no-op (make-mdp-action-model)))
		  (gethash s R) (mdp-percept-reward e)))
	  (incf (gethash s N))
	  (update-passive-model s percepts M)
	  (when (length>1 percepts)	; the model of the previous state changed
	    (setf (gethash (mdp-percept-state (second percepts)) priority)
		  most-positive-single-float))
	  (loop repeat budget
		for k = (ch21-top-priority priority)
		while k
		do (remhash k priority)
		   (let* ((old (gethash k U))
			  (new (+ (gethash k R) (q-value 'no-op k U M R)))
			  (delta (abs (- new old))))
		     (setf (gethash k U) new)
		     (incf (car updates))
		     (maphash #'(lambda (i model)
				  (declare (ignore model))
				  (let ((tr (find k (transitions 'no-op i M) :test #'equal
						  :key #'transition-destination)))
				    (when tr
				      (let ((p (* delta (transition-probability tr))))
					(when (> p 1e-6)
					  (setf (gethash i priority)
						(max p (gethash i priority 0))))))))
			      M)))
	  (when (mdp-percept-terminalp e)
	    (setq percepts nil)))
	'no-op)))

;;; The two-square vacuum world as an MDP (exercise 21.6): a state is
;;; (location dirt-in-A dirt-in-B), the clean states are terminal with
;;; reward 1, and every other state costs 0.1.

(defparameter *ch21-vacuum-states*
  (loop for loc in '(A B) nconc (loop for a in '(0 1) nconc (loop for b in '(0 1)
								collect (list loc a b)))))

(defun ch21-vacuum-terminal-p (s) (and (= (second s) 0) (= (third s) 0)))

(defun ch21-vacuum-step (s action)
  (destructuring-bind (loc a b) s
    (ecase action
      (left (list 'A a b))
      (right (list 'B a b))
      (suck (if (eq loc 'A) (list 'A 0 b) (list 'B a 0))))))

(defun ch21-vacuum-mdp (start)
  (alists->mdp
   (loop for s in *ch21-vacuum-states*
	 unless (ch21-vacuum-terminal-p s)
	   collect (cons s (mapcar #'(lambda (a) (list a (list (list (ch21-vacuum-step s a) 1.0))))
				   '(left right suck))))
   (mapcar #'(lambda (s) (list s (if (ch21-vacuum-terminal-p s) 1 -0.1))) *ch21-vacuum-states*)
   :initial-state start
   :terminal-states (remove-if-not #'ch21-vacuum-terminal-p *ch21-vacuum-states*)))

;;; 10x10 grid worlds (exercises 21.7 and 21.10): each action goes the
;;; intended way with probability 0.8 and at right angles with probability
;;; 0.1 each, or always the intended way if DETERMINISTIC; bumping into the
;;; border stays put; reward -0.04 per step and +1 in the terminal GOAL.

(defun ch21-grid-move (s direction)
  (destructuring-bind (x y) s
    (let ((next (ecase direction
		  (up (list x (+ y 1))) (down (list x (- y 1)))
		  (left (list (- x 1) y)) (right (list (+ x 1) y)))))
      (if (and (<= 1 (first next) 10) (<= 1 (second next) 10)) next s))))

(defun ch21-grid-states ()
  (loop for x from 1 to 10 nconc (loop for y from 1 to 10 collect (list x y))))

(defun ch21-grid-mdp (goal &optional deterministic)
  (alists->mdp
   (loop for s in (ch21-grid-states)
	 unless (equal s goal)
	   collect (cons s (mapcar #'(lambda (a)
				       (list a (if deterministic
						   (list (list (ch21-grid-move s a) 1.0))
						 (cons (list (ch21-grid-move s a) 0.8)
						       (mapcar #'(lambda (side)
								   (list (ch21-grid-move s side) 0.1))
							       (if (member a '(up down))
								   '(left right)
								 '(up down)))))))
				   '(up down left right))))
   (mapcar #'(lambda (s) (list s (if (equal s goal) 1 -0.04))) (ch21-grid-states))
   :initial-state '(1 1)
   :terminal-states (list goal)))

(defun ch21-policy-chain (mdp U &optional (states (ch21-grid-states)))
  "The passive MDP that follows the greedy policy for the utilities U."
  (let ((M (mdp-model mdp)) (R (mdp-rewards mdp)))
    (alists->mdp
     (loop for s in states
	   when (and (gethash s M)
		     (not (member s (mdp-terminal-states mdp) :test #'equal)))
	     collect (list s (list 'no-op (transitions (dmax-choice s U M R) s M))))
     (mapcar #'(lambda (s) (list s (gethash s R))) states)
     :initial-state '(1 1)
     :terminal-states (mdp-terminal-states mdp))))

(defun ch21-least-squares-residual (rows ys)
  "The mean squared residual of the least-squares fit of YS on the feature
  ROWS, by Gaussian elimination on the normal equations (a column whose
  pivot vanishes, being dependent on the others, gets weight 0)."
  (let* ((n (length (first rows)))
	 (a (make-array (list n n) :initial-element 0d0))
	 (b (make-array n :initial-element 0d0))
	 (theta (make-array n :initial-element 0d0)))
    (loop for row in rows for y in ys
	  do (loop for i below n
		   do (incf (aref b i) (* (nth i row) y))
		      (loop for j below n
			    do (incf (aref a i j) (* (nth i row) (nth j row))))))
    (let ((pivots nil))
      (loop for c below n
	    do (let ((p (loop with best = c for r from c below n
			      when (> (abs (aref a r c)) (abs (aref a best c))) do (setf best r)
			      finally (return best))))
		 (loop for k below n do (rotatef (aref a c k) (aref a p k)))
		 (rotatef (aref b c) (aref b p))
		 (when (> (abs (aref a c c)) 1d-6)
		   (push c pivots)
		   (loop for r below n
			 unless (= r c)
			   do (let ((f (/ (aref a r c) (aref a c c))))
				(loop for k from c below n do (decf (aref a r k) (* f (aref a c k))))
				(decf (aref b r) (* f (aref b c))))))))
      (dolist (c pivots) (setf (aref theta c) (/ (aref b c) (aref a c c)))))
    (/ (loop for row in rows for y in ys
	     sum (square (- (loop for i below n sum (* (nth i row) (aref theta i))) y)))
       (length rows))))

(defun ch21-fit (states U features)
  (ch21-least-squares-residual
   (mapcar features states)
   (mapcar #'(lambda (s) (coerce (gethash s U) 'double-float)) states)))

(defun ch21-xy (s) (list 1d0 (float (first s) 1d0) (float (second s) 1d0)))

(defun ch21-manhattan (s goal)
  (+ (abs (- (first s) (first goal))) (abs (- (second s) (second goal)))))

(defun ch21-direct-utilities (goal trials terminals)
  "The tabular direct utility estimates after TRIALS trials of the greedy
  policy of the 10x10 world with GOAL, from random starts; the terminal
  percepts are pushed on the car of TERMINALS."
  (let* ((mdp (ch21-grid-mdp goal))
	 (chain (ch21-policy-chain mdp (value-iteration mdp)))
	 (U (make-hash-table :test #'equal))
	 (program (ch21-tee (make-passive-lms-learner U)
			    #'(lambda (e)
				(when (mdp-percept-terminalp e) (push e (car terminals)))
				'no-op)))
	 (starts (remove goal (ch21-grid-states) :test #'equal)))
    (loop repeat trials
	  do (let ((trial (copy-mdp chain)))
	       (setf (mdp-initial-state trial) (random-element starts))
	       (ch21-run trial program 1)))
    U))

(defun ch21-dot (theta features)
  (loop for f in features for i from 0 sum (* (aref theta i) f)))

(defun ch21-make-linear-learner (theta features alpha)
  "A passive program of direct utility estimation with U(s) = THETA .
  FEATURES(s): at the end of each trial THETA moves by Widrow-Hoff on the
  reward-to-go of each state of the trial."
  (let ((percepts nil))
    #'(lambda (e)
	(push e percepts)
	(when (mdp-percept-terminalp e)
	  (let ((to-go 0) (samples nil))
	    ;; percepts is in reverse chronological order, samples in order
	    (dolist (p percepts)
	      (incf to-go (mdp-percept-reward p))
	      (push (cons (mdp-percept-state p) to-go) samples))
	    (dolist (sample samples)
	      (let* ((f (funcall features (car sample)))
		     (err (- (cdr sample) (ch21-dot theta f))))
		(loop for x in f for i from 0
		      do (incf (aref theta i) (* alpha err x))))))
	  (setq percepts nil))
	'no-op)))

(defun ch21-due-errors (chain starts features)
  "The mean absolute errors of the tabular and of the linear (step 0.05)
  direct utility estimates w.r.t. the true utilities of the passive CHAIN,
  and their mean gap, over the visited STARTS, after 300 trials from random
  STARTS."
  (let* ((true (value-determination (passive-policy (mdp-model chain))
				    (copy-hash-table (mdp-rewards chain) #'identity)
				    (mdp-model chain) (mdp-rewards chain)))
	 (U (make-hash-table :test #'equal))
	 (theta (make-array 3 :initial-element 0d0))
	 (program (ch21-tee (make-passive-lms-learner U)
			    (ch21-make-linear-learner theta features 0.05d0))))
    (loop repeat 300
	  do (let ((trial (copy-mdp chain)))
	       (setf (mdp-initial-state trial) (random-element starts))
	       (ch21-run trial program 1)))
    (let ((seen (remove-if-not #'(lambda (s) (gethash s U)) starts)))
      (flet ((mean (f) (/ (loop for s in seen sum (funcall f s)) (length seen)))
	     (linear (s) (ch21-dot theta (funcall features s))))
	(list (mean #'(lambda (s) (abs (- (gethash s U) (gethash s true)))))
	      (mean #'(lambda (s) (abs (- (linear s) (gethash s true)))))
	      (mean #'(lambda (s) (abs (- (linear s) (gethash s U))))))))))

(defun ch21-scaled (s width height)
  "The features (1, x, y) of the state S, scaled to [0, 1]."
  (list 1d0 (/ (- (first s) 1) (float width 1d0))
	(/ (- (second s) 1) (float height 1d0))))

(defparameter *ch21-4x3-states*
  '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1) (4 2) (4 3)))

(defun ch21-all-due-errors ()
  "The errors of CH21-DUE-ERRORS in the 10x10 world with the goal in the
  corner and in the middle, and in the 4x3 world, with the optimal policies."
  (append (mapcar #'(lambda (goal)
		      (let ((mdp (ch21-grid-mdp goal)))
			(ch21-due-errors (ch21-policy-chain mdp (value-iteration mdp))
					 (remove goal (ch21-grid-states) :test #'equal)
					 #'(lambda (s) (ch21-scaled s 9 9)))))
		  '((10 10) (5 5)))
	  (list (ch21-due-errors (ch21-policy-chain *4x3-mdp* (value-iteration *4x3-mdp*)
						    *ch21-4x3-states*)
				 (butlast *ch21-4x3-states* 2)
				 #'(lambda (s) (ch21-scaled s 3 2))))))

;;; Policy search on the 4x3 world (exercise 21.11): a softmax policy over
;;; preferences THETA (a table keyed by (state action)), whose rollouts draw
;;; from a fixed list of random numbers, as in PEGASUS.

(defparameter *ch21-actions* '(left right up down))

(defun ch21-rollout (theta rs &optional (cap 60))
  "The undiscounted return of a rollout from (1 1) of the 4x3 world, the
  steps as (state action-index probabilities), and the rewards."
  (let* ((mdp *4x3-mdp*) (M (mdp-model mdp)) (R (mdp-rewards mdp))
	 (s (mdp-initial-state mdp)) (g 0) (steps nil) (rewards nil)
	 (rs (coerce rs 'vector)) (i 0))
    (flet ((draw () (prog1 (aref rs (mod i (length rs))) (incf i))))
      (loop repeat cap
	    do (incf g (gethash s R))
	       (push (gethash s R) rewards)
	       (when (member s (mdp-terminal-states mdp) :test #'equal) (return))
	       (let* ((prefs (mapcar #'(lambda (a) (gethash (list s a) theta 0)) *ch21-actions*))
		      (top (reduce #'max prefs))
		      (w (mapcar #'(lambda (p) (exp (- p top))) prefs))
		      (z (sum w))
		      (r (* (draw) z))
		      (k 0))
		 (loop while (and (< k 3) (>= r (nth k w)))
		       do (decf r (nth k w)) (incf k))
		 (push (list s k (mapcar #'(lambda (x) (/ x z)) w)) steps)
		 (let ((x (draw)) (next s))
		   (dolist (tr (transitions (nth k *ch21-actions*) s M))
		     (setf next (transition-destination tr))
		     (when (< x (transition-probability tr)) (return))
		     (decf x (transition-probability tr)))
		   (setf s next)))))
    (values g (nreverse steps) (nreverse rewards))))

(defun ch21-random-numbers (n) (loop repeat n collect (random 1d0)))

(defun ch21-policy-value (theta scenarios)
  (/ (sum scenarios #'(lambda (rs) (ch21-rollout theta rs))) (length scenarios)))

(defun ch21-reinforce (episodes alpha)
  "REINFORCE: theta += alpha G_t grad log pi(a_t | s_t), on fresh episodes."
  (let ((theta (make-hash-table :test #'equal)))
    (loop repeat episodes
	  do (multiple-value-bind (g steps rewards)
		 (ch21-rollout theta (ch21-random-numbers 200))
	       (declare (ignore g))
	       (loop for (s k probs) in steps
		     for tail on rewards
		     do (let ((return-to-go (sum tail)))
			  (loop for a in *ch21-actions* for j from 0 for p in probs
				do (incf (gethash (list s a) theta 0)
					 (* alpha return-to-go (- (if (= j k) 1 0) p))))))))
    theta))

(defun ch21-pegasus (scenarios iterations)
  "PEGASUS: hill climbing on the value of THETA on the fixed SCENARIOS;
  returns theta and its value."
  (let ((theta (make-hash-table :test #'equal))
	(states (loop for s being the hash-keys of (mdp-model *4x3-mdp*)
		      unless (member s (mdp-terminal-states *4x3-mdp*) :test #'equal)
			collect s))
	(best (ch21-policy-value (make-hash-table :test #'equal) scenarios)))
    (loop repeat iterations
	  do (let* ((key (list (random-element states) (random-element *ch21-actions*)))
		    (old (gethash key theta 0)))
	       (setf (gethash key theta) (+ old (if (< (random 1.0) 0.5) 1 -1)))
	       (let ((v (ch21-policy-value theta scenarios)))
		 (if (> v best)
		     (setf best v)
		   (setf (gethash key theta) old)))))
    (values theta best)))

;;; Exercise 21.9: tic-tac-toe between player functions (game state) -> move

(defun ch21-play-ttt (game x-player o-player)
  "Play GAME to the end; return its utility for X."
  (let ((state (game-initial-state game)))
    (loop until (game-over? game state)
          do (setf state (make-move game state
                                    (funcall (if (eq (current-player state) 'X)
                                                 x-player
                                                 o-player)
                                             game state))))
    (getf (game-state-scores state) 'X 0)))

(defun ch21-random-ttt-player (game state)
  (random-element (legal-moves game state)))

(defun ch21-ttt-outcomes (game player games)
  "The numbers of games, out of GAMES each, that PLAYER wins, draws and loses
  as X and as O against the random player."
  (flet ((tally (utilities)
           (list (count-if #'plusp utilities) (count-if #'zerop utilities)
                 (count-if #'minusp utilities))))
    (list (tally (loop repeat games
                       collect (ch21-play-ttt game player #'ch21-random-ttt-player)))
          (tally (loop repeat games
                       collect (- (ch21-play-ttt game #'ch21-random-ttt-player player)))))))

(defun ch21-self-play (seed)
  "Train the linear evaluation by TD self-play from the random state SEED;
  return the seed, the weights, and the games won, drawn and lost by the
  learned and by the untrained depth-2 players against the random player."
  (ch21-seed seed)
  (let* ((game (make-ttt-game))
         (weights (td-self-play game #'ttt-linear-features
                                :episodes 1500 :alpha 0.02))
         (learned (linear-evaluation-player weights #'ttt-linear-features 2))
         (untrained (linear-evaluation-player (make-list 8 :initial-element 0)
                                              #'ttt-linear-features 2)))
    (ch21-seed seed)
    (list seed weights
          (ch21-ttt-outcomes game learned 100)
          (ch21-ttt-outcomes game untrained 100))))

(defun ch21-self-play-ok-p (result)
  "The centre is worth having for X, a pair of the player to move wins, the
  learned player never loses as X, and it loses fewer games than the
  untrained one."
  (destructuring-bind (seed weights learned untrained) result
    (declare (ignore seed))
    (and (> (nth 2 weights) 0) (> (nth 2 weights) (nth 3 weights))
         (< (nth 7 weights) 0) (> (nth 4 weights) 0)
         (= (third (first learned)) 0)
         (< (reduce #'+ learned :key #'third) (reduce #'+ untrained :key #'third)))))

;;;; Helpers for the values of the community answers

(defun ch21-answer-vacuum-plans ()
  "The vacuum world of the community answer of exercise 21.6: reward 1 in
  the clean states (terminal), -0.1 per dirty square - 0.05 elsewhere,
  gamma = 0.9, deterministic moves.  Return an alist (start utility plan)."
  (let ((u (make-hash-table :test #'equal)))
    (flet ((reward (s) (if (ch21-vacuum-terminal-p s) 1 (- (* -1/10 (+ (second s) (third s))) 1/20)))
	   (best (s) (the-biggest #'(lambda (a) (gethash (ch21-vacuum-step s a) u)) '(suck left right))))
      (dolist (s *ch21-vacuum-states*) (setf (gethash s u) 0))
      (loop repeat 50
	    do (dolist (s *ch21-vacuum-states*)
		 (setf (gethash s u)
		       (if (ch21-vacuum-terminal-p s)
			   (reward s)
			 (+ (reward s) (* 9/10 (loop for a in '(left right suck)
						     maximize (gethash (ch21-vacuum-step s a) u))))))))
      (loop for s in *ch21-vacuum-states*
	    unless (ch21-vacuum-terminal-p s)
	      collect (list s (gethash s u)
			    (let ((x s))
			      (loop until (ch21-vacuum-terminal-p x)
				    collect (let ((a (best x))) (setf x (ch21-vacuum-step x a)) a))))))))

(defun ch21-plane (goal &optional bad blocked)
  "The least-squares plane (1 x y) of the utilities of the deterministic
  10x10 world with the +1 at GOAL, the -1 at BAD and the BLOCKED squares,
  and its sum of squared residuals; with deterministic moves and gamma = 1,
  U is 1 - 0.04 per step of the shortest path to GOAL."
  (let ((dist (make-hash-table :test #'equal)) (frontier (list goal)))
    (setf (gethash goal dist) 0)
    (loop while frontier
	  do (let ((next nil))
	       (dolist (s frontier)
		 (dolist (d '(up down left right))
		   (let ((n (ch21-grid-move s d)))
		     (unless (or (gethash n dist) (member n blocked :test #'equal) (equal n bad))
		       (setf (gethash n dist) (+ 1 (gethash s dist)))
		       (push n next)))))
	       (setf frontier next)))
    (let* ((states (remove-if #'(lambda (s) (member s blocked :test #'equal)) (ch21-grid-states)))
	   (ys (mapcar #'(lambda (s) (if (equal s bad) -1 (- 1 (* 1/25 (gethash s dist))))) states))
	   (rows (mapcar #'(lambda (s) (cons 1 s)) states))
	   (theta (ch20-normal-equations rows ys)))
      (list theta (loop for r in rows for y in ys
			sum (square (- y (loop for w in theta for x in r sum (* w x)))))))))

(deftest exercises-ch21
  "Test the exercises of chapter 21"

  ;; 21-Reinforcement-Learning/ex_1
  "ch21-ex01: ADP, TD and direct utility estimation approach the utilities"
  "of policy evaluation on the true model"
  ((setq ch21-true (ch21-true-utilities)))
  ((list (gethash '(4 3) ch21-true) (gethash '(4 2) ch21-true)) '(1 -1))
  ((ch21-mean-error (ch21-learn #'make-passive-adp-learner 1000 1) ch21-true)
   (< * 0.1))
  ((ch21-mean-error (ch21-learn #'make-passive-td-learner 1000 2) ch21-true)
   (< * 0.15))
  ((ch21-mean-error (ch21-learn #'make-passive-lms-learner 1000 3) ch21-true)
   (< * 0.15))

  ;; 21-Reinforcement-Learning/ex_3
  "ch21-ex03: prioritized sweeping with 5 updates per step approaches full ADP"
  ((setq ch21-full (make-hash-table :test #'equal)
	 ch21-swept (make-hash-table :test #'equal)
	 ch21-updates (list 0)
	 ch21-percepts (list nil)))
  ((progn (ch21-seed 3)
	  (ch21-run *4x3-passive-mdp*
		    (ch21-tee (make-passive-adp-learner ch21-full)
			      (ch21-make-sweeping-learner ch21-swept 5 ch21-updates)
			      (ch21-recorder ch21-percepts))
		    40)
	  t))
  ((<= (car ch21-updates) (* 5 (length (car ch21-percepts)))) t)
  ((loop for s being the hash-keys of ch21-full
	 maximize (abs (- (gethash s ch21-full) (gethash s ch21-swept))))
   (< * 0.1))

  ;; 21-Reinforcement-Learning/ex_6
  "ch21-ex06: Q-learning on the observable vacuum world learns to clean"
  ((setq ch21-q (make-hash-table :test #'equal)
	 ch21-starts (remove-if #'ch21-vacuum-terminal-p *ch21-vacuum-states*)))
  ((progn (ch21-seed 6)
	  (let ((program (make-exploring-tdq-learner '(left right suck) ch21-q)))
	    (loop repeat 20
		  do (dolist (start ch21-starts)
		       (ch21-run (ch21-vacuum-mdp start) program 1))))
	  t))
  ((every #'(lambda (start)
	      (let ((s start))
		(loop repeat 3
		      until (ch21-vacuum-terminal-p s)
		      do (setf s (ch21-vacuum-step
				  s (the-biggest #'(lambda (a) (q-entry ch21-q a s))
						 '(left right suck)))))
		(ch21-vacuum-terminal-p s)))
	  ch21-starts)
   t)

  "As in the community answer, in the model of the answer (-0.1 per dirty"
  "square - 0.05, gamma = 0.9): the optimal plans, and the utilities 0.2225,"
  "0.75 and 0.525 that max_a Q(s, a) learns"
  ((let ((plans (ch21-answer-vacuum-plans)))
     (flet ((entry (s) (rest (assoc s plans :test #'equal))))
       (list (second (entry '(A 1 1))) (second (entry '(A 0 1))) (second (entry '(B 1 0)))
	     (second (entry '(A 1 0))) (second (entry '(B 0 1)))
	     (mapcar #'(lambda (s) (first (entry s))) '((A 1 1) (B 1 1) (A 1 0) (B 0 1) (A 0 1) (B 1 0))))))
   '((suck right suck) (right suck) (left suck) (suck) (suck) (89/400 89/400 3/4 3/4 21/40 21/40)))

  ;; 21-Reinforcement-Learning/ex_7
  "ch21-ex07: direct utility estimation on 10x10 worlds, and a linear fit"
  "in x and y of its estimates, good with the goal in a corner only"
  ((setq ch21-ends (list nil)))
  ((progn (ch21-seed 7)
	  (setq ch21-corner (ch21-direct-utilities '(10 10) 150 ch21-ends)
		ch21-centre (ch21-direct-utilities '(5 5) 150 ch21-ends))
	  t))
  ((mapcar #'mdp-percept-state (car ch21-ends))
   (and (= (length *) 300)
	(= (count '(10 10) * :test #'equal) 150)
	(= (count '(5 5) * :test #'equal) 150)))
  ((list (ch21-fit (loop for s being the hash-keys of ch21-corner collect s)
		   ch21-corner #'ch21-xy)
	 (ch21-fit (loop for s being the hash-keys of ch21-centre collect s)
		   ch21-centre #'ch21-xy))
   (and (< (first *) (second *))
	;; the values of the SBCL generator with this seed; the book fixes no
	;; outcome
	#+sbcl (approximately-equal * '(0.002229123854861986d0 0.014551831800108335d0) 1d-12)))
  ((let ((corner (ch21-grid-mdp '(10 10))) (centre (ch21-grid-mdp '(5 5))))
     (list (ch21-fit (ch21-grid-states) (value-iteration corner) #'ch21-xy)
	   (ch21-fit (ch21-grid-states) (value-iteration centre) #'ch21-xy)))
   (< (* 10 (first *)) (second *)))
  "As in the community answer: the mean absolute errors (tabular, linear)"
  "w.r.t. the true utilities after 300 trials, with the features (1, x, y)"
  "scaled to [0, 1], in the 10x10 world with the goal in the corner and in"
  "the middle, and in the 4x3 world"
  ((progn (ch21-seed 7) (ch21-all-due-errors))
   (destructuring-bind ((corner-tabular corner-linear corner-gap)
			(middle-tabular middle-linear middle-gap)
			(world-tabular world-linear world-gap)) *
     (declare (ignore world-gap))
     ;; U is about linear in x and y with the goal in the corner, not in the
     ;; middle: there the linear estimates are better than the tabular ones
     ;; and close to them, elsewhere worse
     (and (< corner-linear corner-tabular)
	  (> middle-linear middle-tabular)
	  (> world-linear world-tabular)
	  (< corner-gap (/ middle-gap 2))
	  ;; the values of the SBCL generator with this seed; they cannot equal
	  ;; those of aima-python, (0.044, 0.020), (0.030, 0.145) and (0.076,
	  ;; 0.117)
	  #+sbcl (approximately-equal
		  (mapcar #'(lambda (e) (subseq e 0 2)) *)
		  '((0.021091 0.013966254152520275d0)
		    (0.024716714 0.1664935718139426d0)
		    (0.029810479 0.10701821122232213d0))
		  1d-12))))

  ;; 21-Reinforcement-Learning/ex_10
  "ch21-ex10: the true utilities of deterministic 10x10 worlds, and linear"
  "fits with and without the distance to the goal"
  ((setq ch21-corner (value-iteration (ch21-grid-mdp '(10 10) t))
	 ch21-centre (value-iteration (ch21-grid-mdp '(5 5) t))))
  ((every #'(lambda (s)
	      (and (approximately-equal (gethash s ch21-corner)
					(- 1 (* 0.04 (ch21-manhattan s '(10 10)))) 1e-4)
		   (approximately-equal (gethash s ch21-centre)
					(- 1 (* 0.04 (ch21-manhattan s '(5 5)))) 1e-4)))
	  (ch21-grid-states))
   t)
  ((list (ch21-fit (ch21-grid-states) ch21-corner #'ch21-xy)
	 (ch21-fit (ch21-grid-states) ch21-centre #'ch21-xy)
	 (ch21-fit (ch21-grid-states) ch21-centre
		   #'(lambda (s) (append (ch21-xy s)
					 (list (float (ch21-manhattan s '(5 5)) 1d0))))))
   (destructuring-bind (corner centre centre-distance) *
     (and (< corner 1d-8) (> centre 1d-4) (< centre-distance 1d-8))))

  "As in the community answer: the least-squares plane in the book's"
  "coordinates and its sum of squared residuals, for (a) the +1 at (10,10),"
  "(b) with the -1 at (10,1), (c) with obstacles, (d) with the wall from"
  "(5,2) to (5,9), and (e) the +1 at (5,5)"
  ((mapcar #'(lambda (args) (apply #'ch21-plane args))
	   '(((10 10)) ((10 10) (10 1))
	     ((10 10) (10 1) ((1 2) (1 5) (3 7) (4 6) (6 5) (6 10) (7 2) (7 3) (8 4) (9 4)))
	     ((10 10) (10 1) ((5 2) (5 3) (5 4) (5 5) (5 6) (5 7) (5 8) (5 9)))
	     ((5 5))))
   (approximately-equal * '(((0.2 0.04 0.04) 0) ((0.1836 0.0311 0.0489) 2.5307)
			    ((0.1798 0.0319 0.0475) 2.5857) ((0.1796 0.0311 0.0494) 2.5259)
			    ((0.8667 -0.0061 -0.0061) 0.6594))
			1e-4))

  ;; 21-Reinforcement-Learning/ex_11
  "ch21-ex11: REINFORCE and PEGASUS improve on the uniform random policy"
  ((progn (ch21-seed 11)
	  (setq ch21-scenarios (loop repeat 20 collect (ch21-random-numbers 200))
		ch21-initial (ch21-policy-value (make-hash-table :test #'equal) ch21-scenarios))
	  t))
  ((ch21-policy-value (ch21-reinforce 200 0.1) ch21-scenarios)
   (> * (+ ch21-initial 0.3)))
  ((multiple-value-list (ch21-pegasus ch21-scenarios 80))
   (destructuring-bind (theta best) *
     (and (> best (+ ch21-initial 0.3))
	  (= best (ch21-policy-value theta ch21-scenarios)))))

  ;; 21-Reinforcement-Learning/ex_9
  "ch21-ex09: TD self-play learns a linear tic-tac-toe evaluation that"
  "never loses as X to the random player, from 3 seeds"
  ((mapcar #'ch21-self-play '(9 10 11))
   (and (every #'ch21-self-play-ok-p *)
	;; the weights and the games won, drawn and lost (as X, as O) by the
	;; learned and the untrained player, with the SBCL generator and
	;; these seeds; the book fixes no outcome
	#+sbcl
	(approximately-equal
	 *
	 '((9 (0.06340573629588139d0 0.11888317769760512d0 0.4402360546202115d0
	       -0.036686936082849265d0 0.44346542017353624d0 -0.08618283989144086d0
	       0.07356614512010266d0 -1.3209220066470615d0)
	    ((100 0 0) (86 14 0)) ((99 1 0) (73 19 8)))
	   (10 (0.09039774829294919d0 0.08359695707786197d0 0.38813136507450846d0
		-0.10387838013342465d0 0.4653315238241269d0 -0.10388002471754838d0
		0.05503422302271917d0 -1.2433327003325212d0)
	    ((100 0 0) (91 9 0)) ((94 3 3) (68 20 12)))
	   (11 (0.06629794426249526d0 0.1099793738985447d0 0.3149045987815188d0
		-0.11544227654776806d0 0.49286958526970837d0 -0.10286524307344738d0
		0.06059843102288885d0 -1.234640783032577d0)
	    ((100 0 0) (87 13 0)) ((91 6 3) (84 13 3))))
	 1d-12)))
  )
