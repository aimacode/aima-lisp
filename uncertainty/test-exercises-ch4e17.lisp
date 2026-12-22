;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e17.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 17

(defun ch4e17-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) tolerance))

(defun ch4e17-mdp (transitions &optional terminals)
  "An MDP from TRANSITIONS, an alist (state (action (p s1 r) ...) ...), and
  the reward function R(s, a, s1) that VALUE-ITERATION-SEQUENCE takes."
  (let ((rewards (make-hash-table :test #'equal)))
    (loop for (s . acts) in transitions
	  do (loop for (a . outcomes) in acts
		   do (loop for (p s1 r) in outcomes
			    do (setf (gethash (list s a s1) rewards) r))))
    (values (alists->mdp
	     (mapcar #'(lambda (entry)
			 (cons (car entry)
			       (mapcar #'(lambda (act)
					   (list (car act)
						 (mapcar #'(lambda (o) (list (second o) (first o)))
							 (cdr act))))
				       (cdr entry))))
		     transitions)
	     (mapcar #'(lambda (s) (list s 0)) (append (mapcar #'car transitions) terminals))
	     :terminal-states terminals)
	    #'(lambda (s a s1) (gethash (list s a s1) rewards)))))

(defun ch4e17-value-iteration (transitions terminals gamma k)
  (multiple-value-bind (mdp reward) (ch4e17-mdp transitions terminals)
    (value-iteration-sequence mdp k :reward reward :gamma gamma)))

(defun ch4e17-v (V s)
  (gethash s V))

(defun ch4e17-converged-at (Vs &optional s)
  "The first k from which V_k stays equal to the last V (in state S, or
  everywhere)."
  (let* ((final (car (last Vs)))
	 (keys (if s (list s) (loop for key being the hash-keys of final collect key))))
    (loop for k from 0
	  for tail on Vs
	  when (every #'(lambda (V)
			  (every #'(lambda (x) (ch4e17-close? (gethash x V) (gethash x final)))
				 keys))
		      tail)
	    return k)))

(defun ch4e17-optimal-actions (transitions V gamma)
  "For each state, the actions whose Q-value is within 1e-9 of the best."
  (mapcar #'(lambda (entry)
	      (flet ((q (act)
		       (loop for (p s1 r) in (cdr act) sum (* p (+ r (* gamma (gethash s1 V)))))))
		(let ((best (reduce #'max (mapcar #'q (cdr entry)))))
		  (cons (car entry)
			(loop for act in (cdr entry)
			      when (ch4e17-close? (q act) best) collect (car act))))))
	  transitions))

;;; Tetris on a 4x4 board, with a square and a horizontal domino (4e/17/UCTT)

(defconstant +ch4e17-width+ 4)
(defconstant +ch4e17-height+ 4)

(defun ch4e17-cell< (a b)
  (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b)))))

(defun ch4e17-drop (board piece column)
  "The board (the sorted list of the filled cells) after a piece of width
  PIECE falls at COLUMN, the lines cleared, and whether the game is over."
  (let* ((columns (loop for c from column below (+ column piece) collect c))
	 (base (reduce #'max (mapcar #'(lambda (c)
					 (reduce #'max (mapcar #'(lambda (cell)
								   (if (= (first cell) c)
								       (+ (second cell) 1)
								     0))
							       board)
						 :initial-value 0))
				     columns))))
    (if (>= base +ch4e17-height+)
	(values board 0 t)
      (let* ((cells (append board (mapcar #'(lambda (c) (list c base)) columns)))
	     (full (loop for y below +ch4e17-height+
			 when (loop for x below +ch4e17-width+
				    always (member (list x y) cells :test #'equal))
			   collect y))
	     (kept (loop for (x y) in cells
			 unless (member y full)
			   collect (list x (- y (count-if #'(lambda (f) (< f y)) full))))))
	(values (sort kept #'ch4e17-cell<) (length full) nil)))))

(defun ch4e17-placements (piece)
  (loop for c from 0 to (- +ch4e17-width+ piece) collect c))

(defun ch4e17-random-piece (&optional (state *random-state*))
  (if (= (random 2 state) 0) 1 2))

(defun ch4e17-play (choose pieces-state &optional (pieces 20))
  "The lines cleared by the policy CHOOSE (board piece) -> column, the
  pieces drawn from PIECES-STATE."
  (let ((board nil) (total 0))
    (loop repeat pieces
	  do (let ((piece (ch4e17-random-piece pieces-state)))
	       (multiple-value-bind (b lines over) (ch4e17-drop board piece (funcall choose board piece))
		 (setf board b)
		 (incf total lines)
		 (when over (return)))))
    total))

(defun ch4e17-uct (board piece &key (simulations 40) (depth 8) (c (sqrt 2d0)))
  "UCT for the Tetris MDP: decision nodes are (board piece), the next piece
  is the chance outcome, and the rollouts are random."
  (let ((N (make-hash-table :test #'equal))
	(Q (make-hash-table :test #'equal)))
    (labels ((rollout (board depth)
	       (let ((total 0))
		 (loop repeat depth
		       do (let ((piece (ch4e17-random-piece)))
			    (multiple-value-bind (b lines over)
				(ch4e17-drop board piece (random-element (ch4e17-placements piece)))
			      (setf board b)
			      (incf total lines)
			      (when over (return)))))
		 total))
	     (simulate (board piece depth)
	       (if (= depth 0)
		   0
		 (let ((node (list board piece)))
		   (if (not (nth-value 1 (gethash node N)))
		       (progn
			 (setf (gethash node N) 0)
			 (dolist (a (ch4e17-placements piece))
			   (setf (gethash (list node a) Q) (cons 0 0d0)))
			 (multiple-value-bind (after lines over)
			     (ch4e17-drop board piece (random-element (ch4e17-placements piece)))
			   (+ lines (if over 0 (rollout after (- depth 1))))))
		     (let ((a (the-biggest
			       #'(lambda (a)
				   (let ((q (gethash (list node a) Q)))
				     (if (= (car q) 0)
					 most-positive-double-float
				       (+ (/ (cdr q) (car q))
					  (* c (sqrt (/ (log (gethash node N)) (car q))))))))
			       (ch4e17-placements piece))))
		       (multiple-value-bind (after lines over) (ch4e17-drop board piece a)
			 (let ((value (+ lines (if over
						   0
						 (simulate after (ch4e17-random-piece) (- depth 1)))))
			       (q (gethash (list node a) Q)))
			   (incf (gethash node N))
			   (incf (car q))
			   (incf (cdr q) value)
			   value))))))))
      (dotimes (i simulations)
	(simulate board piece depth))
      (the-biggest #'(lambda (a) (car (gethash (list (list board piece) a) Q)))
			 (ch4e17-placements piece)))))

;;; Grid worlds with exits (4e/17/GMDP, 4e/17/DLR)

(defparameter *ch4e17-moves* '((up 0 1) (down 0 -1) (left -1 0) (right 1 0)))

(defun ch4e17-exit-grid (cells exits &key (shift 0) (scale 1))
  "A deterministic grid world: moves into a wall stay, the cells in EXITS
  (an alist cell -> reward) have the action EXIT, with their reward, to the
  terminal END; every other reward is 0, and the rewards are changed to
  SCALE * R + SHIFT."
  (mapcar #'(lambda (c)
	      (cons c (append
		       (mapcar #'(lambda (move)
				   (let ((c1 (list (+ (first c) (second move))
						   (+ (second c) (third move)))))
				     (list (first move)
					   (list 1 (if (member c1 cells :test #'equal) c1 c) shift))))
			       *ch4e17-moves*)
		       (let ((exit (assoc c exits :test #'equal)))
			 (when exit
			   (list (list 'exit (list 1 'end (+ (* scale (cdr exit)) shift)))))))))
	  cells))

(defparameter *ch4e17-gmdp*
  (loop for x below 4 append (loop for y below 3 unless (and (= x 1) (= y 1)) collect (list x y))))

(defun ch4e17-pacman-run (&key (extra 0) (R-A 64) (gamma 1/2) (shift 0) (scale 1)
			       (iterations 300))
  "The grid of the figure: S = (0 1), A at the end of the top row, B = (1 0),
  and EXTRA cells added between C = (1 2) and A.  Return the values of value
  iteration, and the exit taken by the optimal policy from S: A, B, TIE
  (when it is not unique) or NEVER."
  (let* ((top (loop for x below (+ 3 extra) collect (list x 2)))
	 (cells (append top '((0 1) (0 0) (1 0))))
	 (A (car (last top)))
	 (transitions (ch4e17-exit-grid cells (list (cons A R-A) (cons '(1 0) 16))
					:shift shift :scale scale))
	 (Vs (ch4e17-value-iteration transitions '(end) gamma iterations))
	 (policy (ch4e17-optimal-actions transitions (car (last Vs)) gamma))
	 (s '(0 1))
	 (seen nil))
    (loop while (and (not (member s seen :test #'equal))
		     (= (length (cdr (assoc s policy :test #'equal))) 1))
	  do (push s seen)
	     (let ((action (first (cdr (assoc s policy :test #'equal)))))
	       (when (eq action 'exit)
		 (return-from ch4e17-pacman-run (values Vs (if (equal s A) 'A 'B))))
	       (setf s (second (second (assoc action
					      (cdr (assoc s transitions :test #'equal))))))))
    (values Vs (if (> (length (cdr (assoc s policy :test #'equal))) 1) 'tie 'never))))

;;; The voicemail POMDP of Section 17.4, and POMCP (4e/17/POMC)

(defun ch4e17-voicemail ()
  "The states are 0 and 1; SAVE and DELETE leave the state to the next
  message, ASK keeps it and observes it."
  (make-pomdp
   :states '(0 1) :actions '(save delete ask) :percepts '(0 1) :gamma 19/20
   :action-dependent t
   :transition #'(lambda (s a s2)
		   (if (eq a 'ask)
		       (if (= s s2) 1 0)
		     (if (= s2 0) 13/20 7/20)))
   :sensor #'(lambda (e s2 a)
	       (if (eq a 'ask)
		   (nth e (if (= s2 0) '(4/5 1/5) '(3/10 7/10)))
		 1/2))
   :reward #'(lambda (s a)
	       (nth s (ecase a (save '(5 -10)) (delete '(-20 5)) (ask '(-1 -1)))))))

(defun ch4e17-sample-index (probabilities)
  (let ((r (random 1d0)))
    (loop for p in probabilities for i from 0
	  do (decf r p)
	  when (< r 0) return i
	  finally (return (- (length probabilities) 1)))))

(defun ch4e17-pomcp (pomdp particles depth simulations &optional (c 30))
  "POMCP with the POMDP as a generative model: each simulation samples a
  state from the particles of the root, and UCT runs over the histories of
  actions and percepts.  Return the best action and its estimated value."
  (let ((N (make-hash-table :test #'equal))
	(Q (make-hash-table :test #'equal))
	(states (pomdp-states pomdp))
	(actions (pomdp-actions pomdp)))
    (labels ((generate (s a)
	       (let* ((s1 (nth (ch4e17-sample-index
				(mapcar #'(lambda (s2) (funcall (pomdp-transition pomdp) s a s2)) states))
			       states))
		      (o (nth (ch4e17-sample-index
			       (mapcar #'(lambda (e) (pomdp-sensor-probability pomdp e s1 a))
				       (pomdp-percepts pomdp)))
			      (pomdp-percepts pomdp))))
		 (values s1 o (pomdp-state-reward pomdp s a))))
	     (simulate (s h depth)
	       (if (= depth 0)
		   0
		 (progn
		   (unless (nth-value 1 (gethash h N))
		     (setf (gethash h N) 0)
		     (dolist (a actions) (setf (gethash (list h a) Q) (cons 0 0d0))))
		   (let ((a (the-biggest
			     #'(lambda (a)
				 (let ((q (gethash (list h a) Q)))
				   (if (= (car q) 0)
				       most-positive-double-float
				     (+ (/ (cdr q) (car q))
					(* c (sqrt (/ (log (gethash h N)) (car q))))))))
			     actions)))
		     (multiple-value-bind (s1 o r) (generate s a)
		       (let ((value (+ r (* (pomdp-gamma pomdp)
					    (simulate s1 (append h (list (list a o))) (- depth 1)))))
			     (q (gethash (list h a) Q)))
			 (incf (gethash h N))
			 (incf (car q))
			 (incf (cdr q) value)
			 value)))))))
      (dotimes (i simulations)
	(simulate (random-element particles) nil depth))
      (let* ((best (the-biggest #'(lambda (a) (car (gethash (list nil a) Q))) actions))
	     (q (gethash (list nil best) Q)))
	(values best (/ (cdr q) (car q)))))))

(defun ch4e17-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(defun ch4e17-random-state (n)
  "A random state for the stream of pieces N, the same on every call."
  #+sbcl (sb-ext:seed-random-state n)
  #-sbcl (progn n (make-random-state nil)))

(deftest exercises-ch4e17
  "Test the exercises new in the 4th edition, chapter 17"

  ;; 4e17-Making-Complex-Decisions/ex_1
  ;; 4e/17/UCTT
  "ch4e17-ex01: dropping and clearing lines; UCT clears more lines than the"
  "random policy, on the same sequences of pieces"
  ((multiple-value-bind (board lines over) (ch4e17-drop nil 2 0)
     (declare (ignore lines over))
     (multiple-value-list (ch4e17-drop board 2 2)))
   '(nil 1 nil))
  ((ch4e17-seed 1))
  ((let ((random-policy (loop for s below 4
			      sum (ch4e17-play #'(lambda (b p) (declare (ignore b))
						   (random-element (ch4e17-placements p)))
					       (ch4e17-random-state (+ 100 s)))))
	 (with-uct (loop for s below 4
			 sum (ch4e17-play #'ch4e17-uct (ch4e17-random-state (+ 100 s))))))
     (> with-uct random-policy))
   t)

  ;; 4e17-Making-Complex-Decisions/ex_4
  ;; 4e/17/CUGD
  "ch4e17-ex04: as in the authors' answer: k = 3N, then (gamma p)^3N / gamma,"
  "and V*"
  ((let* ((N 1) (p 0.5d0) (gamma 0.9d0)
	  (cells (loop for x from 0 to N
		       append (loop for y from 0 to N
				    append (loop for z from 0 to N collect (list x y z)))))
	  (goal (list N N N))
	  (steps '((+x 1 0 0) (-x -1 0 0) (+y 0 1 0) (-y 0 -1 0) (+z 0 0 1) (-z 0 0 -1)))
	  (transitions
	   (loop for c in cells
		 unless (equal c goal)
		   collect (cons c (cons (list 'stay (list 1 c 0))
					 (loop for (name . d) in steps
					       for c1 = (mapcar #'+ c d)
					       when (every #'(lambda (x) (<= 0 x N)) c1)
						 collect (list name
							       (list p c1 (if (equal c1 goal) 1 0))
							       (list (- 1 p) c 0)))))))
	  (Vs (ch4e17-value-iteration transitions (list goal) gamma 400))
	  (k (position-if #'(lambda (V) (> (ch4e17-v V '(0 0 0)) 0)) Vs)))
     (list (= k (* 3 N))
	   (ch4e17-close? (ch4e17-v (nth k Vs) '(0 0 0)) (/ (expt (* gamma p) (* 3 N)) gamma))
	   (ch4e17-close? (ch4e17-v (car (last Vs)) '(0 0 0))
			  (/ (expt (/ (* gamma p) (+ (- 1 gamma) (* gamma p))) (* 3 N)) gamma))))
   '(t t t))

  ;; 4e17-Making-Complex-Decisions/ex_5
  ;; 4e/17/VALG
  "ch4e17-ex05: V_1 is the best expected reward of one step; with"
  "nonnegative rewards, V_k never decreases and never passes V*"
  ((ch4e17-seed 5))
  ((loop repeat 20
	 always (let* ((states '(0 1 2 3))
		       (transitions
			(mapcar #'(lambda (s)
				    (cons s (mapcar #'(lambda (a)
							(let ((w (loop repeat 4 collect (random 1d0))))
							  (cons a (loop for x in w for s1 in states
									collect (list (/ x (reduce #'+ w))
										      s1
										      (random 5d0))))))
						    '(a b))))
				states))
		       (Vs (ch4e17-value-iteration transitions nil 0.8d0 150))
		       (final (car (last Vs))))
		  (and (every #'(lambda (s)
				  (ch4e17-close? (ch4e17-v (second Vs) s)
						 (reduce #'max (mapcar #'(lambda (act)
									   (loop for (p s1 r) in (cdr act)
										 sum (* p r)))
								       (cdr (assoc s transitions))))))
			      states)
		       (loop for (Vk Vk1) on Vs while Vk1
			     always (every #'(lambda (s)
					       (and (<= (ch4e17-v Vk s) (+ (ch4e17-v Vk1 s) 1e-12))
						    (<= (ch4e17-v Vk s) (+ (ch4e17-v final s) 1e-9))))
					   states)))))
   t)

  ;; 4e17-Making-Complex-Decisions/ex_6
  ;; 4e/17/GMDP
  "ch4e17-ex06: (a)(ii) a discount factor can change the optimal policy: two"
  "states with a reward of 1 for each move between them, and an exit from B"
  "worth 100"
  ((mapcar #'(lambda (gamma)
	       (let* ((transitions '((A (move (1 B 1)))
				     (B (move (1 A 1)) (exit (1 end 100)))))
		      (Vs (ch4e17-value-iteration transitions '(end) gamma 20000)))
		 (cdr (assoc 'B (ch4e17-optimal-actions transitions (car (last Vs)) gamma)))))
	   '(0.5d0 0.999d0))
   '((exit) (move)))
  "(b) the first grid, with A = (1 0) and B = (0 2): the values and the"
  "convergence as in the authors' answer, and the changes of the rewards"
  "that keep the policy"
  ((let* ((exits '(((3 2) . 1) ((3 0) . 100)))
	  (transitions (ch4e17-exit-grid *ch4e17-gmdp* exits))
	  (Vs (ch4e17-value-iteration transitions '(end) 1/2 40))
	  (policy (ch4e17-optimal-actions transitions (car (last Vs)) 1/2)))
     (list (ch4e17-v (car (last Vs)) '(1 0))
	   (ch4e17-v (car (last Vs)) '(0 2))
	   (ch4e17-converged-at Vs)
	   (loop for (name changed . change)
		   in `((I ,exits :scale 10) (II ,exits :shift 1)
			(III ,(mapcar #'(lambda (e) (cons (car e) (expt (cdr e) 2))) exits))
			(IV ,exits :scale 0 :shift -1))
		 when (let ((transitions (apply #'ch4e17-exit-grid *ch4e17-gmdp* changed change)))
			(equal (ch4e17-optimal-actions
				transitions
				(car (last (ch4e17-value-iteration transitions '(end) 1/2 200)))
				1/2)
			       policy))
		   collect name)))
   '(25 25/8 6 (I II III)))
  "(c) the second grid, with an exit worth x at (0 0); C = (1 2)"
  ((loop for x in '(40 49 50 51 100 200 201 250)
	 always (let* ((transitions (ch4e17-exit-grid *ch4e17-gmdp*
						      `(((3 2) . 1) ((3 0) . 100) ((0 0) . ,x))))
		       (Vs (ch4e17-value-iteration transitions '(end) 1/2 60))
		       (left (equal (cdr (assoc '(1 2) (ch4e17-optimal-actions
							transitions (car (last Vs)) 1/2)
						:test #'equal))
				    '(left)))
		       (k (ch4e17-converged-at Vs)))
		  (and (eq left (> x 50))
		       (eq (= k 4) (<= 50 x 200))
		       (>= k 4))))
   t)

  ;; 4e17-Making-Complex-Decisions/ex_8
  ;; 4e/17/DLR
  "ch4e17-ex08: (a) as in the authors' answer: up, towards A, with V*(S) = 8"
  "from k = 4, through 0, 4, 8"
  ((multiple-value-bind (Vs exit) (ch4e17-pacman-run)
     (list exit (ch4e17-v (car (last Vs)) '(0 1)) (ch4e17-converged-at Vs '(0 1))
	   (sort (remove-duplicates (mapcar #'(lambda (V) (ch4e17-v V '(0 1))) Vs)) #'<)))
   '(A 8 4 (0 4 8)))
  "(b)(i), (ii) exit from B for gamma < 1/4 and for R(A) < 32"
  ((list (mapcar #'(lambda (g) (nth-value 1 (ch4e17-pacman-run :gamma g))) '(1/5 6/25 13/50 3/10))
	 (mapcar #'(lambda (r) (nth-value 1 (ch4e17-pacman-run :R-A r))) '(16 31 33 64)))
   '((B B A A) (B B A A)))
  "(iii) the changes that stop the exit from A: (B), (D), (E); (iv) one cell"
  "more makes a tie, two make Pacman exit from B: x >= 2"
  ((list (loop for (name . change) in '((A :shift 1) (B :shift 100) (C :shift -1)
					(D :shift -100) (E :scale -1) (F :scale 2))
	       unless (eq (nth-value 1 (apply #'ch4e17-pacman-run change)) 'A)
		 collect name)
	 (mapcar #'(lambda (x) (nth-value 1 (ch4e17-pacman-run :extra x))) '(0 1 2 3)))
   '((B D E) (A tie B B)))
  "(c) only (D), +1 with gamma = 1, never converges"
  ((loop for (name . change) in '((A :shift 100 :gamma 9/10) (B :shift -100 :gamma 9/10)
				  (C :shift -1 :gamma 1) (D :shift 1 :gamma 1))
	 always (let* ((Vs (apply #'ch4e17-pacman-run :iterations 400 change))
		       (n (length Vs)))
		  (eq (> (abs (- (ch4e17-v (nth (- n 1) Vs) '(0 1)) (ch4e17-v (nth (- n 2) Vs) '(0 1))))
			 1e-6)
		      (eq name 'D))))
   t)

  ;; 4e17-Making-Complex-Decisions/ex_11
  ;; 4e/17/POMC
  "ch4e17-ex11: on the voicemail POMDP, POMCP chooses the action of the"
  "exact look-ahead, and estimates its value"
  ((ch4e17-seed 11))
  ((let ((pomdp (ch4e17-voicemail)))
     (every #'(lambda (belief)
		(let ((particles (loop repeat 1000 collect (ch4e17-sample-index belief))))
		  (multiple-value-bind (action value) (ch4e17-pomcp pomdp particles 3 20000)
		    (multiple-value-bind (best exact) (ddn-lookahead pomdp belief 3)
		      (and (eq action best) (< (abs (- value exact)) 1.5))))))
	    '((1/2 1/2) (9/10 1/10) (1/10 9/10))))
   t)
  )
