;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch17.lisp

;;;; Tests of the exercises of chapter 17

;;; The 4x3 world

(defparameter *ch17-4x3-states* (mapcar #'car *4x3-R-data*))

(defun ch17-terminal-p (s mdp)
  (member s (mdp-terminal-states mdp) :test #'equal))

(defun ch17-nonterminal-states (mdp)
  (remove-if #'(lambda (s) (ch17-terminal-p s mdp)) *ch17-4x3-states*))

(defun ch17-add (key amount alist)
  "ALIST with AMOUNT added to the value of KEY."
  (let ((pair (assoc key alist :test #'equal)))
    (if pair
        (progn (incf (cdr pair) amount) alist)
      (append alist (list (cons key amount))))))

(defun ch17-propagate (dist actions mdp)
  "The distribution of the state after executing ACTIONS from the alist
  distribution DIST; a terminal state stays where it is."
  (dolist (a actions dist)
    (let ((next nil))
      (loop for (s . p) in dist
            do (let ((ts (transitions a s (mdp-model mdp))))
                 (if (null ts)
                     (setf next (ch17-add s p next))
                   (dolist (tr ts)
                     (setf next (ch17-add (transition-destination tr)
                                          (* p (transition-probability tr))
                                          next))))))
      (setf dist next))))

(defun ch17-simulate (s actions mdp)
  "The final state of one simulated execution of ACTIONS from S."
  (dolist (a actions s)
    (let ((ts (transitions a s (mdp-model mdp))))
      (when ts
        (setf s (or (random-transition ts) s))))))

(defun ch17-matches-simulation-p (actions n tolerance)
  "Does the propagated distribution sum to 1 and agree with the frequencies
  of N simulated executions of ACTIONS from (1 1)?"
  (let ((dist (ch17-propagate (list (cons '(1 1) 1)) actions *4x3-mdp*))
        (counts nil))
    (dotimes (i n)
      (setf counts (ch17-add (ch17-simulate '(1 1) actions *4x3-mdp*) 1 counts)))
    (and (approximately-equal (reduce #'+ dist :key #'cdr) 1 1e-5)
         (every #'(lambda (pair) (assoc (car pair) dist :test #'equal)) counts)
         (every #'(lambda (pair)
                    (approximately-equal
                     (cdr pair)
                     (/ (or (cdr (assoc (car pair) counts :test #'equal)) 0) n)
                     tolerance))
                dist))))

;;; Discounting with an undiscounted solver: every action ends, with
;;; probability 1 - gamma, in a terminal state DEAD of reward 0.

(defun ch17-discount-entry (entry gamma)
  "An (action transitions) model entry, discounted by GAMMA."
  (destructuring-bind (a transitions &rest rest) entry
    (declare (ignore rest))
    (list a (if transitions
                (append (mapcar #'(lambda (tr)
                                    (list (transition-destination tr)
                                          (* gamma (transition-probability tr))))
                                transitions)
                        (list (list 'dead (- 1 gamma))))
              nil))))

(defun ch17-discounted-mdp (mdp gamma
                            &optional (reward #'(lambda (s r) (declare (ignore s)) r)))
  "A copy of MDP discounted by GAMMA, whose rewards are (REWARD s r) for
  each state s of reward r."
  (let ((new (make-mdp :initial-state (mdp-initial-state mdp)
                       :terminal-states (cons 'dead (mdp-terminal-states mdp)))))
    (maphash #'(lambda (s entries)
                 (setf (gethash s (mdp-model new))
                       (mapcar #'(lambda (entry) (ch17-discount-entry entry gamma))
                               entries)))
             (mdp-model mdp))
    (maphash #'(lambda (s r) (setf (gethash s (mdp-rewards new)) (funcall reward s r)))
             (mdp-rewards mdp))
    (setf (gethash 'dead (mdp-rewards new)) 0)
    new))

(defun ch17-with-rewards (mdp reward)
  "MDP with the rewards (REWARD s r), on the same model."
  (let ((new (make-mdp :initial-state (mdp-initial-state mdp)
                       :model (mdp-model mdp)
                       :terminal-states (mdp-terminal-states mdp))))
    (maphash #'(lambda (s r) (setf (gethash s (mdp-rewards new)) (funcall reward s r)))
             (mdp-rewards mdp))
    new))

(defun ch17-living-reward (r)
  "A reward function that gives R to every nonterminal state of the 4x3 world."
  #'(lambda (s old) (if (ch17-terminal-p s *4x3-mdp*) old r)))

(defun ch17-greedy-policy (U mdp states)
  "The alist of the actions of the deterministic greedy policy for U."
  (mapcar #'(lambda (s)
              (cons s (dmax-choice s U (mdp-model mdp) (mdp-rewards mdp))))
          states))

(defun ch17-max-q (s U mdp)
  (reduce #'max (mapcar #'(lambda (a) (q-value a s U (mdp-model mdp) nil))
                        (actions s (mdp-model mdp)))))

;;; The occupancy of a policy

(defun ch17-policy-matrix (policy mdp states)
  "The transition matrix among STATES of the alist POLICY."
  (mapcar #'(lambda (s)
              (let ((ts (transitions (cdr (assoc s policy :test #'equal)) s
                                     (mdp-model mdp))))
                (mapcar #'(lambda (s2)
                            (loop for tr in ts
                                  when (equal (transition-destination tr) s2)
                                    sum (transition-probability tr)))
                        states)))
          states))

(defun ch17-row-times-matrix (v m)
  (apply #'mapcar #'+ (mapcar #'(lambda (x row) (mapcar #'(lambda (y) (* x y)) row))
                              v m)))

(defun ch17-stationary (m &optional (iterations 3000))
  "An invariant distribution of the stochastic matrix M, by powers of the
  lazy chain (I + M) / 2 from the uniform distribution."
  (let ((v (make-list (length m) :initial-element (/ 1d0 (length m)))))
    (loop repeat iterations
          do (setf v (mapcar #'(lambda (x y) (/ (+ x y) 2))
                             v (ch17-row-times-matrix v m)))
             ;; renormalise: the rows sum to 1 only up to single-float error
             (let ((total (reduce #'+ v)))
               (setf v (mapcar #'(lambda (x) (/ x total)) v))))
    v))

;;; Grid worlds: each action goes the intended way with probability 0.8
;;; and at right angles with probability 0.1 each; bumping stays put.

(defun ch17-move (s direction width height)
  (destructuring-bind (x y) s
    (let ((next (case direction
                  (up (list x (+ y 1))) (down (list x (- y 1)))
                  (left (list (- x 1) y)) (right (list (+ x 1) y)))))
      (if (and (<= 1 (first next) width) (<= 1 (second next) height))
          next
        s))))

(defun ch17-grid-action (s a width height)
  "The (action transitions) model entry of action A in square S."
  (let ((sideways (if (member a '(up down)) '(left right) '(up down)))
        (dist nil))
    (loop for (d p) in (list (list a 0.8d0)
                             (list (first sideways) 0.1d0)
                             (list (second sideways) 0.1d0))
          do (setf dist (ch17-add (ch17-move s d width height) p dist)))
    (list a (mapcar #'(lambda (pair) (list (car pair) (cdr pair))) dist))))

(defun ch17-grid-mdp (width height reward terminals gamma)
  "A WIDTH x HEIGHT grid world with rewards (REWARD s), discounted by GAMMA."
  (let ((model nil) (rewards nil))
    (loop for x from 1 to width
          do (loop for y from 1 to height
                   do (let ((s (list x y)))
                        (push (list s (funcall reward s)) rewards)
                        (unless (member s terminals :test #'equal)
                          (push (cons s (mapcar #'(lambda (a)
                                                    (ch17-grid-action s a width height))
                                                '(up down left right)))
                                model)))))
    (ch17-discounted-mdp (alists->mdp model rewards :terminal-states terminals)
                         gamma)))

(defun ch17-3x3-reward (r)
  #'(lambda (s) (cond ((equal s '(1 3)) r) ((equal s '(3 3)) 10) (t -1))))

(defun ch17-policies-agree-p (mdp)
  "Is the policy of POLICY-ITERATION greedy for the utilities of
  VALUE-ITERATION, up to ties?"
  (let ((U (value-iteration mdp))
        (P (policy-iteration mdp)))
    (every #'(lambda (s)
               (or (ch17-terminal-p s mdp)
                   (approximately-equal
                    (q-value (caar (gethash s P)) s U (mdp-model mdp) nil)
                    (ch17-max-q s U mdp)
                    0.01)))
           (let ((states nil))
             (maphash #'(lambda (s v) (declare (ignore v)) (push s states))
                      (mdp-model mdp))
             states))))

;;; The 101 x 3 world: Up leads along +50, -1, -1, ..., Down along -50, +1,
;;; +1, ...; the last square of each row is terminal.

(defun ch17-row-rewards (first rest)
  (cons first (make-list 100 :initial-element rest)))

(defun ch17-101x3-mdp (gamma)
  (let ((model (list (list 'start (list 'up (list (list '(up 1) 1)))
                           (list 'down (list (list '(down 1) 1))))))
        (rewards (list (list 'start 0))))
    (dolist (row '(up down))
      (loop for r in (ch17-row-rewards (if (eq row 'up) 50 -50) (if (eq row 'up) -1 1))
            for k from 1
            do (push (list (list row k) r) rewards)
               (when (< k 101)
                 (push (list (list row k) (list 'right (list (list (list row (+ k 1)) 1))))
                       model))))
    (ch17-discounted-mdp (alists->mdp model rewards
                                      :terminal-states '((up 101) (down 101)))
                         gamma)))

(defun ch17-discounted-sum (rewards gamma)
  "sum_k gamma^k r_k, for k from 1."
  (loop for r in rewards
        for g = gamma then (* g gamma)
        sum (* g r)))

(defun ch17-bisect (g low high &optional (iterations 60))
  "A root of the continuous function G in [LOW, HIGH], where G changes sign."
  (let ((g-low (funcall g low)))
    (loop repeat iterations
          do (let ((mid (/ (+ low high) 2)))
               (if (eq (plusp (funcall g mid)) (plusp g-low))
                   (setf low mid)
                 (setf high mid))))
    (/ (+ low high) 2)))

(defun ch17-up-minus-down (gamma)
  (- (ch17-discounted-sum (ch17-row-rewards 50 -1) gamma)
     (ch17-discounted-sum (ch17-row-rewards -50 1) gamma)))

(defun ch17-101x3-choice (gamma)
  (let ((mdp (ch17-101x3-mdp gamma)))
    (dmax-choice 'start (value-iteration mdp) (mdp-model mdp) (mdp-rewards mdp))))

;;; Rewards R(s,a,s') turned into rewards R(s): each transition goes
;;; through a state (s a s') of reward R(s,a,s').

(defparameter *ch17-sas-model*
  '((a (x ((b 0.5d0 4) (a 0.5d0 -1))) (y ((w 1d0 3))))
    (b (x ((w 1d0 1))) (y ((a 0.5d0 2) (w 0.5d0 0)))))
  "For each state, for each action, the list of (s' P(s'|s,a) R(s,a,s')).")

(defun ch17-sas-values (&optional (iterations 200))
  "U(s) = max_a sum_s' P(s'|s,a) (R(s,a,s') + U(s')), U(w) = 0, iterated."
  (let ((U '((a . 0d0) (b . 0d0) (w . 0d0))))
    (flet ((q (entry U)
             (loop for (s2 p r) in (second entry)
                   sum (* p (+ r (cdr (assoc s2 U)))))))
      (loop repeat iterations
            do (setf U (cons (cons 'w 0d0)
                             (mapcar #'(lambda (state)
                                         (cons (car state)
                                               (reduce #'max (mapcar #'(lambda (e) (q e U))
                                                                     (cdr state)))))
                                     *ch17-sas-model*))))
      (values U
              (mapcar #'(lambda (state)
                          (cons (car state)
                                (first (the-biggest #'(lambda (e) (q e U))
                                                    (cdr state)))))
                      *ch17-sas-model*)))))

(defun ch17-sas->mdp ()
  (let ((model nil) (rewards (list (list 'a 0) (list 'b 0) (list 'w 0))))
    (dolist (state *ch17-sas-model*)
      (push (cons (car state)
                  (mapcar
                   #'(lambda (entry)
                       (list (first entry)
                             (mapcar
                              #'(lambda (tr)
                                  (destructuring-bind (s2 p r) tr
                                    (let ((middle (list (car state) (first entry) s2)))
                                      (push (list middle r) rewards)
                                      (push (list middle (list 'go (list (list s2 1d0))))
                                            model)
                                      (list middle p))))
                              (second entry))))
                   (cdr state)))
            model))
    (alists->mdp model rewards :terminal-states '(w))))

;;; A 4x3 POMDP whose sensor counts the adjacent walls, right with
;;; probability 0.9

(defun ch17-walls (s)
  (count-if #'(lambda (n)
                (or (not (<= 1 (first n) 4)) (not (<= 1 (second n) 3))
                    (equal n '(2 2))))
            (destructuring-bind (x y) s
              (list (list (+ x 1) y) (list (- x 1) y)
                    (list x (+ y 1)) (list x (- y 1))))))

(defun ch17-4x3-transition (s a s2)
  (if (ch17-terminal-p s *4x3-mdp*)
      (if (equal s s2) 1 0)
    (loop for tr in (transitions a s (mdp-model *4x3-mdp*))
          when (equal (transition-destination tr) s2)
            sum (transition-probability tr))))

(defparameter *ch17-4x3-pomdp*
  (make-pomdp :states *ch17-4x3-states* :actions '(left right up down)
              :percepts '(1 2)
              :transition #'ch17-4x3-transition
              :sensor #'(lambda (e s) (if (= e (ch17-walls s)) 0.9 0.1))
              :reward #'(lambda (s) (gethash s (mdp-rewards *4x3-mdp*)))
              :gamma 1))

(defun ch17-bayes-filter (b action percept)
  "The belief state after ACTION and PERCEPT, by pushing each state's
  probability along its transitions and weighting by the sensor."
  (let ((predicted (mapcar #'(lambda (s) (cons s 0)) *ch17-4x3-states*)))
    (loop for s in *ch17-4x3-states*
          for p in b
          do (if (ch17-terminal-p s *4x3-mdp*)
                 (incf (cdr (assoc s predicted :test #'equal)) p)
               (dolist (tr (transitions action s (mdp-model *4x3-mdp*)))
                 (incf (cdr (assoc (transition-destination tr) predicted :test #'equal))
                       (* p (transition-probability tr))))))
    (normalize-vector
     (mapcar #'(lambda (pair)
                 (* (cdr pair) (if (= percept (ch17-walls (car pair))) 0.9 0.1)))
             predicted))))

;;; Normal-form games

(defun ch17-random-matrix (m n)
  (loop repeat m collect (loop repeat n collect (random 10))))

(defun ch17-guarantees-p (payoff strategy value)
  "Does the row player's mixed STRATEGY get at least VALUE against every
  column?"
  (every #'(lambda (j)
             (>= (loop for p in strategy for row in payoff sum (* p (nth j row)))
                 value))
         (iota (length (first payoff)))))

(defun ch17-antisymmetric-p (payoff)
  (equal payoff (mapcar #'(lambda (row) (mapcar #'- row)) (transpose payoff))))

(defun ch17-no-profitable-deviation-p (payoff1 payoff2 profile)
  (destructuring-bind (i j) profile
    (and (every #'(lambda (k) (<= (payoff-entry payoff1 k j) (payoff-entry payoff1 i j)))
                (iota (length payoff1)))
         (every #'(lambda (k) (<= (payoff-entry payoff2 i k) (payoff-entry payoff2 i j)))
                (iota (length (first payoff1)))))))

(defparameter *ch17-rpsfw*
  (let ((beats '((paper rock) (rock scissors) (scissors paper)
                 (fire rock) (fire paper) (fire scissors)
                 (rock water) (paper water) (scissors water) (water fire)))
        (moves '(rock paper scissors fire water)))
    (mapcar #'(lambda (a)
                (mapcar #'(lambda (b)
                            (cond ((member (list a b) beats :test #'equal) 1)
                                  ((member (list b a) beats :test #'equal) -1)
                                  (t 0)))
                        moves))
            moves))
  "Rock-paper-scissors-fire-water: +1 for a win, -1 for a loss.")

(defparameter *ch17-morra*
  (let ((strategies (loop for show from 1 to 3
                          nconc (loop for guess from 1 to 3 collect (list show guess)))))
    (mapcar #'(lambda (s1)
                (mapcar #'(lambda (s2)
                            (destructuring-bind ((show1 guess1) (show2 guess2)) (list s1 s2)
                              (let ((right1 (= guess1 show2)) (right2 (= guess2 show1)))
                                (cond ((and right1 (not right2)) (+ show1 show2))
                                      ((and right2 (not right1)) (- (+ show1 show2)))
                                      (t 0)))))
                        strategies))
            strategies))
  "Three-finger Morra: each player shows 1 to 3 fingers and guesses the
  other's; who alone guesses right wins the total.")

;;; The game of the line (Figure 5.17) on N squares, as a two-player
;;; sequential decision problem: a state is (a b turn), with A starting on
;;; square 1 and B on square N; a player moves one square left or right,
;;; jumping over the other player if adjacent.  A wins on reaching N, B on
;;; reaching 1.

(defun ch17-line-reward (s n)
  (cond ((= (first s) n) 1) ((= (second s) 1) -1) (t 0)))

(defun ch17-line-moves (s n)
  (destructuring-bind (a b turn) s
    (unless (or (= a n) (= b 1))
      (let ((me (if (eq turn 'a) a b))
            (other (if (eq turn 'a) b a)))
        (loop for d in '(-1 1)
              for to = (let ((to (+ me d))) (if (= to other) (+ to d) to))
              when (<= 1 to n)
                collect (if (eq turn 'a) (list to b 'b) (list a to 'a)))))))

(defun ch17-line-states (n)
  (loop for a from 1 to n
        append (loop for b from 1 to n
                     unless (= a b)
                       append (list (list a b 'a) (list a b 'b)))))

(defun ch17-line-value-iteration (n &optional (max-iterations 1000))
  "Two-player value iteration: A maximises and B minimises over the
  successors; returns the utilities (an EQUAL hash table) at the fixed point,
  and the number of sweeps."
  (let ((states (ch17-line-states n))
        (U (make-hash-table :test #'equal)))
    (dolist (s states) (setf (gethash s U) (ch17-line-reward s n)))
    (loop for sweep from 1 to max-iterations
          do (let ((U1 (make-hash-table :test #'equal)) (delta 0))
               (dolist (s states)
                 (let ((next (mapcar #'(lambda (s2) (gethash s2 U))
                                     (ch17-line-moves s n))))
                   (setf (gethash s U1)
                         (cond ((null next) (ch17-line-reward s n))
                               ((eq (third s) 'a) (reduce #'max next))
                               (t (reduce #'min next))))
                   (setf delta (max delta (abs (- (gethash s U1) (gethash s U)))))))
               (setf U U1)
               (when (zerop delta) (return (values U sweep))))
          finally (return (values U nil)))))

;;;; Helpers for the values of the community answers

(defun ch17-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

(defun ch17-dist-matches-p (dist expected tolerance)
  "Does the alist DIST hold the states of EXPECTED, with their values?"
  (and (= (length dist) (length expected))
       (every #'(lambda (pair)
		  (approximately-equal (or (cdr (assoc (car pair) dist :test #'equal)) -1)
				       (cdr pair) tolerance))
	      expected)))

(defparameter *ch17-pi-model*
  '((1 (a ((2 . 4/5) (1 . 1/5))) (b ((3 . 1/10) (1 . 9/10))))
    (2 (a ((1 . 4/5) (2 . 1/5))) (b ((3 . 1/10) (2 . 9/10)))))
  "The two states of exercise 17.12 (state 3 is terminal, of reward 0).")

(defun ch17-exact-policy-iteration (gamma policy)
  "The steps (policy (U1 U2)) of policy iteration with exact evaluation,
  from POLICY (actions of states 1 and 2), U = R + gamma P U, R = (-1, -2)."
  (let ((steps nil))
    (loop
     (let* ((rows (loop for s in '(1 2)
			for a in policy
			collect (let ((entry (cdr (assoc a (rest (assoc s *ch17-pi-model*))))))
				  (loop for s2 in '(1 2)
					collect (- (if (= s s2) 1 0)
						   (* gamma (or (cdr (assoc s2 (first entry))) 0)))))))
	    (a11 (first (first rows))) (a12 (second (first rows)))
	    (a21 (first (second rows))) (a22 (second (second rows)))
	    (det (- (* a11 a22) (* a12 a21)))
	    (u1 (/ (- (* -1 a22) (* -2 a12)) det))
	    (u2 (/ (- (* a11 -2) (* a21 -1)) det))
	    (u (list (cons 1 u1) (cons 2 u2) (cons 3 0))))
       (push (list policy (list u1 u2)) steps)
       (let ((new (loop for s in '(1 2)
			collect (first (the-biggest
					#'(lambda (entry)
					    (loop for (s2 . p) in (second entry)
						  sum (* p (cdr (assoc s2 u)))))
					(rest (assoc s *ch17-pi-model*)))))))
	 (when (equal new policy) (return (nreverse steps)))
	 (setf policy new))))))

;;; The actions of greatest expected utility, up to TOLERANCE: the optimal
;;; actions, several where there are ties

(defun ch17-optimal-actions (s U mdp &optional (tolerance 1d-4))
  (let* ((M (mdp-model mdp))
	 (qs (mapcar #'(lambda (a) (cons a (q-value a s U M nil))) (actions s M)))
	 (best (reduce #'max qs :key #'cdr)))
    (mapcar #'car (remove-if #'(lambda (aq) (> (- best (cdr aq)) tolerance)) qs))))

(deftest exercises-ch17
  "Test the exercises of chapter 17"

  ;; 17-Making-Complex-Decision/ex_1
  "ch17-ex01: Up, Up, Right, Right, Right from (1,1): prediction and simulation"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
          (ch17-matches-simulation-p '(up up right right right) 4000 0.03))
   t)

  "As in the community answer (the book's coordinates, as here)"
  ((ch17-dist-matches-p (ch17-propagate (list (cons '(1 1) 1)) '(up up right right right) *4x3-mdp*)
			'(((1 1) . 0.02462) ((1 2) . 0.18054) ((1 3) . 0.02524) ((2 1) . 0.02824)
			  ((2 3) . 0.06224) ((3 1) . 0.02627) ((3 2) . 0.04443) ((3 3) . 0.17994)
			  ((4 1) . 0.08672) ((4 2) . 0.01400) ((4 3) . 0.32776))
			1e-5)
   t)

  ;; 17-Making-Complex-Decision/ex_2
  "ch17-ex02: Right, Right, Right, Up, Up from (1,1): prediction and simulation"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 43))
          (ch17-matches-simulation-p '(right right right up up) 4000 0.03))
   t)

  "As in the community answer (in the answer's coordinates, the book's"
  "minus one)"
  ((ch17-dist-matches-p (ch17-propagate (list (cons '(1 1) 1)) '(right right right up up) *4x3-mdp*)
			'(((1 1) . 0.00854) ((1 2) . 0.01076) ((1 3) . 0.0826) ((2 1) . 0.06883)
			  ((2 3) . 0.0181) ((3 1) . 0.01547) ((3 2) . 0.0672) ((3 3) . 0.2113)
			  ((4 1) . 0.01344) ((4 2) . 0.49856) ((4 3) . 0.0052))
			1e-5)
   t)

  ;; 17-Making-Complex-Decision/ex_3
  "ch17-ex03: with R(s) > 0 the optimal policy has an invariant occupancy"
  ((setq ch17-positive (ch17-discounted-mdp *4x3-mdp* 0.9d0 (ch17-living-reward 1d0))))
  ((setq ch17-positive-policy
         (ch17-greedy-policy (value-iteration ch17-positive) ch17-positive
                             (ch17-nonterminal-states *4x3-mdp*))))
  "The policy never enters a terminal state:"
  ((setq ch17-occupancy-matrix
         (ch17-policy-matrix ch17-positive-policy *4x3-mdp*
                             (ch17-nonterminal-states *4x3-mdp*))))
  ((every #'(lambda (row) (approximately-equal (reduce #'+ row) 1 1e-5))
          ch17-occupancy-matrix)
   t)
  ((ch17-stationary ch17-occupancy-matrix)
   (and (approximately-equal (reduce #'+ *) 1 1e-5)
        (every #'(lambda (x) (>= x 0)) *)
        (approximately-equal (ch17-row-times-matrix * ch17-occupancy-matrix) * 1e-4)))
  "As in the community answer, with R(s) = 0.5 and gamma = 0.9: the policy"
  "of the answer is optimal (each of its actions is among the optimal ones),"
  "and it spends 1/5 of the time in each of five squares"
  ((let* ((mdp (ch17-discounted-mdp *4x3-mdp* 0.9d0 (ch17-living-reward 0.5d0)))
	  (U (value-iteration mdp))
	  (policy '(((1 1) . right) ((2 1) . left) ((3 1) . left) ((4 1) . down) ((1 2) . right)
		    ((3 2) . left) ((1 3) . right) ((2 3) . left) ((3 3) . left)))
	  (states (ch17-nonterminal-states *4x3-mdp*))
	  (matrix (ch17-policy-matrix policy *4x3-mdp* states))
	  (occupancy (mapcar #'(lambda (s) (if (equal s '(1 1)) 1d0 0d0)) states)))
     (loop repeat 5000
	   do (setf occupancy (mapcar #'(lambda (x y) (/ (+ x y) 2)) occupancy
				      (ch17-row-times-matrix occupancy matrix)))
	      ;; renormalise: the rows sum to 1 only up to single-float error
	      (let ((total (reduce #'+ occupancy)))
		(setf occupancy (mapcar #'(lambda (x) (/ x total)) occupancy))))
     (list (every #'(lambda (entry) (member (cdr entry) (ch17-optimal-actions (car entry) U mdp)))
		  policy)
	   (every #'(lambda (s x)
		      (approximately-equal x (if (member s '((1 1) (2 1) (1 2) (1 3) (2 3)) :test #'equal) 0.2 0)
					   1e-4))
		  states occupancy)))
   '(t t))

  ;; 17-Making-Complex-Decision/ex_6
  "ch17-ex06: rewards R(s,a,s') turned into R(s) keep the optimal policy"
  ((let* ((mdp (ch17-sas->mdp))
          (U (value-iteration mdp)))
     (multiple-value-bind (values policy) (ch17-sas-values)
       (and (every #'(lambda (s) (approximately-equal (gethash s U)
                                                      (cdr (assoc s values)) 1e-5))
                   '(a b))
            (every #'(lambda (s) (eq (dmax-choice s U (mdp-model mdp) (mdp-rewards mdp))
                                     (cdr (assoc s policy))))
                   '(a b)))))
   t)

  ;; 17-Making-Complex-Decision/ex_7
  "ch17-ex07: the optimal policy changes only at thresholds of R(s)"
  ((setq ch17-policy-of
         #'(lambda (r)
             (let ((mdp (ch17-with-rewards *4x3-mdp* (ch17-living-reward r))))
               (mapcar #'cdr (ch17-greedy-policy (value-iteration mdp) mdp
                                                 (ch17-nonterminal-states *4x3-mdp*)))))))
  ((setq ch17-thresholds
         (let ((grid (loop for k from 0 to 24 collect (+ -2d0 (* k 0.08d0)))))
           (loop for (low high) on grid
                 while high
                 unless (equal (funcall ch17-policy-of low) (funcall ch17-policy-of high))
                   collect (let ((left (funcall ch17-policy-of low)))
                             (loop repeat 15
                                   do (let ((mid (/ (+ low high) 2)))
                                        (if (equal (funcall ch17-policy-of mid) left)
                                            (setf low mid)
                                          (setf high mid))))
                             (list (/ (+ low high) 2) low high))))))
  ((length ch17-thresholds) (>= * 3))
  ((every #'(lambda (threshold)
              (destructuring-bind (r low high) threshold
                (declare (ignore low high))
                (let ((below (funcall ch17-policy-of (- r 1d-3)))
                      (above (funcall ch17-policy-of (+ r 1d-3))))
                  (and (not (equal below above))
                       (equal below (funcall ch17-policy-of (- r 0.02d0)))
                       (equal above (funcall ch17-policy-of (+ r 0.02d0)))))))
          ch17-thresholds)
   t)

  "As in the community answer, with gamma = 1: the policy in (1,1), (2,1),"
  "(3,1), (4,1) and (3,2) inside each range of R is optimal, and so are Up"
  "in (1,2) and Right in (1,3), (2,3), (3,3); with R = -0.06 Up and Left in"
  "(3,1) are worth 0.568 and 0.509"
  ((loop for (r . row) in '((-1.8d0 right right right up right) (-1.6d0 right right right up up)
			    (-1.1d0 right right up up up) (-0.6d0 up right up up up)
			    (-0.27d0 up right up left up) (-0.065d0 up left up left up)
			    (-0.036d0 up left left left up) (-0.025d0 up left left left left)
			    (-0.012d0 up left left down left))
	 always (let* ((mdp (ch17-with-rewards *4x3-mdp* (ch17-living-reward r)))
		       (U (value-iteration mdp)))
		  (every #'(lambda (s a) (member a (ch17-optimal-actions s U mdp)))
			 '((1 1) (2 1) (3 1) (4 1) (3 2) (1 2) (1 3) (2 3) (3 3))
			 (append row '(up right right right)))))
   t)
  ((let* ((mdp (ch17-with-rewards *4x3-mdp* (ch17-living-reward -0.06d0)))
	  (U (value-iteration mdp)))
     (mapcar #'(lambda (a) (q-value a '(3 1) U (mdp-model mdp) nil)) '(up left)))
   (approximately-equal * '(0.568 0.509) 6e-4))

  ;; 17-Making-Complex-Decision/ex_10
  "ch17-ex10: value and policy iteration agree on the 3x3 world"
  ((every #'(lambda (r)
              (ch17-policies-agree-p
               (ch17-grid-mdp 3 3 (ch17-3x3-reward r) '((3 3)) 0.99d0)))
          '(-100 -3 0 3))
   t)
  "As in the community answer: the utilities, top row first, for r = -100,"
  "-3, 0 and 3"
  ((mapcar #'(lambda (r)
	       (let ((U (value-iteration (ch17-grid-mdp 3 3 (ch17-3x3-reward r) '((3 3)) 0.99d0))))
		 (mapcar #'(lambda (s) (gethash s U))
			 '((1 3) (2 3) (3 3) (1 2) (2 2) (3 2) (1 1) (2 1) (3 1)))))
	   '(-100 -3 0 3))
   (approximately-equal * '((-103.16 8.46 10 3.51 7.11 8.46 4.37 5.79 6.97)
			    (4.72 8.46 10 5.56 7.11 8.46 4.59 5.79 6.97)
			    (8.21 8.48 10 6.90 7.23 8.48 5.61 5.98 7.00)
			    (251.36 246.45 10 246.45 242.14 230.64 241.67 237.93 233.38))
			0.0051))

  ;; 17-Making-Complex-Decision/ex_11
  "ch17-ex11: the 101x3 world: utilities of Up and Down and the switching gamma"
  ((every #'(lambda (gamma)
              (let* ((mdp (ch17-101x3-mdp gamma))
                     (U (value-iteration mdp)))
                (and (approximately-equal
                      (q-value 'up 'start U (mdp-model mdp) nil)
                      (ch17-discounted-sum (ch17-row-rewards 50 -1) gamma) 1e-6)
                     (approximately-equal
                      (q-value 'down 'start U (mdp-model mdp) nil)
                      (ch17-discounted-sum (ch17-row-rewards -50 1) gamma) 1e-6))))
          '(0.5d0 0.9d0 0.99d0))
   t)
  ((setq ch17-switch (ch17-bisect #'ch17-up-minus-down 0.01d0 0.9999d0)))
  ((list (ch17-101x3-choice (- ch17-switch 0.01d0))
         (ch17-101x3-choice (+ ch17-switch 0.01d0)))
   '(up down))
  "As in the community answer: the switching gamma 0.98440, and gamma"
  "U(Up) = -gamma U(Down) for gamma = 0.9, 0.98, 0.99"
  ((ch17-round ch17-switch 5) 9844/10000)
  ((mapcar #'(lambda (gamma) (list (ch17-discounted-sum (ch17-row-rewards 50 -1) gamma)
				   (ch17-discounted-sum (ch17-row-rewards -50 1) gamma)))
	   '(0.9d0 0.98d0 0.99d0))
   (approximately-equal * '((36.900 -36.900) (7.348 -7.348) (-12.635 12.635)) 1e-3))

  ;; 17-Making-Complex-Decision/ex_12
  "ch17-ex12: policy iteration from b in both states agrees with value iteration"
  ((setq ch17-three-states
         (alists->mdp '((1 (a ((2 0.8d0) (1 0.2d0))) (b ((3 0.1d0) (1 0.9d0))))
                        (2 (a ((1 0.8d0) (2 0.2d0))) (b ((3 0.1d0) (2 0.9d0)))))
                      '((1 -1) (2 -2) (3 0))
                      :terminal-states '(3))))
  ((setq ch17-three-U (value-iteration ch17-three-states)))
  "Policy iteration starts from the values of the policy b, b:"
  "As in the community answer: the steps of exact policy iteration, from"
  "(b, b) with gamma = 1 and from (a, a) with gamma = 0.9"
  ((mapcar #'(lambda (step) (list (first step) (mapcar #'(lambda (u) (ch17-round u 2)) (second step))))
	   (ch17-exact-policy-iteration 1 '(b b)))
   '(((b b) (-10 -20)) ((b a) (-10 -25/2))))
  ((mapcar #'(lambda (step) (list (first step) (mapcar #'(lambda (u) (ch17-round u 2)) (second step))))
	   (ch17-exact-policy-iteration 9/10 '(a a)))
   '(((a a) (-1468/100 -1532/100)) ((b b) (-526/100 -1053/100)) ((b a) (-526/100 -706/100))))
  ((let* ((M (mdp-model ch17-three-states))
          (R (mdp-rewards ch17-three-states))
          (b-policy (make-hash-table :test #'equal)))
     (setf (gethash 1 b-policy) '((b 1.0)) (gethash 2 b-policy) '((b 1.0)))
     (let* ((P (policy-iteration ch17-three-states
                                 (value-determination b-policy
                                                      (copy-hash-table R #'identity)
                                                      M R)))
            (U (value-determination P (copy-hash-table R #'identity) M R)))
       (and (every #'(lambda (s) (eq (caar (gethash s P))
                                     (dmax-choice s ch17-three-U M R)))
                   '(1 2))
            (every #'(lambda (s) (approximately-equal (gethash s U)
                                                      (gethash s ch17-three-U) 1e-4))
                   '(1 2)))))
   t)

  ;; 17-Making-Complex-Decision/ex_13
  "ch17-ex13: simulated returns of the policy-iteration policy match its utilities"
  ((setq ch17-policy (policy-iteration *4x3-mdp* (value-iteration *4x3-mdp*))))
  ((setq ch17-utilities (value-determination ch17-policy
                                             (copy-hash-table (mdp-rewards *4x3-mdp*)
                                                              #'identity)
                                             (mdp-model *4x3-mdp*)
                                             (mdp-rewards *4x3-mdp*))))
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
          (every #'(lambda (s)
                     (let* ((n 1000)
                            (mdp (make-mdp :initial-state s
                                           :model (mdp-model *4x3-mdp*)
                                           :rewards (mdp-rewards *4x3-mdp*)
                                           :terminal-states (mdp-terminal-states *4x3-mdp*)))
                            (agent (make-mdp-agent
                                    :mdp mdp
                                    :program #'(lambda (percept)
                                                 (policy-choice (mdp-percept-state percept)
                                                                ch17-policy))))
                            (env (make-mdp-environment :mdp mdp :agents (list agent)
                                                       :epochs-left n
                                                       :max-steps 1000000
                                                       :stream nil)))
                       (run-environment env)
                       (and (= (mdp-environment-epochs-left env) 0)
                            (approximately-equal (/ (mdp-agent-total-reward agent) n)
                                                 (gethash s ch17-utilities)
                                                 0.12))))
                 (ch17-nonterminal-states *4x3-mdp*)))
   t)

  "As in the community answer: the utilities of the book"
  ((let ((U (value-iteration *4x3-mdp*)))
     (every #'(lambda (pair) (approximately-equal (gethash (car pair) U) (cdr pair) 1e-3))
	    '(((1 1) . 0.705) ((1 2) . 0.762) ((1 3) . 0.812) ((2 1) . 0.655) ((2 3) . 0.868)
	      ((3 1) . 0.611) ((3 2) . 0.660) ((3 3) . 0.918) ((4 1) . 0.388))))
   t)

  ;; 17-Making-Complex-Decision/ex_15
  "ch17-ex15: the belief after Left and one wall, twice, in the 4x3 POMDP"
  ((setq ch17-b0 (mapcar #'(lambda (s) (if (ch17-terminal-p s *4x3-mdp*) 0 1/9))
                         *ch17-4x3-states*)))
  ((setq ch17-b1 (pomdp-update-belief *ch17-4x3-pomdp* ch17-b0 'left 1))
   (and (approximately-equal (reduce #'+ *) 1 1e-5)
        (approximately-equal * (ch17-bayes-filter ch17-b0 'left 1) 1e-5)))
  ((pomdp-update-belief *ch17-4x3-pomdp* ch17-b1 'left 1)
   (and (approximately-equal (reduce #'+ *) 1 1e-5)
        (approximately-equal * (ch17-bayes-filter ch17-b1 'left 1) 1e-5)))
  "As in the community answer: the two beliefs, as exact fractions"
  ((list (mapcar #'cons *ch17-4x3-states* ch17-b1)
	 (mapcar #'cons *ch17-4x3-states* (pomdp-update-belief *ch17-4x3-pomdp* ch17-b1 'left 1)))
   (and (ch17-dist-matches-p (first *)
			     (mapcar #'cons '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1) (4 2) (4 3))
				     (list 9/137 5/137 9/137 5/137 5/137 45/137 45/137 9/137 1/274 9/274 0))
			     1e-5)
	(ch17-dist-matches-p (second *)
			     (mapcar #'cons '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1) (4 2) (4 3))
				     (list 9/445 29/3115 9/445 37/623 41/3115 423/3115 1863/3115 243/3115
					   1/12460 117/1780 0))
			     1e-5)))

  ;; 17-Making-Complex-Decision/ex_17
  "ch17-ex17: the two-state POMDP with a sensor blind in state 1"
  ((setq ch17-blind-pomdp
         (make-pomdp :states '(0 1) :actions '(stay go) :percepts '(0 1)
                     :transition #'(lambda (s a s2)
                                     (if (eq (= s s2) (eq a 'stay)) 0.9 0.1))
                     :sensor #'(lambda (e s) (if (= s 0) (if (= e 0) 0.9 0.1) 0.5))
                     :reward #'(lambda (s) s)
                     :gamma 0.9)))
  ((setq ch17-blind-U (pomdp-value-iteration ch17-blind-pomdp 0.1)))
  ((let ((values (mapcar #'(lambda (b) (utility-of-belief ch17-blind-U b))
                         (belief-grid 2 20))))
     (loop for (a b c) on values
           while c
           always (<= b (+ (/ (+ a c) 2) 1e-6))))
   t)
  ((let ((one-step (pomdp-plans-backup ch17-blind-pomdp (list (cons '(0 1) nil)))))
     (every #'(lambda (b)
                (every #'(lambda (plan)
                           (>= (+ (utility-of-belief ch17-blind-U b) 1e-6)
                               (plan-utility (car plan) b)))
                       one-step))
            (belief-grid 2 20)))
   t)
  "As in the community answer, with exact pruning and epsilon = 1:"
  "U(1) - U(0) = 1, Go below b = 0.5 and Stay above (b the probability of"
  "state 1), and the utilities approach U(0) = 6.5897 and U(0.5) = 6.4826"
  "within epsilon"
  ((let ((U (pomdp-value-iteration ch17-blind-pomdp 1 :exact t)))
     (flet ((best (b) (first (cdr (the-biggest #'(lambda (plan) (plan-utility (car plan) b)) U)))))
       (list (- (utility-of-belief U '(0 1)) (utility-of-belief U '(1 0)))
	     (loop for i from 0 below 50 always (eq (best (list (- 1 (/ i 100)) (/ i 100))) 'go))
	     (loop for i from 51 to 100 always (eq (best (list (- 1 (/ i 100)) (/ i 100))) 'stay))
	     (- 6.5897 (utility-of-belief U '(1 0)))
	     (- 6.4826 (utility-of-belief U '(1/2 1/2))))))
   (and (approximately-equal (first *) 1 1e-6) (second *) (third *)
	(< 0 (fourth *) 1) (< 0 (fifth *) 1)))

  ;; 17-Making-Complex-Decision/ex_18
  "ch17-ex18: dominant strategy equilibria are Nash equilibria, not conversely"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
          (let ((found 0))
            (list (loop repeat 300
                        always (let* ((m (+ 2 (random 2))) (n (+ 2 (random 2)))
                                      (p1 (ch17-random-matrix m n))
                                      (p2 (ch17-random-matrix m n))
                                      (i (dominant-strategy p1))
                                      (j (dominant-strategy (transpose p2))))
                                 (or (not (and i j))
                                     (progn (incf found)
                                            (member (list i j) (pure-nash-equilibria p1 p2)
                                                    :test #'equal)))))
                  found)))
   (and (first *) (> (second *) 0)))
  ((let ((coordination '((2 0) (0 1))))
     (list (pure-nash-equilibria coordination coordination)
           (dominant-strategy coordination)
           (dominant-strategy (transpose coordination))))
   (and (first *) (null (second *)) (null (third *))))

  "As in the community answer: in the prisoner's dilemma testify is"
  "dominant for both players, and (testify, testify) is the only Nash"
  "equilibrium"
  ((let ((ali '((-5 0) (-10 -1))) (bo '((-5 -10) (0 -1))))
     (list (dominant-strategy ali) (dominant-strategy (transpose bo)) (pure-nash-equilibria ali bo)))
   '(0 0 ((0 0))))

  ;; 17-Making-Complex-Decision/ex_19
  "ch17-ex19: rock-paper-scissors-fire-water has value 0"
  ((ch17-antisymmetric-p *ch17-rpsfw*) t)
  ((multiple-value-list (solve-zero-sum-game *ch17-rpsfw*))
   (destructuring-bind (value row column) *
     (and (= value 0)
          (= (reduce #'+ row) 1)
          (every #'(lambda (p) (>= p 0)) row)
          (ch17-guarantees-p *ch17-rpsfw* row value)
          (ch17-guarantees-p (mapcar #'(lambda (r) (mapcar #'- r))
                                     (transpose *ch17-rpsfw*))
                             column (- value)))))

  "As in the community answer: 1/9 for rock, paper and scissors, 1/3 for"
  "fire and water"
  ((nth-value 1 (solve-zero-sum-game *ch17-rpsfw*)) '(1/9 1/9 1/9 1/3 1/3))

  ;; 17-Making-Complex-Decision/ex_20
  "ch17-ex20: three-finger Morra has value 0"
  ((ch17-antisymmetric-p *ch17-morra*) t)
  ((multiple-value-list (solve-zero-sum-game *ch17-morra*))
   (destructuring-bind (value row column) *
     (and (= value 0)
          (= (reduce #'+ row) 1)
          (ch17-guarantees-p *ch17-morra* row value)
          (ch17-guarantees-p (mapcar #'(lambda (r) (mapcar #'- r))
                                     (transpose *ch17-morra*))
                             column (- value)))))

  "The game of the community answer, E winning the total when it is even"
  "and O when it is odd: value 0, both players play [1/4: one; 1/2: two;"
  "1/4: three]"
  ((let ((payoff (loop for e from 1 to 3
		       collect (loop for o from 1 to 3
				     collect (if (evenp (+ e o)) (+ e o) (- (+ e o)))))))
     (cons payoff (multiple-value-list (solve-zero-sum-game payoff))))
   '(((2 -3 4) (-3 4 -5) (4 -5 6)) 0 (1/4 1/2 1/4) (1/4 1/2 1/4)))

  ;; 17-Making-Complex-Decision/ex_22
  "ch17-ex22: the politicians and the Fed: Nash equilibrium and iterated dominance"
  ((setq ch17-politicians '((1 4 6) (2 5 9) (3 7 8))
         ch17-fed '((7 9 6) (8 5 4) (3 2 1))))
  ((setq ch17-equilibria (pure-nash-equilibria ch17-politicians ch17-fed))
   (and * (every #'(lambda (profile)
                     (ch17-no-profitable-deviation-p ch17-politicians ch17-fed profile))
                 *)))
  ((iterated-dominance ch17-politicians ch17-fed)
   (equal * (list (mapcar #'first ch17-equilibria)
                  (mapcar #'second ch17-equilibria))))

  "As in the community answer: (3, 3) is not Pareto optimal, the outcomes"
  "better for both (Fed, politicians) are these; the Nash equilibrium and"
  "the iterated dominance"
  ((let ((fed '((7 9 6) (8 5 4) (3 2 1))) (pol '((1 4 6) (2 5 9) (3 7 8))))
     (list (pure-nash-equilibria pol fed) (iterated-dominance pol fed)
	   (loop for i below 3
		 nconc (loop for j below 3
			     when (and (> (payoff-entry fed i j) 3) (> (payoff-entry pol i j) 3))
			       collect (list (payoff-entry fed i j) (payoff-entry pol i j))))))
   (and (equal (first *) '((2 0))) (equal (second *) '((2) (0)))
	(null (set-exclusive-or (third *) '((9 4) (5 5) (6 6) (4 9)) :test #'equal))))

  ;; 17-Making-Complex-Decision/ex_9
  "ch17-ex09: two-player value iteration on the line game: the minimax result"
  ((loop for n from 3 to 6
         collect (multiple-value-bind (U sweeps) (ch17-line-value-iteration n)
                   (let* ((start (list 1 n 'a))
                          (best (the-biggest #'(lambda (s2) (gethash s2 U))
                                             (ch17-line-moves start n))))
                     (list n sweeps (gethash start U) (gethash best U)))))
   (every #'(lambda (row)
              (destructuring-bind (n sweeps value best-value) row
                (and sweeps                     ; a fixed point is reached
                     (= value (if (evenp n) 1 -1))
                     ;; the greedy move at the start keeps that value
                     (= best-value value))))
          *))
  "As in the community answer: the final U_A / U_B of the nonterminal"
  "states (a b) for n = 4"
  ((let ((U (ch17-line-value-iteration 4)))
     (mapcar #'(lambda (ab) (list (gethash (append ab '(a)) U) (gethash (append ab '(b)) U)))
	     '((1 4) (2 4) (3 4) (1 3) (2 3) (1 2) (3 2))))
   '((1 -1) (1 1) (1 1) (-1 -1) (1 -1) (-1 -1) (1 -1)))

  ;; 17-Making-Complex-Decision/ex_4
  "ch17-ex4: as in the community answer, with the utility of the best"
  "state of a sequence the agent is indifferent between the two sequences,"
  "whose tails differ, and on states augmented with the maximum so far the"
  "additive rewards m' - m add up to that maximum"
  ((let ((r '((a . 5) (b . 1) (c . 3))))
     (flet ((u-max (seq) (reduce #'max (mapcar #'(lambda (s) (cdr (assoc s r))) seq)))
	    (telescoped (seq)
	      (let* ((m (cdr (assoc (first seq) r))) (total m))
		(dolist (s (rest seq) total)
		  (let ((m2 (max m (cdr (assoc s r)))))
		    (incf total (- m2 m))
		    (setf m m2))))))
       (let ((first-seq (cons 'a (make-list 10 :initial-element 'b)))
	     (second-seq (cons 'a (make-list 10 :initial-element 'c))))
	 (list (u-max first-seq) (u-max second-seq) (u-max (rest first-seq)) (u-max (rest second-seq))
	       (every #'(lambda (seq) (= (telescoped seq) (u-max seq)))
		      (list first-seq second-seq '(b c a b) '(c b b)))))))
   '(5 5 1 3 t))

  ;; 17-Making-Complex-Decision/ex_8
  "ch17-ex8: as in the community answer, |max f - max g| <= max |f - g|,"
  "so the Bellman update does not increase the max-norm distance (here the"
  "discount is a move, with probability 1 - gamma, to a terminal state, so"
  "the factor gamma of the answer shows as the weight of that move)"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1708))
	  (loop repeat 100
		always (let ((f (loop repeat 4 collect (- (random 10d0) 5)))
			     (g (loop repeat 4 collect (- (random 10d0) 5))))
			 (<= (abs (- (reduce #'max f) (reduce #'max g)))
			     (+ (reduce #'max (mapcar #'(lambda (x y) (abs (- x y))) f g)) 1d-12)))))
   t)
  ((let* ((mdp (ch17-discounted-mdp *4x3-mdp* 0.9d0))
	  (states (let ((l nil)) (maphash #'(lambda (s v) (declare (ignore v)) (push s l))
					  (mdp-rewards mdp))
		       l)))
     (flet ((bellman (U)
	      (let ((new (make-hash-table :test #'equal)))
		(dolist (s states new)
		  (setf (gethash s new)
			(+ (gethash s (mdp-rewards mdp))
			   (if (actions s (mdp-model mdp))
			       (reduce #'max (mapcar #'(lambda (a) (q-value a s U (mdp-model mdp) nil))
						     (actions s (mdp-model mdp))))
			     0)))))))
       (loop repeat 50
	     always (let ((U (make-hash-table :test #'equal)) (V (make-hash-table :test #'equal)))
		      (dolist (s states)
			(setf (gethash s U) (- (random 6d0) 3) (gethash s V) (- (random 6d0) 3)))
		      (let ((bu (bellman U)) (bv (bellman V)))
			(<= (loop for s in states maximize (abs (- (gethash s bu) (gethash s bv))))
			    (+ (loop for s in states maximize (abs (- (gethash s U) (gethash s V)))) 1d-9)))))))
   t)

  ;; 17-Making-Complex-Decision/ex_21
  "ch17-ex21: as in the community answer, refusing is worth -1/(1 - X) and"
  "testifying -5X/(1 - X): equal at X = 0.2, and -1.053 and -0.263 at X ="
  "0.05"
  ((flet ((refuse (x) (/ -1 (- 1 x))) (testify (x) (/ (* -5 x) (- 1 x))))
     (list (refuse 1/5) (testify 1/5) (ch17-round (refuse 1/20) 3) (ch17-round (testify 1/20) 3)
	   (ch17-bisect #'(lambda (x) (- (refuse x) (testify x))) 0.01d0 0.9d0)))
   (and (equal (subseq * 0 4) '(-5/4 -5/4 -1053/1000 -263/1000))
	(approximately-equal (fifth *) 0.2d0 1d-9)))

  ;; 17-Making-Complex-Decision/ex_25
  "ch17-ex25: as in the community answer, the expected points of the home"
  "and the visiting team, their sum 2.198, and the region of the pact"
  ((loop for p in '(0 1/10 1/5 3/10 39/100 1/2 7/10 78/100)
	 always (loop for q in '(0 1/5 9/20 7/10 9/10)
		      always (let ((home (+ (* 2 p) (* 22/100 (+ (* 2 q) (- 9/10 q) 1/10))))
				   (visitor (+ (* 2 (- 78/100 p)) (* 22/100 (+ (* 2 (- 9/10 q)) q 1/10)))))
			       (and (= home (+ (* 2 p) (* 22/100 (+ 1 q))))
				    (= visitor (+ 156/100 (* -2 p) (* 22/100 (- 19/10 q))))
				    (= (+ home visitor) 2198/1000)
				    (eq (and (> (+ 1 q) home) (> (- 19/10 q) visitor))
					(< (+ 39/1000 (* 39/100 q)) p (+ 39/100 (* 39/100 q))))))))
   t)
  ((list (ch17-round (+ 39/1000 (* 39/100 9/20)) 2) (ch17-round (* 39/100 145/100) 2))
   '(21/100 57/100))
  )

