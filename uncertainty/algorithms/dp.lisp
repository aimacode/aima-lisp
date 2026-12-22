;;;; Basic dynamic programming routines for MDPs (Markov decision processes)

;;; Value iteration, value determination, and policy iteration. 
;;; MDP agents pass in an mdp and expect a policy in return.

(defun value-iteration-policy (mdp)
  (optimal-policy (value-iteration mdp) (mdp-model mdp) (mdp-rewards mdp)))

;;; The discount factor gamma [Section 17.1.2] of the functions below is 1
;;; by default, which keeps the additive rewards of the 4x3 world of
;;; Fig. 17.3; an undiscounted MDP needs terminal states that every policy
;;; reaches (proper policies), or the utilities grow without bound.

(defun check-discount (gamma)
  "Signal an error unless the discount factor GAMMA is in [0, 1]."
  (unless (and (realp gamma) (<= 0 gamma 1))
    (error "The discount factor ~A is not in [0, 1]." gamma))
  gamma)

;;; Given an environment model M, value iteration
;;; determine the values of states U.
;;; Basic equation is U(i) <- r(i) + gamma max_a sum_j  M(a,i,j)U(j)
;;; where U(j) MUST be the old value not the new.

(defun value-iteration (mdp &optional (Uold (copy-hash-table
					     (mdp-rewards mdp) #'identity))
			    &key (epsilon 0.000001) (gamma 1)
			    &aux (Unew (copy-hash-table Uold #'identity))
			         (max-delta infinity) 
				 (M (mdp-model mdp))
				 (R (mdp-rewards mdp)))
  (check-discount gamma)
  (do ()
      ((< max-delta epsilon) Unew)
    (setq max-delta 0)
    (rotatef Uold Unew) ;;; switch contents; then we will overwrite Unew
    (maphash 
     #'(lambda (s u) 
	 (unless (sink? s M)
	   (setf (gethash s Unew)
		 (+ (gethash s R)
		    (* gamma
		       (if (gethash s M)
			   (apply #'max
				  (mapcar
				   #'(lambda (a) (q-value a s Uold M R))
				   (actions s M)))
			 0)))))
	 (setq max-delta (max max-delta (abs (- (gethash s Unew) u)))))
     Uold)))

;;; The steps of value iteration [Fig. 17.6] with the Bellman update of the
;;; 4th edition, which puts the reward on the transitions:
;;; V_i+1(s) = max_a sum_s' P(s' | s, a) [R(s, a, s') + gamma V_i(s')].

(defun value-iteration-sequence (mdp k &key reward U0 (gamma 1)
				     &aux (M (mdp-model mdp))
					  (R (mdp-rewards mdp)))
  "The list (V_0 ... V_k) of the first K steps of value iteration, each a
  hash table from states to utilities.  REWARD is the function
  R(s, a, s'); by default it is the reward R(s) of the state that is left,
  and then the update is the one of VALUE-ITERATION, so that V_k tends to
  its result.  A terminal state, where no action has an outcome, has value
  R(s) with the default reward and 0 with a given one (the reward of
  reaching it being on the transitions into it).  V_0 is U0, or 0 in every
  state."
  (check-discount gamma)
  (let ((V (list (if U0
		     (copy-hash-table U0 #'identity)
		   (let ((zero (make-hash-table :test #'equal)))
		     (maphash #'(lambda (s reward-s) (declare (ignore reward-s))
				  (setf (gethash s zero) 0))
			      R)
		     zero)))))
    (dotimes (i k (reverse V))
      (let ((U (first V))
	    (U1 (make-hash-table :test #'equal)))
	(maphash
	 #'(lambda (s old) (declare (ignore old))
	     (let ((actions (remove-if-not #'(lambda (a) (transitions a s M))
					   (actions s M))))
	       (setf (gethash s U1)
		     (cond ((null actions) (if reward 0 (gethash s R)))
			   ((null reward)
			    (+ (gethash s R)
			       (* gamma (loop for a in actions
					      maximize (q-value a s U M R)))))
			   (t (loop for a in actions
				    maximize
				    (loop for transition in (transitions a s M)
					  sum (let ((s1 (transition-destination transition)))
						(* (transition-probability transition)
						   (+ (funcall reward s a s1)
						      (* gamma (gethash s1 U))))))))))))
	 U)
	(push U1 V)))))

;;; A state is a sink if there are no actions that can lead to another state.
;;; Sinks can arise by accident during reinforcement learning of an environment
;;; model. Because they cause infinite loops, they must be detected.
(defun sink? (s M)
  (not (some #'(lambda (a)
		 (some #'(lambda (transition) 
			   (not (equal s (transition-destination transition))))
		       (transitions a s M)))
	     (actions s M))))


;;; Given an initial policy P and initial utilities U, calculate the optimal
;;; policy. Do this by value determination alternating with policy update.

(defun policy-iteration (mdp &optional (U (copy-hash-table
					   (mdp-rewards mdp) #'identity))
			     &key (gamma 1)
			     &aux (M (mdp-model mdp))
				  (R (mdp-rewards mdp))
				  (P (optimal-policy U M R))
			          (unchanged nil) new)
  (do ()
      (unchanged P)
    (setq unchanged t)
    (setq U (value-determination P U M R :gamma gamma))
    (maphash #'(lambda (s aplist) (declare (ignore aplist))
		 (setq new (dmax-choice s U M R))
		 (when (> (q-value new s U M R) 
			  (q-value (caar (gethash s P)) s U M R) )
		       (setq unchanged nil)
		       (setf (gethash s P) (list (list new 1.0)))))
	     P)))

;;; Given a fixed policy and a model, calculate the value of each state.
;;; This version does it by an iterative process similar to value iteration.
;;; Basic equation is U(i) <- r(i) + gamma sum_j  M(P(i),i,j)U(j)
;;; where U(j) MUST be the old value not the new.
;;; A better alternative is to set up the value equations and solve them
;;; using matrix methods.

(defun value-determination (P Uold M R
			    &key (epsilon 0.000001) (gamma 1) k
			    &aux Unew
			         (max-delta infinity) (updates 0))
  "The utilities of the policy P, by updates that stop when no utility
  changes by EPSILON or more; when K is given, by exactly K updates, the
  simplified Bellman updates of modified policy iteration [Section 17.2.2],
  so that K = 0 returns a copy of UOLD."
  (check-discount gamma)
  (setf Unew (copy-hash-table Uold #'identity))
  (do ()
      ((if k (>= updates k) (< max-delta epsilon)) Unew)
    (incf updates)
    (setq max-delta 0)
    (rotatef Uold Unew)
    (maphash 
     #'(lambda (s u) 
	 (unless (sink? s M)
	   (setf (gethash s Unew)
		 (+ (gethash s R)
		    (* gamma
		       (if (gethash s M)
			   (q-value (caar (gethash s P)) s Uold M R)
			 0)))))
	 (setq max-delta (max max-delta (abs (- (gethash s Unew) u)))))
     Uold)))


;;; Compute optimal policy given U and M
(defun optimal-policy (U M R &aux (P (make-hash-table :test #'equal)))
  (maphash #'(lambda (s md) (declare (ignore md))
	       (setf (gethash s P) (list (list (max-choice s U M R) 1.0))))
	   M)
  P)


;;; The following functions select actions in particular states

;;; Pick a random action

(defun policy-choice (state P &aux (aplist (gethash state P))
				   (r (random 1.0)))
  (dolist (a-p aplist)
    (decf r (second a-p))
    (unless (plusp r) (return (first a-p)))))
  

(defun random-choice (state U M R) (declare (ignore state U M R))
  (random-element '(left right up down)))

;;; Pick the currently best action with tie-breaking
(defun max-choice (state U M R)
  (car (the-biggest-random-tie 
	#'(lambda (ants) (q-value (car ants) state U M R))
	(gethash state M))))

;;; Simply pick a currently best action deterministically
(defun dmax-choice (state U M R)
  (car (the-biggest
	#'(lambda (ants) (q-value (car ants) state U M R))
	(gethash state M))))


;;; Q(a,s) is the value of doing a in s, calculated by averaging over the
;;; utilities of the possible outcomes. Used in several update equations.

(defun q-value (action state U M R &aux (v 0))
  (declare (ignore R))
  (dolist (transition (transitions action state M) v)
    (incf v (* (transition-probability transition)
	       (gethash (transition-destination transition) U)))))


