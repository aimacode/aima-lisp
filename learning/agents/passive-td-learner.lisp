;;; learning/agents/passive-td-learner.lisp
;;; Passive temporal-difference learning agent.
;;; After each transition, update the utility of the
;;; source state i to make it agree more closely with that
;;; of the destination state j.

(defvar *alpha* 1.0)     ;;; initial learning rate parameter

(defun make-passive-td-learner (&optional (U (make-hash-table :test #'equal))
					  (gamma 1))
  "A passive TD agent that updates U, with the discount factor GAMMA, 1 by
  default (an undiscounted MDP needs terminal states that the agent reaches)."
  (check-discount gamma)
  (let ((percepts nil)
	(N (make-hash-table :test #'equal)))
    #'(lambda (e)
	(push e percepts)
	(let ((s (mdp-percept-state e)))
	  (unless (gethash s N)  ;;; make entries for new state
		  (setf (gethash s N) 0
			(gethash s U) 0))
	  (incf (gethash s N))
	  (td-update U e percepts N gamma)
	  (when (mdp-percept-terminalp e)
		(setq percepts nil)))
	'no-op)))

(defun td-update (U e percepts N &optional (gamma 1)
			 &aux (terminalp (mdp-percept-terminalp e))
		                      (j (mdp-percept-state e))
		                      (r (mdp-percept-reward e)))
  ;; A terminal state averages its rewards; then the previous state i moves
  ;; towards R(i) + gamma U(j), as in Figure 22.4: its own reward, not that of j,
  ;; which would count the reward of a terminal state twice.
  (when terminalp
    (setf (gethash j U)
	  (running-average (gethash j U) r (- (gethash j N) 1))))
  (when (length>1 percepts)
    (let* ((e2 (second percepts))
	   (i (mdp-percept-state e2)))
      (incf (gethash i U)
	    (* (current-alpha (gethash i N))
	       (+ (mdp-percept-reward e2)
		  (- (* gamma (gethash j U)) (gethash i U))))))))



(defun current-alpha (n)
  (/ (* 60 *alpha*)
     (+ 59 n)))
