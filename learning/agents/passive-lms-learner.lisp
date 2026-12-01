;;; learning/agents/passive-lms-learner.lisp
;;; Passive LMS learning agent.
;;; When a given training sequence terminates,
;;; update the utility of each state visited in the sequence
;;; to reflect the rewards received from then on.

(defun make-passive-lms-learner (&optional (U (make-hash-table :test #'equal)))
  (let ((percepts nil)
	(N (make-hash-table :test #'equal)))
    #'(lambda (e)
	(push e percepts)
	(let ((s (mdp-percept-state e)))
	  (unless (gethash s N)  ;;; make entries for new state
		  (setf (gethash s N) 0
			(gethash s U) 0))
	  (lms-update U e percepts N)
	  (when (mdp-percept-terminalp e)
		(setq percepts nil)))
	'no-op)))

;;; U(i) is the average of the rewards-to-go of the visits to i, and N(i)
;;; is the number of those visits averaged so far.

(defun lms-update (U e percepts N &aux (reward-to-go 0))
  (when (mdp-percept-terminalp e)
    (dolist (ei percepts) ;;; percepts is in reverse chronological order
      (let ((i (mdp-percept-state ei))
	    (r (mdp-percept-reward ei)))
	(incf reward-to-go r)
	(setf (gethash i U)
	      (running-average (gethash i U) reward-to-go (gethash i N)))
	(incf (gethash i N))))))
