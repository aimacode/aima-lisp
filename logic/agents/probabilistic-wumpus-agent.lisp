;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/agents/probabilistic-wumpus-agent.lisp

;;;; A Probabilistic Hybrid Wumpus Agent [Ex. 13.31]

;;; The hybrid agent of one-cnf-wumpus-agent.lisp, with the extra symbols
;;; (so that it knows all that its percepts entail), which, when no
;;; unvisited square is provably safe, takes the risk with the least
;;; probability of death, computed as in Section 13.6: the pits are
;;; independent a priori, each with probability PIT-PROBABILITY, the wumpus
;;; is equally likely in every square but [1,1], and the posterior of a pit
;;; sums the prior of the pit configurations of the frontier that agree with
;;; the breezes, while that of the wumpus counts the squares that agree with
;;; the stenches.

(defstructure (probabilistic-wumpus-state
	       (:include one-cnf-wumpus-state (extra-symbols t)))
  "The state of a hybrid wumpus agent that takes the least probable risk."
  (pit-probability 1/5))

(defun probabilistic-wumpus-danger (state)
  "An alist (square . P(pit or wumpus in square)) over every square, given
  the percepts."
  (multiple-value-bind (pits models wumpus-squares)
      (wumpus-models (one-cnf-wumpus-state-n state)
		     (one-cnf-wumpus-state-belief state))
    (let* ((p (probabilistic-wumpus-state-pit-probability state))
	   (weights (mapcar #'(lambda (model)
				(reduce #'* model
					:key #'(lambda (v) (if v p (- 1 p)))
					:initial-value 1))
			    models))
	   (total (reduce #'+ weights)))
      (mapcar
       #'(lambda (square)
	   (let* ((i (position square pits :test #'equal))
		  (p-pit
		   (if i
		       (/ (loop for w in weights for m in models
				when (nth i m) sum w)
			  total)
		     (multiple-value-bind (v present)
			 (wumpus-literal (one-cnf-wumpus-state-belief state)
					 "P" square)
		       (cond ((not present) p) (v 1) (t 0)))))
		  (p-wumpus (if (member square wumpus-squares :test #'equal)
				(/ 1 (length wumpus-squares))
			      0)))
	     (cons square (- 1 (* (- 1 p-pit) (- 1 p-wumpus))))))
       (wumpus-cave-squares (one-cnf-wumpus-state-n state))))))

(defmethod wumpus-choose-risk ((state probabilistic-wumpus-state) candidates)
  "The first candidate of least probability of death."
  (let ((danger (probabilistic-wumpus-danger state))
	(best nil)
	(least nil))
    (dolist (square candidates best)
      (let ((d (cdr (assoc square danger :test #'equal))))
	(when (or (null least) (< d least))
	  (setf best square least d))))))
