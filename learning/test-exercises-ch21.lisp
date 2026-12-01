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
  )
