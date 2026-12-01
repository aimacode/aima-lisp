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

  ;; 2-Intelligent-Agent/ex_12
  "ch02-ex12: the reflex agent cleans every configuration"
  ((setq ch02-envs (mapcar #'(lambda (config)
			       (ch02-run config 'simple-reflex-vacuum-agent))
			   (ch02-configurations))))
  ((every #'two-square-vacuum-clean? ch02-envs) *)
  ((= (average (mapcar #'ch02-score ch02-envs))
      (average (mapcar #'ch02-history-score ch02-envs)))
   *)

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
  )
