;;; File: agents/test.lisp -*- Mode: Lisp; -*-

(deftest agents
  "Test agents in the vacuum and wumpus worlds." 
  "Here is how to run an environment, in this case the vacuum world."
  "We specify the maximum number of steps, but that is optional:"
  ((run-environment (make-vacuum-world :max-steps 10)))
  "You can turn off the display (with :stream nil), and just see the results:"
  ((run-environment (make-vacuum-world :stream nil)))
  "You can customize several things, such as the agent(s) in the world."
  "By default, a vacuum-world has a random-agent; we can change that to"
  "a slightly smarter agent with the :ASPEC (Agent SPECification) keyword:"
  ((run-environment (make-vacuum-world :stream nil 
				       :aspec '(reactive-vacuum-agent))))
  "We can change the probability of dirt in each cell using the :CSPEC"
  "keyword (Custom SPECification).  It allows a complex language for"
  "specifying objects and where they go."
  ((run-environment (make-vacuum-world :cspec '((at all (P 0.9 dirt)))
				       :max-steps 10)))
  "Finally, we can compare 2 or more agents over a number of trials:"
  ((agent-trials 'make-vacuum-world 
		 '(reactive-vacuum-agent random-vacuum-agent) :n 10))
  "Now for the wumpus world"
  ((run-environment (make-wumpus-world :max-steps 10)))

  "The two-square vacuum world of [Fig. 2.2], with the table-driven agent"
  "[Fig. 2.7], the simple reflex agent [Fig. 2.10] and the model-based"
  "reflex agent [Fig. 2.12]."
  ((setq p (make-table-driven-agent-program *two-square-vacuum-table*)))
  ((funcall p '(A clean)) 'right)
  ((funcall p '(B dirty)) 'suck)
  ((funcall (make-simple-reflex-agent-program *two-square-vacuum-rules*)
	    '(A dirty))
   'suck)
  ((setq env (make-two-square-vacuum-world
	      :status (list (cons 'A 'dirty) (cons 'B 'dirty)) :location 'A
	      :aspec '(table-driven-vacuum-agent))))
  ((run-environment env))
  ((two-square-vacuum-clean? env) *)
  ((run-environment (make-two-square-vacuum-world
		     :stream nil :aspec '(simple-reflex-vacuum-agent)))
   (two-square-vacuum-clean? *))
  "The model-based agent stops (NO-OP) once it knows both squares are clean."
  ((run-environment (make-two-square-vacuum-world
		     :stream nil :aspec '(model-based-vacuum-agent)))
   (and (two-square-vacuum-clean? *)
	(eq (agent-action (first (environment-agents *))) 'no-op)))
  ((agent-trials 'make-two-square-vacuum-world
		 '(table-driven-vacuum-agent simple-reflex-vacuum-agent
		   model-based-vacuum-agent)
		 :n 5))
  )
