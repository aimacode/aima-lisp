;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/agents/mcts-agent.lisp

;;;; Game-Playing Agents for the 4th Edition Algorithms

(defstructure (mcts-game-agent
	       (:include game-agent
		(algorithm #'(lambda (state game)
			       (monte-carlo-tree-search state game 500)))))
  "A game-playing agent that chooses its moves by Monte Carlo tree search.")

(defstructure (id-alpha-beta-ttt-agent
	       (:include game-agent
		(algorithm #'(lambda (state game)
			       (iterative-deepening-alpha-beta-decision
				state game #'ttt-eval :time-limit 0.5 :max-depth 4)))))
  "A tic-tac-toe agent that uses iterative deepening alpha-beta search.")
