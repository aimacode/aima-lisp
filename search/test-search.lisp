;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test.lisp

;;;; Test Cases for Search

(deftest search
  "Test the code for Solving Problems by Searching"
  "Start with a trivial version of the missionaries and cannibals puzzle."
  ((setq p1 (make-cannibal-problem 
	     :initial-state (make-cannibal-state :m1 2 :c1 1))))
  "We search for a solution node:"
  ((setq result (breadth-first-search p1)) *)
  "We can get information out of that solution:"
  ((solution-actions result) *)
  ((solution-nodes result) *)
  "Or we can use SOLVE to print the results nicely. By default, SOLVE
  uses A*-search, but you can give it another algorithm as the second arg."
  ((solve p1) *)
  "For the full 3 missionary and 3 cannibal problem, breadth-first-search"
  "is very inefficient.  Better to use something that handles repeated states,"
  "like A*-search or no-duplicates-breadth-first-search:"
  ((solve (make-cannibal-problem) 'A*-search) *)
  ((solve (make-cannibal-problem) 'no-duplicates-breadth-first-search) *)

  "Here is how to get a problem-solving agent to find the solution,"
  "and then go ahead and execute the actions that comprise the solution."
  ((run-environment (problem->environment p1)))

  "Now we look at the route-finding domain."
  "First, solve the Arad-to-Bucharest problem with A*-search:"
  ((solve (make-romanian-problem :initial-state 'Arad :goal 'Bucharest)) *)
  "Now turn it around:"
  ((solve (make-romanian-problem :goal 'Arad :initial-state 'Bucharest)) *)
  "Let's just see the actions:"
  ((solution-actions (A*-search (make-romanian-problem)))
   '(Sibiu Rimnicu Pitesti Bucharest))
  "The vacuum world as a search problem: clean, go home, switch off."
  ((setq actions (solution-actions (A*-search (vacuum-problem 2 2 (list (@ 1 0)))))) *)
  ((member 'suck actions) *)
  ((car (last actions)) 'shut-off)
  "Now on a random map:"
  ((solve (make-route-finding-problem)))

  "Here's how to compare several algorithms."
  ((setq searchers '(A*-search no-cycles-depth-first-search
			       no-duplicates-breadth-first-search)))
  ((compare-search-algorithms #'make-route-finding-problem searchers))
  ((compare-search-algorithms #'make-romanian-problem searchers :n 1))
  ((compare-search-algorithms #'make-cannibal-problem
			      '(no-returns-breadth-first-search A*-search
				no-duplicates-breadth-first-search)
			      :n 1))
  ((compare-search-algorithms #'make-romanian-problem
			     '(tree-A*-search A*-search tree-IDA*-search)
			     :n 1))
  "We'll look at the iterative improvement algorithms on a harder map problem."
  ((setq searchers '(A*-search hill-climbing-search
			       simulated-annealing-search)))
  ((compare-search-algorithms #'(lambda () (make-romanian-problem :goal 'Iasi))
			      searchers :n 1))
  "Let's take a look at the 8-puzzle:"
  ((solve (make-8-puzzle-problem)) *)
  ((compare-search-algorithms 'make-8-puzzle-problem '(A*-search) :n 2))
  "And the path-planning problem among polygonal obstacles:"
  ((solve (make-path-planning-problem :scene *scene-4.17*)))
  "Now the 8-queens problem"
  ((solve (make-nqueens-problem) 'csp-backtracking-search) *)
  ((compare-search-algorithms
    'make-nqueens-problem
    '(csp-backtracking-search csp-forward-checking-search)
    :n 1))
  "Here is the Travelling Salesperson Problem (TSP)."
  ((solve (make-tsp-problem)))
  ((compare-search-algorithms 'make-tsp-problem
			     '(A*-search greedy-search uniform-cost-search)
			     :n 5))
  "Now we test the environments for 2-player and 3-player games:"
  ((run-game (make-ttt-game)))
  ((run-game (make-cognac-game :players '(X O @))))
  "Now we see that 2x2 tic-tac-toe is a win for the first player, X."
  ((run-game (make-ttt-game :n 2) 
	     :agents '(alpha-beta-ttt-agent alpha-beta-ttt-agent)))
  "In a full 3x3 game, alpha-beta search (playing O) often wins."
  ((run-game (make-ttt-game) :agents '(random-game-agent alpha-beta-ttt-agent)))

  "Constraint satisfaction problems as in the 4th edition, chapter 6."
  "Color the map of Australia [Fig. 6.1] by backtracking search [Fig. 6.5]"
  "with the variable and value heuristics and the inference procedures:"
  ((setq csp (make-australia-csp)))
  ((backtracking-search csp) (csp-solution? csp *))
  ((setq csp (make-australia-csp)))
  ((backtracking-search csp :select-unassigned-variable #'mrv)
   (csp-solution? csp *))
  ((setq csp (make-australia-csp)))
  ((backtracking-search csp :order-domain-values #'lcv) (csp-solution? csp *))
  ((setq csp (make-australia-csp)))
  ((backtracking-search csp :inference #'forward-checking)
   (csp-solution? csp *))
  ((setq csp (make-australia-csp)))
  ((backtracking-search csp :inference #'mac) (csp-solution? csp *))
  "A CSP with no variables has a solution, the empty assignment, which the"
  "second value tells from the failure of an unsatisfiable CSP."
  ((multiple-value-list (backtracking-search (make-csp))) '(nil t))
  ((multiple-value-list
    (backtracking-search (make-csp :domains '((X 1) (Y 1)) :neighbors '((X Y) (Y X))
				   :constraint-fn #'(lambda (a x b y) (declare (ignore a b)) (/= x y)))))
   '(nil nil))
  ((setq csp (make-usa-csp)))
  ((backtracking-search csp :select-unassigned-variable #'mrv
			:order-domain-values #'lcv :inference #'mac)
   (csp-solution? csp *))
  "A triangle cannot be colored with two colors; MAC sees it at once."
  ((setq csp (make-map-coloring-csp '(R G) "A: B C; B: C")))
  ((progn (csp-support-pruning csp)
	  (mac csp 'A 'R (make-csp-assignment) (csp-suppose csp 'A 'R)))
   nil)
  ((backtracking-search (make-map-coloring-csp '(R G) "A: B C; B: C")
			:inference #'mac)
   nil)
  "The 8-queens problem on the same CSP representation:"
  ((setq csp (make-queens-csp 8)))
  ((backtracking-search csp :select-unassigned-variable #'mrv
			:inference #'forward-checking)
   (csp-solution? csp *))
  "Min-conflicts local search [Fig. 6.9]:"
  ((setq csp (make-australia-csp)))
  ((min-conflicts csp) (csp-solution? csp *))
  ((setq csp (make-queens-csp 8)))
  ((min-conflicts csp) (csp-solution? csp *))
  ((min-conflicts (make-australia-csp '(R G)) :max-steps 1000) nil)

  "Arc consistency: AC-3 [Fig. 6.3], and its variants AC-3b and AC-4."
  "A constraint that no pair of values satisfies is inconsistent:"
  ((setq odd-csp
	 (make-csp :neighbors (parse-neighbors "A: B; B: ") :domain '(0 1 2 3 4)
		   :constraint-fn #'(lambda (x xv y yv)
				      (declare (ignore x y))
				      (and (evenp xv) (= (+ xv yv) 4)
					   (oddp yv))))))
  ((ac-3 odd-csp) nil)
  ((ac-3b (copy-csp-fresh odd-csp)) nil)
  ((ac-4 (copy-csp-fresh odd-csp)) nil)
  "Here AC-3 prunes the odd values of both variables:"
  ((setq even-csp
	 (make-csp :neighbors (parse-neighbors "A: B; B: ") :domain '(0 1 2 3 4)
		   :constraint-fn #'(lambda (x xv y yv)
				      (declare (ignore x y))
				      (and (evenp xv) (= (+ xv yv) 4))))))
  ((setq removals (make-csp-removals)))
  ((ac-3 even-csp :removals removals) t)
  ((coerce removals 'list)
   (member * '(((A . 1) (A . 3) (B . 1) (B . 3))
	       ((B . 1) (B . 3) (A . 1) (A . 3)))
	   :test #'equal))
  ((setq removals (make-csp-removals)))
  ((ac-3b (copy-csp-fresh even-csp) :removals removals) t)
  ((coerce removals 'list)
   (member * '(((A . 1) (A . 3) (B . 1) (B . 3))
	       ((B . 1) (B . 3) (A . 1) (A . 3)))
	   :test #'equal))
  ((setq removals (make-csp-removals)))
  ((ac-4 (copy-csp-fresh even-csp) :removals removals) t)
  ((coerce removals 'list)
   (member * '(((A . 1) (A . 3) (B . 1) (B . 3))
	       ((B . 1) (B . 3) (A . 1) (A . 3)))
	   :test #'equal))
  ((setq csp (make-csp :domains '((A 2 4) (B 3 5))
		       :neighbors (parse-neighbors "A: B; B: ")
		       :constraint-fn #'(lambda (x xv y yv)
					  (or (and (eq x 'A) (eq y 'B))
					      (and (eq x 'B) (eq y 'A)
						   (> xv yv)))))))
  ((ac-3 csp) t)
  ((ac-3b (copy-csp-fresh csp)) t)
  ((ac-4 (copy-csp-fresh csp)) t)
  "REVISE removes nothing when every value has a support:"
  ((setq csp (make-csp :domains '((A 0) (B 4))
		       :neighbors (parse-neighbors "A: B; B: ")
		       :constraint-fn #'(lambda (x xv y yv)
					  (declare (ignore x y))
					  (and (evenp xv) (= (+ xv yv) 4))))))
  ((csp-revise (csp-support-pruning csp) 'A 'B nil) nil)

  "A tree-structured CSP solved in linear time [Fig. 6.11]:"
  ((setq csp (make-map-coloring-csp '(R B) "NT: WA Q; NSW: Q V")))
  ((tree-csp-solver csp)
   (and (csp-solution? csp *)
	(not (eq (cdr (assoc 'NT *)) (cdr (assoc 'WA *))))))

  "N-ary CSPs, solved by generalized arc consistency and domain splitting."
  ((setq ncsp (make-nary-csp
	       :domains '((a 1 2 3) (b 1 2 3))
	       :constraints (list (make-nary-constraint
				   :scope '(a b)
				   :condition #'all-diff-constraint)))))
  ((nary-csp-variables ncsp) '(a b))
  ((nary-csp-consistent? ncsp '((a . 1) (b . 2))) *)
  ((nary-csp-consistent? ncsp '((a . 1) (b . 1))) nil)
  ((length (gethash 'a (nary-csp-var-to-const ncsp))) 1)
  "A crossword with one variable for each word:"
  ((setq ncsp (make-word-crossword-csp)))
  ((ac-solver ncsp)
   (and (= (length *) 5) (nary-csp-consistent? ncsp *)))
  ((ac-solver ncsp :arc-heuristic #'no-heuristic)
   (and (= (length *) 5) (nary-csp-consistent? ncsp *)))
  ((ac-search-solver ncsp)
   (and (= (length *) 5) (nary-csp-consistent? ncsp *)))
  ((gac ncsp) *)
  "A crossword with one variable for each cell:"
  ((setq ncsp (make-crossword-csp '("___" "_*_" "___")
				  '("bat" "tea" "bet" "ant"))))
  ((setq solution (ac-solver ncsp))
   (and (= (length *) 8) (nary-csp-consistent? ncsp *)))
  ((display-crossword '("___" "_*_" "___") solution))
  "Cryptarithmetic: TWO + TWO = FOUR [Fig. 6.2]."
  ((ac-solver (make-two-two-four-csp)) (and * (two-two-four-solution? *)))
  ((ac-search-solver (make-two-two-four-csp))
   (and * (two-two-four-solution? *)))
  "Two Kakuro puzzles:"
  ((setq ncsp (make-kakuro-csp *kakuro1*)))
  ((setq solution (ac-solver ncsp))
   (and (= (length *) 8) (nary-csp-consistent? ncsp *)))
  ((display-kakuro *kakuro1* solution))
  ((setq ncsp (make-kakuro-csp *kakuro2*)))
  ((ac-search-solver ncsp)
   (and (= (length *) 8) (nary-csp-consistent? ncsp *)))

  "The 4th edition search algorithms of chapters 3-5."
  "Depth-limited and iterative deepening search [Fig. 3.12]:"
  ((depth-limited-search (make-romanian-problem) 2) :cut-off)
  ((solution-actions (iterative-deepening-search (make-romanian-problem)))
   '(Sibiu Fagaras Bucharest))
  "Bidirectional best-first search [Fig. 3.14], with f = g (bidirectional"
  "uniform-cost search) and with f = g + h (bidirectional A*):"
  ((solution-actions (bidirectional-search (make-romanian-problem)))
   '(Sibiu Rimnicu Pitesti Bucharest))
  ((node-g-cost (bidirectional-search (make-romanian-problem))) 418)
  ((node-g-cost (bidirectional-a*-search (make-romanian-problem))) 418)
  ((node-g-cost (bibf-search (make-romanian-problem) #'node-f-cost
			     (reverse-problem (make-romanian-problem))
			     #'node-f-cost))
   418)
  "Recursive best-first search [Fig. 3.22] and SMA* [Section 3.5.5]:"
  ((solution-actions (recursive-best-first-search (make-romanian-problem)))
   '(Sibiu Rimnicu Pitesti Bucharest))
  ((solve (make-romanian-problem) 'recursive-best-first-search) *)
  ((solution-actions (sma*-search (make-romanian-problem) 100))
   '(Sibiu Rimnicu Pitesti Bucharest))
  ((node-g-cost (sma*-search (make-romanian-problem) 8)) 418)
  "With memory for 3 nodes no solution fits:"
  ((sma*-search (make-romanian-problem) 3) (null *))
  ((compare-search-algorithms #'make-romanian-problem
			      '(A*-search recursive-best-first-search
				bidirectional-search bidirectional-a*-search
				sma*-search)
			      :n 1))
  "Local beam search [Section 4.1.3] and the genetic algorithm [Fig. 4.7]:"
  ((node-state (nth-value 1 (local-beam-search (make-romanian-problem))))
   'Bucharest)
  ((genetic-algorithm
    (genetic-init-population 8 '(R G) 4)
    #'(lambda (c)
	(count-if #'(lambda (edge)
		      (not (eq (nth (first edge) c) (nth (second edge) c))))
		  '((0 1) (0 3) (1 2) (2 3))))
    :gene-pool '(R G) :f-thres 4)
   (member * '((R G R G) (G R G R)) :test #'equal))
  ((genetic-algorithm (genetic-init-population 100 (iota 8) 8)
		      #'genetic-queens-fitness :gene-pool (iota 8) :f-thres 25)
   (>= (genetic-queens-fitness *) 25))
  "AND-OR search [Fig. 4.10] in the erratic vacuum world [Fig. 4.9]:"
  ((setq plan (and-or-graph-search (make-erratic-vacuum-problem))) *)
  ((first plan) 'suck)
  ((and-or-plan-succeeds? (make-erratic-vacuum-problem) '(A dirty dirty) plan)
   *)
  ((every #'(lambda (s)
	      (let ((p (make-erratic-vacuum-problem :initial-state s)))
		(and-or-plan-succeeds? p s (and-or-graph-search p))))
	  '((A dirty dirty) (B dirty dirty) (A clean dirty) (B clean dirty)
	    (A dirty clean) (B dirty clean) (A clean clean) (B clean clean)))
   *)
  "Online DFS [Fig. 4.20] and LRTA* [Fig. 4.23] agents in the"
  "one-dimensional state space of [Fig. 4.23]:"
  ((setq p (make-one-dim-state-space-problem)))
  ((funcall (make-lrta*-agent-program p) 'state3) 'right)
  ((funcall (make-online-dfs-agent-program p) 'state5) (null *))
  ((run-online-agent (make-online-dfs-agent-program p) p) 'state5)
  ((run-online-agent (make-lrta*-agent-program p) p) 'state5)
  ((setq p (make-one-dim-state-space-problem :initial-state 'state1)))
  ((run-online-agent (make-online-dfs-agent-program p) p) 'state5)
  ((run-online-agent (make-lrta*-agent-program p) p) 'state5)
  "Expectiminimax [Section 5.5] on a small tree with chance nodes:"
  ((expectiminimax-decision (make-small-chance-game-tree)) 'a2)
  ((expectiminimax-value (make-small-chance-game-tree) 'a)
   (< (abs (- * 18.1)) 0.001))
  ((expectiminimax-decision (make-small-chance-game-tree '(2 3 1 4 1 2 4 5)))
   'a1)
  "Iterative deepening alpha-beta [Section 5.3.2] and Monte Carlo tree"
  "search [Fig. 5.11] find the winning move of X in tic-tac-toe:"
  ((setq ttt (make-ttt-game)))
  ((setq s (make-game-state
	    :board (make-array '(3 3) :initial-contents
			       '((X X -) (O O -) (- - -)))
	    :players '(X O))))
  ((iterative-deepening-alpha-beta-decision s ttt #'ttt-eval :max-depth 3)
   '(0 2))
  ((monte-carlo-tree-search s ttt 1000) '(0 2))
  ((run-game (make-ttt-game) :agents '(mcts-game-agent random-game-agent)))
  ((run-game (make-ttt-game)
	     :agents '(id-alpha-beta-ttt-agent random-game-agent)))

  "Problems and problem-solving agents of chapter 3."
  "The map of Romania [Fig. 3.1] and the 8-puzzle [Fig. 3.3]:"
  ((length *romania-map*) 20)
  ((road-distance (find-city 'Arad *romania-map*) 'Sibiu) 140)
  ((8-puzzle-ref *8-puzzle-goal* 4) 0)
  ((node-depth (A*-search (make-8-puzzle-problem
			   :initial-state (move-blank (move-blank *8-puzzle-goal*
								  4 1)
						      1 0))))
   2)
  "A simple problem-solving agent [Fig. 3.1] reaches Bucharest:"
  ((setq ps-env (problem->environment
		 (make-romanian-problem :initial-state 'Arad :goal 'Bucharest))))
  ((typep (first (environment-agents ps-env)) 'problem-solving-agent) t)
  ((progn (setf (environment-stream ps-env) nil)
	  (run-environment ps-env)
	  (environment-state ps-env))
   'Bucharest)
  "Tree search [Fig. 3.7] (here breadth-first), and best-first search"
  "[Fig. 3.7] with f = h (greedy) and f = g + h (A*):"
  ((solution-actions (general-search (make-romanian-problem :goal 'Fagaras)
				     #'enqueue-at-end))
   '(Sibiu Fagaras))
  ((solution-actions (best-first-search (make-romanian-problem)
					#'node-h-cost))
   '(Sibiu Fagaras Bucharest))
  ((node-g-cost (best-first-search (make-romanian-problem) #'node-f-cost))
   418)
  "Depth-first tree search on the finite tree of 4-queens; 3-queens has"
  "no solution:"
  ((depth-first-search (make-nqueens-problem :n 4))
   (and * (CSP-goalp (node-state *)) (= (node-depth *) 4)))
  ((depth-first-search (make-nqueens-problem :n 3)) nil)
  "Graph search [Fig. 3.7] expands each state once, so depth-first graph"
  "search terminates on the map of Romania:"
  ((solution-actions (breadth-first-graph-search (make-romanian-problem)))
   '(Sibiu Fagaras Bucharest))
  ((solution-actions (graph-search (make-romanian-problem :goal 'Fagaras)
				   #'enqueue-at-end))
   '(Sibiu Fagaras))
  ((setq p (make-romanian-problem)))
  ((depth-first-graph-search p) (eq (node-state *) 'Bucharest))
  ((problem-num-expanded p) (<= * 20))
  "The water pouring problem: measure 4 with jugs of 3 and 5."
  ((setq pour (breadth-first-graph-search
	       (make-pour-problem :initial-state '(0 0) :capacities '(3 5)
				  :goals '(4)))))
  ((typep (make-pour-problem :initial-state '(0 0)) 'pour-problem) t)
  ((length (solution-actions pour)) 6)
  ((member 4 (node-state pour)) *)
  ((solution-actions (breadth-first-graph-search
		      (make-pour-problem :initial-state '(2 4 3)
					 :capacities '(8 16 32) :goals '(7))))
   (member * '(((pour 1 2)) ((pour 2 1))) :test #'equal))
  "Shortest paths on a 5x5 grid with a wall that leaves a gap at the top;"
  "a goal walled off on every side is unreachable."
  ((setq grid (make-grid-problem :initial-state '(0 0) :goal '(4 0)
				 :width 5 :height 5
				 :obstacles '((2 0) (2 1) (2 2) (2 3)))))
  ((typep grid 'grid-problem) t)
  ((node-g-cost (A*-search grid)) 12)
  ((node-g-cost (breadth-first-graph-search grid)) 12)
  ((every #'(lambda (node) (grid-passable? grid (node-state node)))
	  (solution-nodes (A*-search grid)))
   t)
  ((A*-search (make-grid-problem :initial-state '(0 0) :goal '(4 4)
				 :width 5 :height 5
				 :obstacles '((3 4) (4 3))))
   nil)
  ((node-g-cost (A*-search (make-grid-problem :initial-state '(0 0)
					      :goal '(3 3) :width 5 :height 5
					      :directions *directions8*)))
   3)

  "Local search [Section 4.1] for the highest peak of a grid: hill climbing"
  "stops on a local maximum; on a grid with a single peak at (2 2) every"
  "variant, and random-restart hill climbing, reaches it."
  ((node-state (nth-value 1 (hill-climbing-search
			     (make-peak-finding-problem
			      :initial-state '(0 0)
			      :grid '((0 5 10 20) (-3 7 11 5))))))
   '(0 3))
  ((node-state (nth-value 1 (hill-climbing-search
			     (make-peak-finding-problem
			      :initial-state '(0 0)
			      :grid '((0 5 10 8) (-3 7 9 999) (1 2 5 11))))))
   '(0 2))
  ((setq peak-grid '((1 2 3) (2 3 4) (3 4 5))))
  ((typep (make-peak-finding-problem :initial-state '(0 0) :grid peak-grid)
	  'peak-finding-problem)
   t)
  ((node-state (nth-value 1 (stochastic-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid peak-grid))))
   '(2 2))
  ((node-state (nth-value 1 (first-choice-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid peak-grid))))
   '(2 2))
  ((node-state (random-restart-search
		#'(lambda ()
		    (make-peak-finding-problem
		     :initial-state (list (random 3) (random 3))
		     :grid peak-grid))
		5))
   '(2 2))
  "The erratic vacuum world [Fig. 4.9]: Suck on a dirty square may clean"
  "the other one too."
  ((typep (make-erratic-vacuum-problem) 'erratic-vacuum-problem) t)
  ((nondeterministic-results (make-erratic-vacuum-problem) '(A dirty dirty)
			     'suck)
   '((A clean dirty) (A clean clean)))
  "The online search problem of [Fig. 4.23], given as an explicit graph:"
  ((setq p (make-one-dim-state-space-problem)))
  ((typep p 'online-graph-problem) t)
  ((online-actions p 'state2) '(right left))
  ((h-cost p 'state1) 8)

  "Minimax [Fig. 5.3], minimax with a depth cutoff and alpha-beta [Fig. 5.7]"
  "find the winning move of X, and the move of O that blocks X."
  ((setq ttt (make-ttt-game)))
  ((typep ttt 'ttt-game) t)
  ((typep (make-cognac-game) 'cognac-game) t)
  ((setq s (make-game-state
	    :board (make-array '(3 3) :initial-contents
			       '((X X -) (O O -) (- - -)))
	    :players '(X O))))
  ((minimax-decision s ttt) '(0 2))
  ((minimax-cutoff-decision s ttt #'ttt-eval 2) '(0 2))
  ((alpha-beta-decision s ttt #'ttt-eval) '(0 2))
  ((alpha-beta-cutoff-decision s ttt #'ttt-eval 3) '(0 2))
  ((setq s (make-game-state
	    :board (make-array '(3 3) :initial-contents
			       '((X X -) (O - -) (- - O)))
	    :players '(O X))))
  ((minimax-decision s ttt) '(0 2))
  ((minimax-cutoff-decision s ttt #'ttt-eval 2) '(0 2))
  ((alpha-beta-decision s ttt #'ttt-eval) '(0 2))
  "A game with chance nodes is given as an explicit tree:"
  ((typep (make-small-chance-game-tree) 'chance-game-tree) t)
  "Alpha-beta bounds each successor of the root by the best value found"
  "so far [Fig. 5.7]: with a zero-sum evaluation it evaluates the same"
  "states as ALPHA-BETA-CUTOFF-DECISION, fewer than minimax, and all three"
  "choose the same move."
  ((let* ((g (make-ttt-game))
	  (s (make-move g (game-initial-state g) '(1 1)))
	  (counts (list 0 0 0)))
     (flet ((counting-eval (k)
	      #'(lambda (state)
		  (incf (nth k counts))
		  (let ((board (game-state-board state)))
		    (mapcar #'(lambda (player)
				(let ((e 0))
				  (dotimes (x 3 e)
				    (dotimes (y 3)
				      (let ((mark (aref board x y)))
					(unless (eq mark '-)
					  (incf e (* (/ (mod (+ (* 7 x) (* 3 y)) 5) 100)
						     (if (eq mark player) 1 -1)))))))))
			    (game-state-players state))))))
       (list (alpha-beta-decision s g (counting-eval 0) 3)
	     (alpha-beta-cutoff-decision s g (counting-eval 1) 3)
	     (minimax-cutoff-decision s g (counting-eval 2) 3)
	     counts)))
   (destructuring-bind (ab cutoff minimax (n-ab n-cutoff n-minimax)) *
     (and (equal ab cutoff) (equal ab minimax)
	  (= n-ab n-cutoff) (< n-ab n-minimax))))

  "CSPs of chapter 6.  The arc heuristics pick the next arc to revise:"
  ((setq csp (make-csp :domains '((A 1 2 3) (B 1 2 3) (C 1))
		       :neighbors (parse-neighbors "A: B; B: C"))))
  ((progn (csp-support-pruning csp)
	  (no-arc-heuristic csp '((A . B) (B . C))))
   '(A . B))
  ((dom-j-up csp '((A . B) (B . C))) '(B . C))
  ((ac-3 (copy-csp-fresh even-csp) :arc-heuristic #'no-arc-heuristic) t)
  "Sudoku [Section 6.2.6]: AC-3 alone solves the easy puzzle; the harder"
  "one needs search."
  ((setq csp (make-sudoku-csp *easy-sudoku*)))
  ((ac-3 csp :arc-heuristic #'no-arc-heuristic) t)
  ((sudoku-solution-string (csp-infer-assignment csp))
   "483921657967345821251876493548132976729564138136798245372689514814253769695417382")
  ((setq csp (make-sudoku-csp *harder-sudoku*)))
  ((backtracking-search csp :select-unassigned-variable #'mrv
			:inference #'forward-checking)
   (and (csp-solution? csp *)
	(every #'(lambda (cell)
		   (let ((c (char *harder-sudoku* cell)))
		     (or (not (digit-char-p c))
			 (= (digit-char-p c) (cdr (assoc cell *))))))
	       (iota 81))))
  "The Zebra puzzle: the Japanese owns the zebra, the Norwegian drinks water."
  ((setq csp (make-zebra-csp)))
  ((setq solution (backtracking-search csp :select-unassigned-variable #'mrv
				       :inference #'forward-checking))
   (csp-solution? csp *))
  ((list (cdr (assoc 'Zebra solution)) (cdr (assoc 'Japanese solution))
	 (cdr (assoc 'Water solution)) (cdr (assoc 'Norwegian solution)))
   '(5 5 1 1))

  "Edge cases: search from a start that is already a goal finds a solution"
  "with no actions; from a start with no successors it finds none."
  ((setq edge-searches
	 '(breadth-first-search depth-first-search uniform-cost-search
	   greedy-search tree-a*-search A*-search iterative-deepening-search
	   recursive-best-first-search tree-ida*-search
	   breadth-first-graph-search depth-first-graph-search
	   no-duplicates-breadth-first-search bidirectional-search
	   bidirectional-a*-search sma*-search)))
  ((remove-if #'(lambda (search)
		  (let ((node (funcall search (make-romanian-problem
					       :initial-state 'Bucharest))))
		    (and node (= 0 (node-depth node))
			 (null (solution-actions node)))))
	      edge-searches)
   nil)
  ((remove-if #'(lambda (search)
		  (null (funcall search (make-online-graph-problem
					 :initial-state 'a :goal 'b
					 :graph '((a))))))
	      edge-searches)
   nil)
  "Depth limit 0, and finite search trees without a solution:"
  ((depth-limited-search (make-romanian-problem :initial-state 'Bucharest) 0)
   (and (node-p *) (= 0 (node-depth *))))
  ((depth-limited-search (make-romanian-problem) 0) :cut-off)
  ((depth-limited-search (make-nqueens-problem :n 3) 10) nil)
  ((iterative-deepening-search (make-nqueens-problem :n 3)) nil)
  ((recursive-best-first-search (make-nqueens-problem :n 3)) nil)
  ((tree-ida*-search (make-nqueens-problem :n 3)) nil)
  "Uniform-cost search orders by path cost, so it finds the cheapest route:"
  ((node-g-cost (uniform-cost-search (make-romanian-problem))) 418)
  "Graph search and bidirectional search stop when the goal is unreachable:"
  ((setq walled (make-grid-problem :initial-state '(0 0) :goal '(4 4)
				   :width 5 :height 5
				   :obstacles '((3 4) (4 3)))))
  ((breadth-first-graph-search walled) nil)
  ((depth-first-graph-search walled) nil)
  ((bidirectional-search walled) nil)
  ((node-g-cost (A*-search (make-grid-problem :initial-state '(2 2)
					      :goal '(2 2)
					      :width 5 :height 5)))
   0)
  ((node-depth (A*-search (make-8-puzzle-problem
			   :initial-state *8-puzzle-goal*)))
   0)
  ((misplaced-tiles *8-puzzle-goal*) 0)
  ((node-depth (breadth-first-graph-search
		(make-pour-problem :initial-state '(4 0) :capacities '(5 3)
				   :goals '(4))))
   0)
  "Jugs of 2 and 4 only ever hold even amounts:"
  ((breadth-first-graph-search
    (make-pour-problem :initial-state '(0 0) :capacities '(2 4) :goals '(3)))
   nil)
  "Every road of Romania has the same length in both directions:"
  ((every #'(lambda (city)
	      (every #'(lambda (road)
			 (eql (cdr road)
			      (road-distance (find-city (car road) *romania-map*)
					     (city-name city))))
		     (city-neighbors city)))
	  *romania-map*)
   t)
  ((solution-actions nil) nil)
  ((length (solution-nodes (create-start-node (make-romanian-problem)))) 1)
  "A problem-solving agent that starts at the goal stays there:"
  ((setq ps-env (problem->environment
		 (make-romanian-problem :initial-state 'Bucharest))))
  ((progn (setf (environment-stream ps-env) nil)
	  (run-environment ps-env)
	  (environment-state ps-env))
   'Bucharest)

  "Edge cases: local search.  Hill climbing returns the node when it ends"
  "on a goal; on a single cell, or from the peak, nothing moves."
  ((setq edge-grid '((1 2 3) (2 3 4) (3 4 5))))
  ((hill-climbing-search (make-peak-finding-problem :initial-state '(0 0)
						    :grid edge-grid
						    :goal '(2 2)))
   (and (node-p *) (equal (node-state *) '(2 2))))
  ((node-state (nth-value 1 (hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid '((5))))))
   '(0 0))
  ((node-state (nth-value 1 (simulated-annealing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid '((5))))))
   '(0 0))
  "Simulated annealing with a temperature always 0 never moves:"
  ((node-state (nth-value 1 (simulated-annealing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid edge-grid)
			     #'(lambda (time) (declare (ignore time)) 0))))
   '(0 0))
  ((node-state (nth-value 1 (stochastic-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(2 2)
							:grid edge-grid))))
   '(2 2))
  ((node-state (nth-value 1 (first-choice-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(2 2)
							:grid edge-grid))))
   '(2 2))
  ((node-state (random-restart-search
		#'(lambda ()
		    (make-peak-finding-problem :initial-state '(2 2)
					       :grid edge-grid))
		1))
   '(2 2))
  "Local beam search with a single state climbs like hill climbing:"
  ((node-state (nth-value 1 (local-beam-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid edge-grid)
			     :k 1)))
   '(2 2))
  "The genetic algorithm with no generation returns the fittest individual,"
  "and without mutation a uniform population stays the same:"
  ((genetic-algorithm '((0 0) (1 1) (0 1)) #'(lambda (c) (count 1 c))
		      :ngen 0)
   '(1 1))
  ((genetic-algorithm '((1 0 1) (1 0 1)) #'(lambda (c) (count 1 c))
		      :ngen 5 :pmut 0)
   '(1 0 1))
  "AND-OR search from a goal returns the empty plan; an empty or failed"
  "plan does not solve a dirty world; Suck on a clean square may soil it."
  ((and-or-graph-search (make-erratic-vacuum-problem
			 :initial-state '(A clean clean)))
   nil)
  ((and-or-plan-succeeds? (make-erratic-vacuum-problem) '(A dirty dirty) nil)
   nil)
  ((and-or-plan-succeeds? (make-erratic-vacuum-problem) '(A dirty dirty)
			  :failure)
   nil)
  ((nondeterministic-results (make-erratic-vacuum-problem) '(A clean clean)
			     'suck)
   '((A clean clean) (A dirty clean)))
  "Online agents that start at the goal stop at once; from State6 both"
  "reach State5."
  ((setq p (make-one-dim-state-space-problem :initial-state 'state5)))
  ((multiple-value-list (run-online-agent (make-online-dfs-agent-program p) p))
   '(state5 nil))
  ((multiple-value-list (run-online-agent (make-lrta*-agent-program p) p))
   '(state5 nil))
  ((online-actions p 'nowhere) nil)
  ((setq p (make-one-dim-state-space-problem :initial-state 'state6)))
  ((run-online-agent (make-online-dfs-agent-program p) p) 'state5)
  ((run-online-agent (make-lrta*-agent-program p) p) 'state5)
  "Ties: on a diamond of unit roads both routes cost 2, and uniform-cost and"
  "best-first search return one of them."
  ((setq diamond (make-route-finding-problem
		  :initial-state 'A :goal 'D
		  :map '((A (0 0) ((B . 1) (C . 1))) (B (1 1) ((A . 1) (D . 1)))
			 (C (1 -1) ((A . 1) (D . 1))) (D (2 0) ((B . 1) (C . 1)))))))
  ((let ((node (uniform-cost-search diamond)))
     (list (node-g-cost node) (solution-actions node)))
   (and (= (first *) 2) (member (second *) '((B D) (C D)) :test #'equal)))
  ((let ((node (best-first-search diamond #'node-g-cost)))
     (list (node-g-cost node) (solution-actions node)))
   (and (= (first *) 2) (member (second *) '((B D) (C D)) :test #'equal)))
  "A problem-solving agent whose problem has no solution does nothing; an"
  "8-puzzle with two tiles swapped cannot be solved; one queen, and a tour"
  "of one city, are solved at once."
  ((let ((env (problem->environment
	       (make-online-graph-problem :initial-state 'a :goal 'b
					  :graph '((a))))))
     (setf (environment-stream env) nil)
     (run-environment env)
     (environment-state env))
   'a)
  ((8-puzzle-solvable? (8-puzzle-state 2 1 3 8 0 4 7 6 5)) nil)
  ((8-puzzle-solvable? *8-puzzle-goal*) t)
  ((loop repeat 10 always (8-puzzle-solvable? (random-8-puzzle-state))) t)
  ((node-depth (A*-search (make-nqueens-problem :n 1))) 1)
  ((let ((node (A*-search (make-tsp-problem :map '((A (0 0) ()))))))
     (list (solution-actions node) (node-g-cost node)))
   '(nil 0))
  "Hill climbing from the peak, or on a plateau, does not move; local beam"
  "search from the peak stays there; random restart with no restart finds"
  "nothing; a population that is already fit enough is returned."
  ((multiple-value-list
    (hill-climbing-search (make-peak-finding-problem :initial-state '(2 2)
						     :grid edge-grid)))
   (and (null (first *)) (equal (node-state (second *)) '(2 2))))
  ((node-state (nth-value 1 (hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid '((1 1) (1 1))))))
   '(0 0))
  ((node-state (nth-value 1 (local-beam-search
			     (make-peak-finding-problem :initial-state '(2 2)
							:grid edge-grid))))
   '(2 2))
  ((random-restart-search #'(lambda ()
			      (make-peak-finding-problem :initial-state '(0 0)
							 :grid edge-grid))
			  0)
   nil)
  ((genetic-algorithm '((1 1) (1 1)) #'(lambda (c) (count 1 c))
		      :f-thres 2 :pmut 0)
   '(1 1))
  "Stochastic and first-choice hill climbing on a single cell stay there."
  ((node-state (nth-value 1 (stochastic-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid '((5))))))
   '(0 0))
  ((node-state (nth-value 1 (first-choice-hill-climbing-search
			     (make-peak-finding-problem :initial-state '(0 0)
							:grid '((5))))))
   '(0 0))
  "AND-OR search fails when the only action never leaves the start; an"
  "online DFS agent with no goal explores and stops where it started."
  ((progn
     (defstructure (stay-problem (:include nondeterministic-problem)))
     (defmethod nondeterministic-actions ((problem stay-problem) state)
       (declare-ignore state)
       '(stay))
     (defmethod nondeterministic-results ((problem stay-problem) state action)
       (declare-ignore action)
       (list state))
     (and-or-graph-search (make-stay-problem :initial-state 'a :goal 'z)))
   :failure)
  ((setq nogoal (make-online-graph-problem
		 :initial-state 'a :goal 'z
		 :graph '((a (right . b)) (b (left . a))))))
  ((multiple-value-list
    (run-online-agent (make-online-dfs-agent-program nogoal) nogoal))
   '(a (right left right left)))

  "Edge cases: games.  A full board is a draw with no legal move; with one"
  "square left every algorithm plays it; on a 1x1 board X wins at once."
  ((setq ttt (make-ttt-game)))
  ((setq full (make-game-state
	       :board (make-array '(3 3) :initial-contents
				  '((X O X) (X O O) (O X X)))
	       :players '(O X))))
  ((game-over? ttt full) 'draw)
  ((legal-moves ttt full) nil)
  ((pick-random-move full ttt) 'nothing)
  ((setq last-square (make-game-state
		      :board (make-array '(3 3) :initial-contents
					 '((X O X) (X O O) (O X -)))
		      :players '(X O))))
  ((minimax-decision last-square ttt) '(2 2))
  ((alpha-beta-decision last-square ttt #'ttt-eval) '(2 2))
  ((alpha-beta-cutoff-decision last-square ttt #'ttt-eval 1) '(2 2))
  ((iterative-deepening-alpha-beta-decision last-square ttt #'ttt-eval
					    :max-depth 1)
   '(2 2))
  ((monte-carlo-tree-search last-square ttt 10) '(2 2))
  ((let* ((g (make-ttt-game :n 1))
	  (s (make-move g (game-initial-state g) '(0 0))))
     (list (game-over? g s) (getf (game-state-scores s) 'X)
	   (getf (game-state-scores s) 'O)))
   '(win 1 -1))
  ((agent-score (agent-with-name 'X (run-game (make-ttt-game :n 1)))) 1)
  "At a terminal state there is no move to choose; with every move tied"
  "(no one can win on a 2x2 board with k = 3) the first legal move is"
  "chosen; a game that starts over is played for one step only."
  ((list (minimax-decision full ttt) (alpha-beta-decision full ttt #'ttt-eval)
	 (alpha-beta-cutoff-decision full ttt #'ttt-eval 1)
	 (iterative-deepening-alpha-beta-decision full ttt #'ttt-eval
						  :max-depth 1)
	 (monte-carlo-tree-search full ttt 10))
   '(nil nil nil nil nil))
  ((let* ((g (make-ttt-game :n 2 :k 3)) (s (game-initial-state g)))
     (list (minimax-decision s g) (alpha-beta-decision s g #'ttt-eval)
	   (first (legal-moves g s))))
   (every #'(lambda (move) (equal move (third *))) *))
  ((let ((env (run-game (make-ttt-game :n 0)
			:agents '(random-game-agent random-game-agent))))
     (list (environment-step env) (mapcar #'agent-score (environment-agents env))))
   '(1 (0 0)))
  "Depth 0: alpha-beta with a cutoff evaluates the moves at once, iterative"
  "deepening does no iteration, and MCTS with no playout takes the first"
  "legal move; a random player with one legal move plays it."
  ((alpha-beta-cutoff-decision last-square ttt #'ttt-eval 0) '(2 2))
  ((iterative-deepening-alpha-beta-decision last-square ttt #'ttt-eval
					    :max-depth 0)
   nil)
  ((monte-carlo-tree-search last-square ttt 0) '(2 2))
  ((monte-carlo-tree-search (game-initial-state ttt) ttt 0)
   (equal * (first (legal-moves ttt (game-initial-state ttt)))))
  ((pick-random-move last-square ttt) '(2 2))
  ((expectiminimax-decision (make-chance-game-tree
			     :root 'a :nodes '((a max (x . 3)))))
   'x)
  "A terminal root, a certain chance node, ties (the first action wins)"
  "and named terminals in expectiminimax:"
  ((expectiminimax-value (make-chance-game-tree :root 7) 7) 7)
  ((expectiminimax-value (make-chance-game-tree :root 'a
						:nodes '((a chance (1 . 7))))
			 'a)
   7)
  ((expectiminimax-decision (make-chance-game-tree
			     :root 'a :nodes '((a max (x . 3) (y . 3)))))
   'x)
  ((expectiminimax-decision (make-chance-game-tree
			     :root 'a :nodes '((a max (x . win) (y . lose)))
			     :utilities '((win . 1) (lose . -1))))
   'x)

  "Edge cases: CSPs with a single variable, an empty domain, one color,"
  "1 to 3 queens, a forward-checking wipe-out and a solved Sudoku."
  ((backtracking-search (make-csp :domains '((A 1 2)))) '((A . 1)))
  ((min-conflicts (make-csp :domains '((A 1 2))) :max-steps 1)
   (member * '(((A . 1)) ((A . 2))) :test #'equal))
  ((tree-csp-solver (make-csp :domains '((A 1 2)))) '((A . 1)))
  ((ac-3 (make-csp :domains '((A 1 2)))) t)
  ((ac-3b (make-csp :domains '((A 1 2)))) t)
  ((ac-4 (make-csp :domains '((A 1 2)))) t)
  ((backtracking-search (make-csp :domains '((A) (B 1)))) nil)
  ((tree-csp-solver (make-csp :domains '((A)))) nil)
  ((backtracking-search (make-map-coloring-csp '(R) "T: ")) '((T . R)))
  ((backtracking-search (make-map-coloring-csp '(R) "A: B")) nil)
  ((ac-3 (make-map-coloring-csp '(R) "A: B")) nil)
  ((backtracking-search (make-queens-csp 1)) '((0 . 0)))
  ((backtracking-search (make-queens-csp 2)) nil)
  ((backtracking-search (make-queens-csp 3)) nil)
  ((setq fc-csp (make-csp :domains '((A R) (B R))
			  :neighbors (parse-neighbors "A: B")
			  :constraint-fn #'different-values-constraint)))
  ((progn (csp-support-pruning fc-csp)
	  (forward-checking fc-csp 'A 'R (make-csp-assignment)
			    (make-csp-removals)))
   nil)
  ((setq csp (make-australia-csp)))
  ((mrv (make-csp-assignment) csp) (member * (csp-variables csp)))
  ((lcv 'SA (make-csp-assignment) csp)
   (and (= (length *) 3) (subsetp '(R G B) *)))
  ((setq solved-sudoku
	 "483921657967345821251876493548132976729564138136798245372689514814253769695417382"))
  ((ac-3 (make-sudoku-csp solved-sudoku)) t)
  ((sudoku-solution-string (backtracking-search (make-sudoku-csp solved-sudoku)))
   (equal * solved-sudoku))
  ((two-two-four-solution? '((T . 1) (W . 1) (O . 1) (F . 1) (U . 1) (R . 1)))
   nil)
  "N-ary CSPs: an unsatisfiable unary constraint, a CSP with no constraint,"
  "the GAC heuristics, and crosswords with and without a fitting word."
  ((setq bad-ncsp (make-nary-csp
		   :domains '((a 1 2))
		   :constraints (list (make-nary-constraint
				       :scope '(a)
				       :condition (is-constraint 3))))))
  ((ac-solver bad-ncsp) nil)
  ((ac-search-solver bad-ncsp) nil)
  ((gac bad-ncsp) nil)
  ((ac-solver (make-nary-csp :domains '((a 1)))) '((a . 1)))
  ((let* ((c1 (make-nary-constraint :scope '(a b)))
	  (c2 (make-nary-constraint :scope '(b)))
	  (arcs (list (cons 'a c1) (cons 'b c2))))
     (and (eq (no-heuristic arcs) (first arcs))
	  (eq (sat-up arcs) (second arcs))))
   t)
  ((ac-solver (make-crossword-csp '("___") '("cat")))
   '(("p0_0" . #\c) ("p1_0" . #\a) ("p2_0" . #\t)))
  ((ac-solver (make-crossword-csp '("___") '("at"))) nil)
  "Empty domains wipe out arc consistency; a CSP with no variables has the"
  "empty assignment (which is also nil); one variable gets its value."
  ((setq empty-dom #'(lambda ()
			(make-csp :domains '((A) (B 1))
				  :neighbors (parse-neighbors "A: B")
				  :constraint-fn #'different-values-constraint))))
  ((ac-3 (funcall empty-dom)) nil)
  ((ac-3b (funcall empty-dom)) nil)
  ((ac-4 (funcall empty-dom)) nil)
  ((backtracking-search (make-csp :domains nil)) nil)
  ((setq one-var (make-csp :domains '((A 1 2)))))
  ((progn (csp-support-pruning one-var)
	  (forward-checking one-var 'A 1 (make-csp-assignment) (make-csp-removals)))
   t)
  ((progn (csp-support-pruning one-var)
	  (mac one-var 'A 1 (make-csp-assignment) (make-csp-removals)))
   t)
  ((backtracking-search one-var :inference #'forward-checking) '((A . 1)))
  ((backtracking-search one-var :inference #'mac) '((A . 1)))
  ((mrv (make-csp-assignment) one-var) 'A)
  ((lcv 'A (make-csp-assignment) (make-csp :domains '((A 1 2)))) '(1 2))
  ((lcv 'SA (make-csp-assignment) (make-australia-csp)) '(R G B))
  "Min-conflicts with no step fails even on a solved Sudoku, which one step"
  "keeps [Fig. 6.9]; an unsolvable Sudoku and a one-color chain have no"
  "solution."
  ((min-conflicts (make-sudoku-csp solved-sudoku) :max-steps 0) nil)
  ((sudoku-solution-string (min-conflicts (make-sudoku-csp solved-sudoku)
					  :max-steps 1))
   (equal * solved-sudoku))
  ((setq bad-sudoku (concatenate 'string "11" (subseq solved-sudoku 2))))
  ((ac-3 (make-sudoku-csp bad-sudoku)) nil)
  ((backtracking-search (make-sudoku-csp bad-sudoku)) nil)
  ((tree-csp-solver (make-map-coloring-csp '(R) "A: B")) nil)
  "Ties of the arc heuristics keep the order of the arcs."
  ((let ((csp (make-csp :domains '((A 1 2) (B 1 2))
			:neighbors (parse-neighbors "A: B")
			:constraint-fn #'different-values-constraint)))
     (csp-support-pruning csp)
     (list (no-arc-heuristic csp '((A . B) (B . A)))
	   (dom-j-up csp '((A . B) (B . A)))))
   '((A . B) (A . B)))
  ((let* ((c1 (make-nary-constraint :scope '(a b)))
	  (c2 (make-nary-constraint :scope '(b c)))
	  (arcs (list (cons 'a c1) (cons 'b c2))))
     (list (eq (sat-up arcs) (first arcs)) (eq (no-heuristic arcs) (first arcs))))
   '(t t))
  "N-ary CSPs with no variable, an empty domain or a single value; a domain"
  "of one value splits into nothing and itself."
  ((ac-solver (make-nary-csp :domains nil)) nil)
  ((ac-search-solver (make-nary-csp :domains nil)) nil)
  ((ac-solver (make-nary-csp :domains '((a)))) nil)
  ((ac-search-solver (make-nary-csp :domains '((a)))) nil)
  ((ac-solver (make-nary-csp :domains '((a 7)))) '((a . 7)))
  ((ac-search-solver (make-nary-csp :domains '((a 7)))) '((a . 7)))
  ((multiple-value-list (partition-domain '(1))) '(nil (1)))
  "Kakuro: a single cell takes the sum of its clue, unless no digit fits."
  ((ac-solver (make-kakuro-csp '((* (3 nil)) ((nil 3) _)))) '(("X0101" . 3)))
  ((ac-solver (make-kakuro-csp '((* (4 nil)) ((nil 3) _)))) nil)
  "A grid with no cell has no value to climb on, so the search signals an"
  "error instead of returning a node."
  ((handler-case (hill-climbing-search
		  (make-peak-finding-problem :initial-state '(0 0) :grid nil))
     (error () :error))
   :error)

  "The polygon world of exercise 4.12: the geometry of a square obstacle,"
  "a move stopped by it, and the reward and teleport at the goal."
  ((setq psquare '((1 1) (3 1) (3 3) (1 3))))
  ((setq psquare-d (mapcar #'polygon-point psquare)))
  ((list (polygon-contains-p psquare-d '(2d0 2d0))
	 (polygon-contains-p psquare-d '(1d0 2d0))
	 (polygon-contains-p psquare-d '(4d0 2d0)))
   '(t nil nil))
  ((polygon-entry psquare-d '(0d0 2d0) '(4d0 2d0)) (< (abs (- * 0.25d0)) 1d-6))
  ((polygon-entry psquare-d '(1d0 1d0) '(3d0 1d0)) nil)
  ((polygon-entry psquare-d '(0d0 0d0) '(1d0 1d0)) nil)
  ((setq pworld (make-polygon-world :polygons (list psquare) :goal '(4 2))))
  ((setf (polygon-world-location pworld) '(0d0 2d0)))
  ((sort (get-percept pworld nil) #'polygon-point<) '((1d0 -1d0) (1d0 1d0)))
  "(the random draws use a copy of the random state, so that the tests of"
  "the other systems see the same random numbers)"
  ((let ((*random-state* (make-random-state nil)))
     (polygon-world-execute pworld '(4 0))
     (list (polygon-world-location pworld) (polygon-world-score pworld)))
   (and (< (polygon-distance (first *) '(1d0 2d0)) 1d-6)
	(< (abs (- (second *) -1)) 1d-6)))
  ((let ((*random-state* (make-random-state nil)))
     (setf (polygon-world-location pworld) '(4d0 2d0))
     (polygon-world-execute pworld '(0 0))
     (list (polygon-world-goals-reached pworld) (polygon-world-score pworld)
	   (polygon-world-location pworld)))
   (and (= (first *) 1) (< (abs (- (second *) 999)) 1d-6)
	(not (equal (third *) '(4d0 2d0)))
	(not (polygon-contains-p psquare-d (third *)))))
  "The shortest path around the square, and the agent localising itself."
  ((setq pnav (make-polygon-navigation-problem '(0 2) '(4 2) (list psquare))))
  ((mapcar #'car (successors pnav '(0d0 2d0)))
   (and (not (member '(4d0 2d0) * :test #'equal))
	(member '(1d0 1d0) * :test #'equal)))
  ((node-g-cost (A*-search pnav))
   (< (abs (- * (+ (* 2 (sqrt 2d0)) 2))) 1d-9))
  ((setq pagent (make-polygon-navigation-agent :polygons (list psquare)
					       :goal '(4 2))))
  ((funcall (agent-program pagent) '((1d0 -1d0) (1d0 1d0)))
   (and (equal (polygon-navigation-agent-estimate pagent) '(0d0 2d0))
	(some #'(lambda (a) (< (polygon-distance * a) 1d-9))
	      '((1d0 -1d0) (1d0 1d0)))))

  "The sliding manipulators of exercises 25.3 and 25.4."
  ((setq sliding (make-sliding-manipulators-problem '(-1/2 7) '(-1/2 -7))))
  ((list (sliding-manipulators-free-p '(0 2))
	 (sliding-manipulators-free-p '(3/2 -3/2)))
   '(t nil))
  ((list (sliding-manipulators-distance-squared '(-1/2 7))
	 (sliding-manipulators-distance-squared '(5 6)))
   '(25 25))
  ((h-cost sliding '(0 2)) (= * infinity))
  ((h-cost sliding '(-1/2 -7)) (= * 1/25))
  ((mapcar #'car (successors sliding '(-1/2 2)))
   (and (= (length *) 3)
	(subsetp '((-1/2 0) (0 1/2) (1/2 0)) * :test #'equal)))
  ((mapcar #'car (successors sliding '(10 10)))
   (and (= (length *) 2)
	(subsetp '((-1/2 0) (0 -1/2)) * :test #'equal)))

  "TD self-play on tic-tac-toe: the features of two positions, counted by"
  "hand (X in the centre and in a corner, O in the opposite corner), and a"
  "short training run."
  ((setq td-game (make-ttt-game)
	 td-start (game-initial-state td-game)))
  ((ttt-linear-features
    (make-move td-game (make-move td-game (make-move td-game td-start '(1 1))
				  '(0 0))
	       '(2 2)))
   '(5 2 1 0 0 0 0 0))
  ((setq td-pair (make-move td-game (make-move td-game (make-move td-game td-start
								  '(1 1))
					       '(0 0))
			    '(2 1))))
  "A pair of X, with O to move:"
  ((nth 6 (ttt-linear-features td-pair)) 1)
  ((setq td-weights (td-self-play td-game #'ttt-linear-features :episodes 20)))
  ((length td-weights) 8)
  ((funcall (linear-evaluation-player td-weights #'ttt-linear-features)
	    td-game td-pair)
   (member * (legal-moves td-game td-pair) :test #'equal))
  ((funcall (linear-evaluation-player td-weights #'ttt-linear-features 2)
	    td-game td-pair)
   (member * (legal-moves td-game td-pair) :test #'equal))
  ((linear-evaluation td-game td-weights #'ttt-linear-features td-pair)
   (numberp *))
  "A finished game is worth its true utility for X."
  ((let ((s td-start))
     (dolist (move '((0 0) (0 1) (1 0) (1 1) (2 0)) s)
       (setf s (make-move td-game s move)))
     (linear-evaluation td-game td-weights #'ttt-linear-features s))
   1)
  )
