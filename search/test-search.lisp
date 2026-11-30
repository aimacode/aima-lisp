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
  )
