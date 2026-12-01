;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch05.lisp

;;;; Tests of the exercises of chapter 5

;;; Playing against an opponent that moves at random

(defun ch05-play-vs-random (game state max-player choose-max)
  "Play GAME from STATE to the end: MAX-PLAYER moves with CHOOSE-MAX (a
  function of the state), every other player moves at random.  Return the
  final score of MAX-PLAYER."
  (loop until (game-over? game state)
	do (setf state (make-move game state
				  (if (eq (current-player state) max-player)
				      (funcall choose-max state)
				    (random-element (legal-moves game state))))))
  (getf (game-state-scores state) max-player 0))

(defun ch05-fig-5-2-tree ()
  "The two-ply game of [Fig. 5.2] as an explicit tree."
  (make-chance-game-tree
   :root 'A
   :nodes '((A max (a1 . B) (a2 . C) (a3 . D))
	    (B min (b1 . 3) (b2 . 12) (b3 . 8))
	    (C min (c1 . 2) (c2 . 4) (c3 . 6))
	    (D min (d1 . 14) (d2 . 5) (d3 . 2)))))

(defun ch05-play-tree-vs-random (tree)
  "Walk down TREE: MAX takes the expectiminimax (here minimax) decision,
  MIN a random branch.  Return the utility of the leaf reached."
  (let ((node (chance-game-tree-root tree)))
    (loop
     (let ((entry (cdr (assoc node (chance-game-tree-nodes tree)
			      :test #'equal))))
       (when (null entry)
	 (return (expectiminimax-value tree node)))
       (setf node
	     (ecase (first entry)
	       (max (cdr (assoc (expectiminimax-decision tree node)
				(rest entry) :test #'equal)))
	       (min (cdr (random-element (rest entry))))))))))

;;; A linear evaluation function for tic-tac-toe

(defun ch05-lines (n)
  "The rows, columns and diagonals of an NxN board, as lists of squares."
  (append (loop for x below n collect (loop for y below n collect (list x y)))
	  (loop for y below n collect (loop for x below n collect (list x y)))
	  (list (loop for i below n collect (list i i))
		(loop for i below n collect (list i (- n 1 i))))))

(defun ch05-linear-eval-for (board player opponent)
  "3 X2 + X1 - (3 O2 + O1), where Xn (On) is the number of lines with n
  marks of PLAYER (OPPONENT) and none of the other."
  (let ((score 0))
    (dolist (line (ch05-lines (array-dimension board 0)) score)
      (let ((mine (count-if #'(lambda (sq)
				(eq (aref board (first sq) (second sq))
				    player))
			    line))
	    (theirs (count-if #'(lambda (sq)
				  (eq (aref board (first sq) (second sq))
				      opponent))
			      line)))
	(cond ((and (> mine 0) (= theirs 0))
	       (incf score (case mine (1 1) (2 3) (t 0))))
	      ((and (> theirs 0) (= mine 0))
	       (decf score (case theirs (1 1) (2 3) (t 0)))))))))

(defun ch05-linear-eval (state)
  "The linear evaluation for each player, in the order of the players."
  (let ((players (game-state-players state)))
    (mapcar #'(lambda (p)
		(ch05-linear-eval-for (game-state-board state) p
				      (find p players :test-not #'eq)))
	    players)))

(defun ch05-cutoff-move-values (state game eval-fn depth)
  "The value, for the player to move, of each move of STATE according to
  minimax with a cutoff at DEPTH plies."
  (mapcar #'(lambda (a+s)
	      (cons (car a+s)
		    (first (right-rotate
			    (minimax-cutoff-value (cdr a+s) game eval-fn
						  (- depth 1))))))
	  (game-successors state game)))

;;; Counting games and nodes

(defun ch05-count-games (game state)
  "The number of complete games from STATE, by expanding the game tree."
  (if (game-over? game state)
      1
    (loop for move in (legal-moves game state)
	  sum (ch05-count-games game (make-move game state move)))))

(defun ch05-won? (board player)
  "Does PLAYER hold a line of the 3x3 BOARD, a vector of 9 squares?"
  (some #'(lambda (line)
	    (every #'(lambda (sq) (eq (aref board (+ (* 3 (first sq))
						      (second sq)))
				      player))
		   line))
	(ch05-lines 3)))

(defun ch05-count-games-directly (board player)
  "The number of complete tic-tac-toe games from BOARD (a vector of 9,
  nil for an empty square) with PLAYER to move, counted without the game
  code of the library."
  (loop for i below 9
	when (null (aref board i))
	sum (progn
	      (setf (aref board i) player)
	      (prog1 (if (or (ch05-won? board player) (notany #'null board))
			 1
		       (ch05-count-games-directly board
						  (if (eq player 'X) 'O 'X)))
		(setf (aref board i) nil)))))

(defun ch05-count-nodes (game state)
  "The number of nodes of the game tree below and including STATE."
  (if (game-over? game state)
      1
    (+ 1 (loop for move in (legal-moves game state)
	       sum (ch05-count-nodes game (make-move game state move))))))

(defun ch05-factorial (n)
  (if (<= n 1) 1 (* n (ch05-factorial (- n 1)))))

(defun ch05-nodes-formula (n)
  "The sum over k from 0 to N of N!/(N-k)!."
  (loop for k from 0 to n
	sum (/ (ch05-factorial n) (ch05-factorial (- n k)))))

;;; Chance trees

(defun ch05-small-tree-value (leaves)
  "The expectiminimax value of MAKE-SMALL-CHANCE-GAME-TREE with LEAVES,
  computed directly from its shape: MAX over two chance nodes that reach,
  with probabilities 0.9 and 0.1, a MIN node over two leaves."
  (let ((mins (loop for (x y) on leaves by #'cddr collect (min x y))))
    (max (+ (* 0.9 (first mins)) (* 0.1 (second mins)))
	 (+ (* 0.9 (third mins)) (* 0.1 (fourth mins))))))

(defun ch05-pruned-value (tree node alpha beta lo hi)
  "The expectiminimax value of NODE with alpha-beta pruning, also at the
  chance nodes thanks to the bounds LO and HI on the leaves.  The value is
  exact when it lies inside (ALPHA, BETA), and otherwise on the same side
  of the window."
  (let ((entry (cdr (assoc node (chance-game-tree-nodes tree) :test #'equal))))
    (if (null entry)
	(expectiminimax-value tree node)
      (let ((branches (rest entry)))
	(ecase (first entry)
	  (max (let ((v lo))
		 (dolist (b branches v)
		   (setf v (max v (ch05-pruned-value tree (cdr b) alpha beta
						     lo hi)))
		   (when (>= v beta) (return v))
		   (setf alpha (max alpha v)))))
	  (min (let ((v hi))
		 (dolist (b branches v)
		   (setf v (min v (ch05-pruned-value tree (cdr b) alpha beta
						     lo hi)))
		   (when (<= v alpha) (return v))
		   (setf beta (min beta v)))))
	  (chance (let ((sum 0) (rest-p 1))
		    (dolist (b branches sum)
		      (decf rest-p (car b))
		      (incf sum (* (car b) (ch05-pruned-value tree (cdr b)
							      lo hi lo hi)))
		      (when (<= (+ sum (* rest-p hi)) alpha)
			(return (+ sum (* rest-p hi))))
		      (when (>= (+ sum (* rest-p lo)) beta)
			(return (+ sum (* rest-p lo))))))))))))

(defun ch05-chance-tree (probs leaves)
  "MAX chooses among (length PROBS) actions; action i leads to a chance
  node that reaches, with probability p_i and 1 - p_i, a MIN node over two
  of the LEAVES (four leaves for each action)."
  (let ((nodes nil))
    (loop for i from 0
	  for p in probs
	  for (l1 l2 l3 l4) on leaves by #'(lambda (l) (nthcdr 4 l))
	  do (push (list (list 'c i) 'chance
			 (cons p (list 'm i 1)) (cons (- 1 p) (list 'm i 2)))
		   nodes)
	     (push (list (list 'm i 1) 'min (cons 'l l1) (cons 'r l2)) nodes)
	     (push (list (list 'm i 2) 'min (cons 'l l3) (cons 'r l4)) nodes))
    (push (list* 'root 'max (loop for i below (length probs)
				  collect (cons i (list 'c i))))
	  nodes)
    (make-chance-game-tree :root 'root :nodes nodes)))

(defun ch05-affine-invariance? (trials)
  "On TRIALS random chance trees, does mapping every leaf x to a x + b,
  with a > 0, leave the expectiminimax decision unchanged?  Rational
  numbers keep the arithmetic exact."
  (loop repeat trials
	always (let* ((n (+ 2 (random 3)))
		      (probs (loop repeat n collect (/ (+ 1 (random 9)) 10)))
		      (leaves (loop repeat (* 4 n)
				    collect (random-integer -20 20)))
		      (a (/ (+ 1 (random 9)) (+ 1 (random 3))))
		      (b (random-integer -50 50)))
		 (equal (expectiminimax-decision (ch05-chance-tree probs leaves))
			(expectiminimax-decision
			 (ch05-chance-tree probs
					   (mapcar #'(lambda (x) (+ (* a x) b))
						   leaves)))))))

;;; Pursuit-evasion on a map

(defstructure (ch05-pursuit-game (:include game)
				 (:constructor create-ch05-pursuit-game))
  "Pursuit-evasion on an undirected map with unit costs: the pursuer P
  moves first, and the game ends when P and the evader E meet, worth minus
  the number of moves made to P, or after MAX-DEPTH moves, worth
  -(MAX-DEPTH + 1) to P.  The board is the list (p e depth)."
  (edges nil)
  (max-depth 0))

(defun ch05-make-pursuit-game (edges p e max-depth)
  (create-ch05-pursuit-game
   :edges edges :max-depth max-depth
   :best (+ max-depth 2) :worst (- (+ max-depth 2))
   :initial-state (make-game-state :board (list p e 0) :players '(P E)
				   :scores '(P 0 E 0))))

(defmethod legal-moves ((game ch05-pursuit-game) state)
  (let ((here (if (eq (current-player state) 'P)
		  (first (game-state-board state))
		(second (game-state-board state)))))
    (loop for (a b) in (ch05-pursuit-game-edges game)
	  when (eq a here) collect b
	  when (eq b here) collect a)))

(defmethod make-move ((game ch05-pursuit-game) state move)
  (destructuring-bind (p e depth) (game-state-board state)
    (make-game-state
     :board (if (eq (current-player state) 'P)
		(list move e (+ depth 1))
	      (list p move (+ depth 1)))
     :players (left-rotate (game-state-players state))
     :scores (copy-list (game-state-scores state))
     :previous-move move)))

(defmethod game-over? ((game ch05-pursuit-game) state)
  (destructuring-bind (p e depth) (game-state-board state)
    (let ((max-depth (ch05-pursuit-game-max-depth game)))
      (when (or (eq p e) (>= depth max-depth))
	(let ((u (if (eq p e) (- depth) (- (+ max-depth 1)))))
	  (setf (game-state-scores state) (list 'P u 'E (- u))))
	t))))

(defun ch05-value (game state player)
  "The exact minimax value of STATE for PLAYER, in a two-player game,
  searching to the end of the game."
  (if (game-over? game state)
      (getf (game-state-scores state) player 0)
    (let ((values (mapcar #'(lambda (move)
			      (ch05-value game (make-move game state move)
					  player))
			  (legal-moves game state))))
      (if (eq (current-player state) player)
	  (reduce #'max values)
	(reduce #'min values)))))

(defun ch05-no-eval (state)
  "An evaluation function for searches that always reach the end."
  (declare (ignore state))
  (list 0 0))

(defun ch05-decisions-optimal? (game)
  "Do minimax, alpha-beta and alpha-beta with a cutoff beyond the end of
  GAME all choose, at the start, a move that keeps the minimax value?"
  (let* ((s (game-initial-state game))
	 (player (current-player s))
	 (root (ch05-value game s player))
	 (depth (+ 2 (ch05-pursuit-game-max-depth game))))
    (every #'(lambda (move)
	       (= root (ch05-value game (make-move game s move) player)))
	   (list (minimax-decision s game)
		 (alpha-beta-decision s game #'ch05-no-eval depth)
		 (alpha-beta-cutoff-decision s game #'ch05-no-eval depth)))))

;;; The line game, a game with loops

(defstructure (ch05-line-game (:include game)
			      (:constructor create-ch05-line-game))
  "A game on the squares 1..N: A starts on 1 and B on N, and in turn each
  moves its token to an adjacent free square or jumps over the other token.
  A reaching N wins (+1 to A), B reaching 1 wins (-1 to A).  The board is
  the list (a b)."
  (n 3))

(defun ch05-make-line-game (n)
  (create-ch05-line-game
   :n n
   :initial-state (make-game-state :board (list 1 n) :players '(A B)
				   :scores '(A 0 B 0))))

(defmethod legal-moves ((game ch05-line-game) state)
  (destructuring-bind (a b) (game-state-board state)
    (let ((me (if (eq (current-player state) 'A) a b))
	  (other (if (eq (current-player state) 'A) b a))
	  (moves nil))
      (dolist (d '(-1 1) (nreverse moves))
	(let ((to (+ me d)))
	  (when (= to other) (incf to d))
	  (when (<= 1 to (ch05-line-game-n game))
	    (push to moves)))))))

(defmethod make-move ((game ch05-line-game) state move)
  (destructuring-bind (a b) (game-state-board state)
    (make-game-state
     :board (if (eq (current-player state) 'A) (list move b) (list a move))
     :players (left-rotate (game-state-players state))
     :scores (copy-list (game-state-scores state))
     :previous-move move)))

(defmethod game-over? ((game ch05-line-game) state)
  (destructuring-bind (a b) (game-state-board state)
    (when (or (= a (ch05-line-game-n game)) (= b 1))
      (let ((u (if (= a (ch05-line-game-n game)) 1 -1)))
	(setf (game-state-scores state) (list 'A u 'B (- u))))
      t)))

(defun ch05-state-key (state)
  (list (game-state-board state) (current-player state)))

(defun ch05-loop-aware-value (game player)
  "The value for PLAYER of the start of a two-player win/lose GAME that
  may loop, by retrograde analysis of the reachable states: a state is won
  for the player to move when some move reaches a state won for it, and
  lost when every move reaches a lost one; the states never decided this
  way are draws by endless play, worth 0."
  (let ((states (make-hash-table :test #'equal))
	(value (make-hash-table :test #'equal))
	(stack (list (game-initial-state game)))
	(changed t))
    (loop while stack
	  do (let* ((s (pop stack))
		    (key (ch05-state-key s)))
	       (unless (gethash key states)
		 (setf (gethash key states) s)
		 (if (game-over? game s)
		     (setf (gethash key value)
			   (getf (game-state-scores s) player))
		   (dolist (move (legal-moves game s))
		     (push (make-move game s move) stack))))))
    (loop while changed
	  do (setf changed nil)
	     (maphash
	      #'(lambda (key s)
		  (unless (nth-value 1 (gethash key value))
		    (let ((vs (mapcar #'(lambda (move)
					  (gethash (ch05-state-key
						    (make-move game s move))
						   value))
				      (legal-moves game s)))
			  (good (if (eq (current-player s) player) 1 -1)))
		      (cond ((member good vs)
			     (setf (gethash key value) good
				   changed t))
			    ((every #'(lambda (v) (eql v (- good))) vs)
			     (setf (gethash key value) (- good)
				   changed t))))))
	      states))
    (gethash (ch05-state-key (game-initial-state game)) value 0)))

;;; Alpha-beta with a cutoff and the order of the moves

(defstructure (ch05-reversed-ttt-game
	       (:include ttt-game)
	       (:constructor create-ch05-reversed-ttt-game))
  "Tic-tac-toe whose legal moves come in the reverse order.")

(defmethod legal-moves ((game ch05-reversed-ttt-game) state)
  (reverse (call-next-method)))

(defun ch05-ttt-position (n k moves)
  "An NxN tic-tac-toe game with K in a row, the same game with the moves
  in reverse order, and the state after MOVES from the start."
  (let* ((game (make-ttt-game :n n :k k))
	 (reversed (create-ch05-reversed-ttt-game
		    :n n :k k :initial-state (game-initial-state game)))
	 (state (game-initial-state game)))
    (dolist (move moves)
      (setf state (make-move game state move)))
    (list game reversed state)))

(defun ch05-positional-eval (state)
  "Each mark is worth (7x + 3y) mod 5 to its owner and as much against the
  other player; the values of the players, in the order of the players."
  (let ((board (game-state-board state)))
    (mapcar #'(lambda (player)
		(let ((e 0))
		  (dotimes (x (array-dimension board 0) e)
		    (dotimes (y (array-dimension board 1))
		      (let ((mark (aref board x y)))
			(unless (eq mark '-)
			  (incf e (* (mod (+ (* 7 x) (* 3 y)) 5)
				     (if (eq mark player) 1 -1)))))))))
	    (game-state-players state))))

(defun ch05-cutoff-value (game state player eval-fn depth)
  "The minimax value of STATE for PLAYER, searching DEPTH plies and then
  applying EVAL-FN, without pruning."
  (cond ((game-over? game state)
	 (getf (game-state-scores state) player 0))
	((<= depth 0)
	 (elt (funcall eval-fn state)
	      (position player (game-state-players state))))
	(t (let ((values (mapcar #'(lambda (move)
				     (ch05-cutoff-value
				      game (make-move game state move)
				      player eval-fn (- depth 1)))
				 (legal-moves game state))))
	     (if (eq (current-player state) player)
		 (reduce #'max values)
	       (reduce #'min values))))))

(defun ch05-cutoff-move-optimal? (position depth)
  "Does alpha-beta with a cutoff at DEPTH choose, in both move orders, a
  move whose depth-limited minimax value is that of the root?"
  (destructuring-bind (game reversed state) position
    (let* ((player (current-player state))
	   (value #'(lambda (move)
		      (ch05-cutoff-value game (make-move game state move)
					 player #'ch05-positional-eval
					 (- depth 1))))
	   (root (reduce #'max (mapcar value (legal-moves game state)))))
      (every #'(lambda (g)
		 (= root (funcall value (alpha-beta-cutoff-decision
					 state g #'ch05-positional-eval
					 depth))))
	     (list game reversed)))))

;;; *-alpha-beta (Ballard's Star1) on chance trees

(defvar *ch05-leaves* 0
  "The number of leaves evaluated by CH05-STAR1.")

(defun ch05-star1 (tree node alpha beta lo hi)
  "The expectiminimax value of NODE with alpha-beta pruning carried through
  the chance nodes thanks to the bounds LO and HI on the leaves (Star1).
  Every leaf evaluated is counted in *CH05-LEAVES*."
  (let ((entry (cdr (assoc node (chance-game-tree-nodes tree) :test #'equal))))
    (if (null entry)
	(progn (incf *ch05-leaves*)
	       (expectiminimax-value tree node))
      (let ((branches (rest entry)))
	(ecase (first entry)
	  (max (let ((v lo))
		 (dolist (b branches v)
		   (setf v (max v (ch05-star1 tree (cdr b) (max alpha v) beta
					      lo hi)))
		   (when (>= v beta) (return v)))))
	  (min (let ((v hi))
		 (dolist (b branches v)
		   (setf v (min v (ch05-star1 tree (cdr b) alpha (min beta v)
					      lo hi)))
		   (when (<= v alpha) (return v)))))
	  (chance (let ((a 0)
			(r (reduce #'+ branches :key #'car)))
		    (dolist (b branches a)
		      (let* ((p (car b))
			     (rest-p (- r p))
			     (low (max lo (/ (- alpha a (* rest-p hi)) p)))
			     (high (min hi (/ (- beta a (* rest-p lo)) p))))
			(setf r rest-p)
			(incf a (* p (ch05-star1 tree (cdr b) low high lo hi)))
			(when (<= (+ a (* r hi)) alpha)
			  (return (+ a (* r hi))))
			(when (>= (+ a (* r lo)) beta)
			  (return (+ a (* r lo)))))))))))))

(defun ch05-random-star-tree (&optional (b 3))
  "A random tree: MAX over B chance nodes over MIN nodes over B chance
  nodes over leaves in [-1, 1], with rational probabilities and leaves so
  that the arithmetic is exact.  The nodes are named (n i), so that no name
  is taken for a numeric leaf."
  (let ((nodes nil) (count 0))
    (labels ((new-name () (list 'n (incf count)))
	     (leaf () (/ (random-integer -100 100) 100))
	     (chance-node (make-child)
	       (let ((name (new-name))
		     (p (/ (+ 1 (random 9)) 10)))
		 (push (list name 'chance
			     (cons p (funcall make-child))
			     (cons (- 1 p) (funcall make-child)))
		       nodes)
		 name))
	     (min-node ()
	       (let ((name (new-name)))
		 (push (list* name 'min
			      (loop for i below b
				    collect (cons i (chance-node #'leaf))))
		       nodes)
		 name)))
      (let ((root (new-name)))
	(push (list* root 'max
		     (loop for i below b
			   collect (cons i (chance-node #'min-node))))
	      nodes)
	(make-chance-game-tree :root root :nodes nodes)))))

(defun ch05-star1-agrees? (tree)
  "Does Star1 with the leaf bounds [-1, 1] return the expectiminimax value
  of TREE, as it does with loose bounds, evaluating no more leaves?"
  (let* ((root (chance-game-tree-root tree))
	 (exact (expectiminimax-value tree root))
	 (loose (progn (setf *ch05-leaves* 0)
		       (ch05-star1 tree root -1000 1000 -1000 1000)))
	 (loose-leaves *ch05-leaves*)
	 (tight (progn (setf *ch05-leaves* 0)
		       (ch05-star1 tree root -1000 1000 -1 1))))
    (and (= exact loose) (= exact tight) (<= *ch05-leaves* loose-leaves))))

(deftest exercises-ch05
  "Test the exercises of chapter 5"

  ;; 5-Adversarial-Search/ex_3
  "ch05-ex03: in pursuit-evasion, minimax and alpha-beta choose moves that"
  "keep the minimax value, and on a map that is a tree P always catches E."
  ((setq ch05-cyclic (ch05-make-pursuit-game
		      '((a b) (b c) (c d) (d a) (b e) (e d)) 'b 'd 7)))
  ((setq ch05-path (ch05-make-pursuit-game '((a b) (b c) (c d) (c e))
					   'a 'd 9)))
  ((ch05-decisions-optimal? ch05-cyclic) t)
  ((ch05-decisions-optimal? ch05-path) t)
  ((ch05-value ch05-path (game-initial-state ch05-path) 'P)
   (> * (- (+ 9 1))))

  ;; 5-Adversarial-Search/ex_7
  "ch05-ex07: against MIN playing at random, MAX playing minimax gets at"
  "least the minimax value of the root, in tic-tac-toe and in [Fig. 5.2]."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 5)) t))
  ((setq ch05-ttt (make-ttt-game)))
  ((setq ch05-start (game-initial-state ch05-ttt)))
  ((setq ch05-root-value (first (minimax-value ch05-start ch05-ttt)))
   (numberp *))
  ((setq ch05-first-move (minimax-decision ch05-start ch05-ttt)) *)
  ((loop repeat 4
	 collect (ch05-play-vs-random
		  ch05-ttt ch05-start 'X
		  #'(lambda (s) (if (eq s ch05-start)
				    ch05-first-move
				  (minimax-decision s ch05-ttt)))))
   (every #'(lambda (score) (>= score ch05-root-value)) *))
  ((setq ch05-tree (ch05-fig-5-2-tree)))
  ((expectiminimax-value ch05-tree 'A) (numberp *))
  ((loop repeat 20 collect (ch05-play-tree-vs-random ch05-tree))
   (every #'(lambda (u) (>= u (expectiminimax-value ch05-tree 'A))) *))

  ;; 5-Adversarial-Search/ex_8
  "ch05-ex08: with the loops handled by retrograde analysis, the line game"
  "of n squares is won by A for even n and lost for odd n."
  ((loop for n from 3 to 8
	 collect (ch05-loop-aware-value (ch05-make-line-game n) 'A))
   (equal * (loop for n from 3 to 8 collect (if (evenp n) 1 -1))))

  ;; 5-Adversarial-Search/ex_9
  "ch05-ex09: with the linear evaluation 3 X2 + X1 - (3 O2 + O1), depth-2"
  "alpha-beta chooses the move of depth-2 minimax, and the games counted"
  "with the game code are as many as those counted directly."
  ((setq ch05-s (game-initial-state (make-ttt-game))))
  ((ch05-linear-eval ch05-s) '(0 0))
  ((setq ch05-values (ch05-cutoff-move-values ch05-s ch05-ttt
					      #'ch05-linear-eval 2)))
  ((alpha-beta-cutoff-decision ch05-s ch05-ttt #'ch05-linear-eval 2)
   (equal * (minimax-cutoff-decision ch05-s ch05-ttt #'ch05-linear-eval 2)))
  ((cdr (assoc (alpha-beta-cutoff-decision ch05-s ch05-ttt
					   #'ch05-linear-eval 2)
	       ch05-values :test #'equal))
   (= * (reduce #'max ch05-values :key #'cdr)))
  "The same after X takes a corner and O the center:"
  ((setq ch05-s (make-move ch05-ttt (make-move ch05-ttt ch05-s '(0 0))
			   '(1 1))))
  ((alpha-beta-cutoff-decision ch05-s ch05-ttt #'ch05-linear-eval 2)
   (equal * (minimax-cutoff-decision ch05-s ch05-ttt #'ch05-linear-eval 2)))
  ((ch05-count-games ch05-ttt (game-initial-state ch05-ttt))
   (= * (ch05-count-games-directly (make-array 9 :initial-element nil) 'X)))

  ;; 5-Adversarial-Search/ex_10
  "ch05-ex10: with no winning lines (k larger than n), the game tree of N"
  "squares has the sum over k of N!/(N-k)! nodes."
  ((ch05-count-nodes (make-ttt-game :n 2 :k 3)
		     (game-initial-state (make-ttt-game :n 2 :k 3)))
   (= * (ch05-nodes-formula 4)))
  ((ch05-count-nodes (make-ttt-game :n 1 :k 2)
		     (game-initial-state (make-ttt-game :n 1 :k 2)))
   (= * (ch05-nodes-formula 1)))

  ;; 5-Adversarial-Search/ex_11
  "ch05-ex11: on larger tic-tac-toe boards, alpha-beta with a cutoff"
  "chooses a move with the depth-limited minimax value of the root, in"
  "both orders of the moves."
  ((ch05-cutoff-move-optimal?
    (ch05-ttt-position 4 3 '((1 1) (1 2) (0 0) (3 3))) 3)
   t)
  ((ch05-cutoff-move-optimal?
    (ch05-ttt-position 5 4 '((2 2) (0 0) (2 3) (3 3) (1 1))) 3)
   t)

  ;; 5-Adversarial-Search/ex_18
  "ch05-ex18: expectiminimax on the small chance tree equals a direct"
  "computation, and alpha-beta pruning with bounded leaves agrees."
  ((expectiminimax-value (make-small-chance-game-tree) 'a)
   (< (abs (- * (ch05-small-tree-value '(2 3 1 4 20 30 1 400)))) 1e-4))
  ((ch05-pruned-value (make-small-chance-game-tree) 'a
		      minus-infinity infinity 0 400)
   (< (abs (- * (expectiminimax-value (make-small-chance-game-tree) 'a)))
      1e-3))
  ((setq ch05-leaves '(2 3 1 4 1 2 4 5)))
  ((expectiminimax-value (make-small-chance-game-tree ch05-leaves) 'a)
   (< (abs (- * (ch05-small-tree-value ch05-leaves))) 1e-4))
  ((ch05-pruned-value (make-small-chance-game-tree ch05-leaves) 'a
		      minus-infinity infinity 0 10)
   (< (abs (- * (ch05-small-tree-value ch05-leaves))) 1e-4))

  ;; 5-Adversarial-Search/ex_19
  "ch05-ex19: *-alpha-beta returns the expectiminimax value of random"
  "chance trees, evaluating no more leaves than without the leaf bounds."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 19)) t))
  ((loop repeat 20 always (ch05-star1-agrees? (ch05-random-star-tree))) t)

  ;; 5-Adversarial-Search/ex_20
  "ch05-ex20: a positive affine transformation of the leaves does not"
  "change the expectiminimax decision."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 20)) t))
  ((ch05-affine-invariance? 50) t)
  )
