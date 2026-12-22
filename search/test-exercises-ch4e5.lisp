;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch4e5.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 5

;;; A uniform game tree whose leaves are counted as they are evaluated

(defstructure (ch4e5-uniform-tree (:include game (best 1000) (worst -1000))
				  (:constructor create-ch4e5-uniform-tree))
  "A tree of branching factor B and depth D whose leaves, left to right,
  carry the values LEAVES; MAX moves first, and COUNT counts the leaves
  evaluated.  The board is the list of the moves made."
  (b 2)
  (d 2)
  (leaves nil)
  (count 0))

(defun ch4e5-make-uniform-tree (b d leaves)
  (create-ch4e5-uniform-tree
   :b b :d d :leaves leaves
   :initial-state (make-game-state :board nil :players '(max min)
				   :scores '(max 0 min 0))))

(defmethod legal-moves ((game ch4e5-uniform-tree) state)
  (if (= (length (game-state-board state)) (ch4e5-uniform-tree-d game))
      nil
    (iota (ch4e5-uniform-tree-b game))))

(defmethod make-move ((game ch4e5-uniform-tree) state move)
  (make-game-state :board (append (game-state-board state) (list move))
		   :players (left-rotate (game-state-players state))
		   :scores (copy-list (game-state-scores state))
		   :previous-move move))

(defmethod game-over? ((game ch4e5-uniform-tree) state)
  "At a leaf, count the evaluation and give the value of the leaf to MAX."
  (let ((moves (game-state-board state))
	(b (ch4e5-uniform-tree-b game)))
    (when (= (length moves) (ch4e5-uniform-tree-d game))
      (incf (ch4e5-uniform-tree-count game))
      (let ((u (nth (reduce #'(lambda (index a) (+ (* index b) a)) moves
			    :initial-value 0)
		    (ch4e5-uniform-tree-leaves game))))
	(setf (game-state-scores state) (list 'max u 'min (- u))))
      t)))

(defun ch4e5-no-eval (state)
  (declare (ignore state))
  (list 0 0))

(defun ch4e5-alpha-beta (state game)
  "Alpha-beta search to the end of the game."
  (alpha-beta-decision state game #'ch4e5-no-eval 20))

(defun ch4e5-evaluated-leaves (b d leaves)
  (let ((game (ch4e5-make-uniform-tree b d leaves)))
    (ch4e5-alpha-beta (game-initial-state game) game)
    (ch4e5-uniform-tree-count game)))

(defun ch4e5-map-permutations (fn list)
  "Call FN on every permutation of LIST."
  (labels ((rec (prefix rest)
	     (if (null rest)
		 (funcall fn (reverse prefix))
	       (dolist (x rest)
		 (rec (cons x prefix) (remove x rest :count 1))))))
    (rec nil list)))

(defvar *ch4e5-all-counts* (make-hash-table :test #'equal))

(defun ch4e5-all-counts (b d)
  "The leaves evaluated by alpha-beta for every ordering of the leaf values
  0 .. B^D - 1."
  (or (gethash (list b d) *ch4e5-all-counts*)
      (setf (gethash (list b d) *ch4e5-all-counts*)
	    (let ((counts nil))
	      (ch4e5-map-permutations
	       #'(lambda (leaves) (push (ch4e5-evaluated-leaves b d leaves) counts))
	       (iota (expt b d)))
	      counts))))

(defun ch4e5-best-first (b d leaves)
  "The same tree with the children of every node sorted best first for the
  player to move (MAX descending, MIN ascending), as leaf values left to
  right."
  (labels ((subtree (depth offset)
	     (if (= depth d)
		 (list (nth offset leaves) (list (nth offset leaves)))
	       (let* ((size (expt b (- d depth 1)))
		      (children (stable-sort
				 (loop for i below b
				       collect (subtree (+ depth 1) (+ offset (* i size))))
				 (if (evenp depth) #'> #'<)
				 :key #'first)))
		 (list (first (first children))
		       (loop for c in children append (second c)))))))
    (second (subtree 0 0))))

(defun ch4e5-shuffle (list)
  "A random permutation of LIST."
  (let ((v (coerce list 'vector)))
    (loop for i from (- (length v) 1) downto 1
	  do (rotatef (aref v i) (aref v (random (+ i 1)))))
    (coerce v 'list)))

(defun ch4e5-sample (n k)
  "K distinct integers drawn at random from 0 .. N-1."
  (subseq (ch4e5-shuffle (iota n)) 0 k))

;;; Tic-tac-toe: playing, counting the expanded states, and exact values

(defun ch4e5-play-ttt (x-player o-player)
  "Play tic-tac-toe, each player a function (state game) -> move; return
  the final score of X."
  (let* ((game (make-ttt-game))
	 (state (game-initial-state game)))
    (loop until (game-over? game state)
	  do (setf state (make-move game state
				    (funcall (if (eq (current-player state) 'x)
						 x-player o-player)
					     state game))))
    (getf (game-state-scores state) 'x 0)))

(defun ch4e5-mcts-player (state game)
  (monte-carlo-tree-search state game))

(defparameter *ch4e5-symmetries*
  (list #'(lambda (x y) (list x y)) #'(lambda (x y) (list (- 2 x) y))
	#'(lambda (x y) (list x (- 2 y))) #'(lambda (x y) (list (- 2 x) (- 2 y)))
	#'(lambda (x y) (list y x)) #'(lambda (x y) (list (- 2 y) x))
	#'(lambda (x y) (list y (- 2 x))) #'(lambda (x y) (list (- 2 y) (- 2 x))))
  "The eight symmetries of the 3x3 board.")

(defstructure (ch4e5-counting-ttt-game
	       (:include ttt-game)
	       (:constructor create-ch4e5-counting-ttt-game))
  "Tic-tac-toe that counts the expanded states and, if SYMMETRIC is set,
  offers one move for each class of moves that the symmetries of the
  board make equivalent."
  (symmetric nil)
  (expanded 0))

(defun ch4e5-make-counting-ttt-game (symmetric)
  (let ((game (make-ttt-game)))
    (create-ch4e5-counting-ttt-game
     :n 3 :k 3 :symmetric symmetric :initial-state (game-initial-state game))))

(defmethod legal-moves ((game ch4e5-counting-ttt-game) state)
  (incf (ch4e5-counting-ttt-game-expanded game))
  (let ((moves (call-next-method)))
    (if (not (ch4e5-counting-ttt-game-symmetric game))
	moves
      (let* ((board (game-state-board state))
	     (fixing (remove-if-not
		      #'(lambda (s)
			  (loop for x below 3
				always (loop for y below 3
					     always (or (eq (aref board x y) '-)
							(destructuring-bind (sx sy)
							    (funcall s x y)
							  (eq (aref board sx sy)
							      (aref board x y)))))))
		      *ch4e5-symmetries*))
	     (kept nil)
	     (seen nil))
	(dolist (m moves (nreverse kept))
	  (unless (member m seen :test #'equal)
	    (push m kept)
	    (dolist (s fixing)
	      (push (funcall s (first m) (second m)) seen))))))))

(defvar *ch4e5-ttt-values* (make-hash-table :test #'equal))

(defun ch4e5-ttt-value (game state)
  "The minimax value of a tic-tac-toe state for X, memoized on the board."
  (let* ((board (game-state-board state))
	 (key (cons (current-player state)
		    (loop for x below 3 append (loop for y below 3 collect (aref board x y))))))
    (multiple-value-bind (value found) (gethash key *ch4e5-ttt-values*)
      (if found
	  value
	(setf (gethash key *ch4e5-ttt-values*)
	      (if (game-over? game state)
		  (getf (game-state-scores state) 'x 0)
		(let ((values (mapcar #'(lambda (m)
					  (ch4e5-ttt-value game (make-move game state m)))
				      (legal-moves game state))))
		  (if (eq (current-player state) 'x)
		      (reduce #'max values)
		    (reduce #'min values)))))))))

(defun ch4e5-board-key (state)
  (let ((board (game-state-board state)))
    (loop for x below 3 append (loop for y below 3 collect (aref board x y)))))

(defun ch4e5-weighted-choice (pairs)
  "A key of the alist PAIRS of (key . weight), drawn with probability
  proportional to its weight."
  (let ((r (random (reduce #'+ pairs :key #'cdr))))
    (dolist (pair pairs (car (last pairs)))
      (when (< r (cdr pair))
	(return (car pair)))
      (decf r (cdr pair)))))

(defun ch4e5-menace (games)
  "Train MENACE as X against an optimal O for GAMES games; return the list
  of the outcomes for X."
  (let ((game (make-ttt-game))
	(boxes (make-hash-table :test #'equal))
	(results nil))
    (flet ((menace-move (state)
	     (let ((key (ch4e5-board-key state)))
	       (unless (gethash key boxes)
		 (setf (gethash key boxes)
		       (mapcar #'(lambda (m) (cons m 4)) (legal-moves game state))))
	       (let ((beads (gethash key boxes)))
		 ;; an empty box is restocked
		 (when (every #'(lambda (pair) (zerop (cdr pair))) beads)
		   (dolist (pair beads) (setf (cdr pair) 1)))
		 (ch4e5-weighted-choice beads))))
	   (optimal-move (state)
	     (let* ((moves (legal-moves game state))
		    (values (mapcar #'(lambda (m)
					(ch4e5-ttt-value game (make-move game state m)))
				    moves))
		    (best (reduce #'min values)))
	       (nth (position best values) moves))))
      (dotimes (i games (nreverse results))
	(let ((state (game-initial-state game))
	      (history nil))
	  (loop until (game-over? game state)
		do (let ((m (if (eq (current-player state) 'x)
				(let ((m (menace-move state)))
				  (push (cons (ch4e5-board-key state) m) history)
				  m)
			      (optimal-move state))))
		     (setf state (make-move game state m))))
	  (let* ((outcome (getf (game-state-scores state) 'x 0))
		 (delta (ecase outcome (1 3) (0 1) (-1 -1))))
	    (loop for (key . m) in history
		  do (let ((pair (assoc m (gethash key boxes) :test #'equal)))
		       (setf (cdr pair) (max 0 (+ (cdr pair) delta)))))
	    (push outcome results)))))))

(deftest exercises-ch4e5
  "Test the exercises new in the 4th edition, chapter 5"

  ;; 4e5-Adversarial-Search-and-Games/ex_2
  ;; 4e/5/MMBD
  "ch4e5-ex02: the minimum over all orderings is reached by the best-first"
  "ordering, and it prunes"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 2)) t))
  ((loop for (b d) in '((3 2) (2 3))
	 always (let ((least (reduce #'min (ch4e5-all-counts b d))))
		  (and (< least (expt b d))
		       (loop repeat 200
			     always (= (ch4e5-evaluated-leaves
					b d (ch4e5-best-first b d (ch4e5-shuffle (iota (expt b d)))))
				       least)))))
   t)

  ;; 4e5-Adversarial-Search-and-Games/ex_3
  ;; 4e/5/MMTD
  "ch4e5-ex03: as in the authors' answer, at best 4 of the 9 leaves are"
  "pruned; at worst none"
  ((- 9 (reduce #'min (ch4e5-all-counts 3 2))) 4)
  ((- 9 (reduce #'max (ch4e5-all-counts 3 2))) 0)

  ;; 4e5-Adversarial-Search-and-Games/ex_4
  ;; 4e/5/ABTF
  "ch4e5-ex04: alpha-beta and minimax choose the same move; the number of"
  "evaluated leaves depends on the order of the children, and alpha-beta"
  "never evaluates more leaves than minimax"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 4)) t))
  ((loop repeat 30
	 always (let* ((leaves (ch4e5-sample 100 9))
		       (g1 (ch4e5-make-uniform-tree 3 2 leaves))
		       (g2 (ch4e5-make-uniform-tree 3 2 leaves)))
		  (equal (ch4e5-alpha-beta (game-initial-state g1) g1)
			 (minimax-decision (game-initial-state g2) g2))))
   t)
  ((> (length (remove-duplicates (ch4e5-all-counts 3 2))) 1) t)
  ((<= (reduce #'max (ch4e5-all-counts 3 2)) 9) t)

  ;; 4e5-Adversarial-Search-and-Games/ex_6
  ;; 4e/5/MCTG
  "ch4e5-ex06: Monte Carlo tree search does not lose against alpha-beta,"
  "as X or as O"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 6)) t))
  ((loop repeat 2
	 always (and (>= (ch4e5-play-ttt #'ch4e5-mcts-player #'ch4e5-alpha-beta) 0)
		     (<= (ch4e5-play-ttt #'ch4e5-alpha-beta #'ch4e5-mcts-player) 0)))
   t)

  ;; 4e5-Adversarial-Search-and-Games/ex_13
  ;; 4e/5/LIMG
  "ch4e5-ex13: after X in a corner, the moves of O that the symmetries make"
  "equivalent are offered once: the same value with fewer expanded states,"
  "as in the authors' answer"
  ((let* ((full (ch4e5-make-counting-ttt-game nil))
	  (reduced (ch4e5-make-counting-ttt-game t))
	  (state (make-move full (game-initial-state full) '(0 0)))
	  (move (ch4e5-alpha-beta state full))
	  (reduced-move (ch4e5-alpha-beta state reduced))
	  (fewer (< (ch4e5-counting-ttt-game-expanded reduced)
		    (ch4e5-counting-ttt-game-expanded full)))
	  (plain (make-ttt-game)))
     (list (= (ch4e5-ttt-value plain (make-move plain state move))
	      (ch4e5-ttt-value plain (make-move plain state reduced-move)))
	   fewer))
   '(t t))

  ;; 4e5-Adversarial-Search-and-Games/ex_14
  ;; 4e/5/MENA
  "ch4e5-ex14: MENACE can never beat the optimal opponent, and it learns to"
  "stop losing: in the last 200 of 2000 games it loses at most a tenth as"
  "often as in the first 200 (on 200 seeds of a copy of this test, at most"
  "3 losses against at least 63; no loss at all holds on about half of the"
  "seeds only)"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 14)) t))
  ((setq ch4e5-results (ch4e5-menace 2000)))
  ((list (<= (reduce #'max ch4e5-results) 0)
	 (> (count -1 (subseq ch4e5-results 0 50)) 0)
	 (<= (* 10 (count -1 (last ch4e5-results 200)))
	     (count -1 (subseq ch4e5-results 0 200))))
   '(t t t))
  )
