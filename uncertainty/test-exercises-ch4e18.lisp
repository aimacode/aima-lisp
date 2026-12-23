;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e18.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 18

(defun ch4e18-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) tolerance))

(defun ch4e18-outcomes (p1)
  (loop for i below (length p1)
	append (loop for j below (length (first p1)) collect (list i j))))

(defun ch4e18-pareto-efficient? (p1 p2 o)
  (let ((u1 (payoff-entry p1 (first o) (second o)))
	(u2 (payoff-entry p2 (first o) (second o))))
    (notany #'(lambda (k)
		(let ((v1 (payoff-entry p1 (first k) (second k)))
		      (v2 (payoff-entry p2 (first k) (second k))))
		  (and (>= v1 u1) (>= v2 u2) (not (and (= v1 u1) (= v2 u2))))))
	    (ch4e18-outcomes p1))))

(defun ch4e18-maximizers (p1 p2 welfare)
  (flet ((w (o) (funcall welfare (payoff-entry p1 (first o) (second o))
			 (payoff-entry p2 (first o) (second o)))))
    (let ((best (reduce #'max (mapcar #'w (ch4e18-outcomes p1)))))
      (remove-if-not #'(lambda (o) (ch4e18-close? (w o) best)) (ch4e18-outcomes p1)))))

(defun ch4e18-statements (p1 p2)
  "The truth of the seven statements on the 2 x 2 game (P1, P2)."
  (let* ((ne (pure-nash-equilibria p1 p2))
	 (d1 (dominant-strategy p1))
	 (d2 (dominant-strategy (transpose p2)))
	 (outcomes (ch4e18-outcomes p1))
	 (pe (remove-if-not #'(lambda (o) (ch4e18-pareto-efficient? p1 p2 o)) outcomes))
	 (usw (ch4e18-maximizers p1 p2 #'+))
	 (prod (ch4e18-maximizers p1 p2 #'*))
	 (positive (every #'plusp (apply #'append (append p1 p2)))))
    (flet ((subset? (x y) (every #'(lambda (o) (member o y :test #'equal)) x)))
      (list (if d1 (every #'(lambda (o) (= (first o) d1)) ne) t)
	    (if (and d1 d2) (and (member (list d1 d2) ne :test #'equal) t) t)
	    (every #'(lambda (o) (equal o (list d1 d2))) ne)
	    (subset? usw pe)
	    (subset? pe usw)
	    (if positive (subset? prod pe) t)
	    (if positive (subset? pe prod) t)))))

(defun ch4e18-columns-hold (statements)
  "For each column of the list of lists STATEMENTS, whether it is all true."
  (reduce #'(lambda (holds row) (mapcar #'(lambda (h r) (and h r t)) holds row)) statements))

(defun ch4e18-cartesian (lists)
  (if (null lists)
      (list nil)
    (loop for x in (first lists)
	  append (mapcar #'(lambda (tail) (cons x tail)) (ch4e18-cartesian (rest lists))))))

(defun ch4e18-pirates (n &optional (gold 100))
  "The proposal of the fiercest of N pirates, by backward induction: a
  pirate votes for it only if it gives him more gold than the next proposal
  (if he is indifferent he votes against, for the pleasure of throwing the
  proposer overboard)."
  (if (= n 1)
      (list gold)
    (let* ((following (ch4e18-pirates (- n 1) gold))
	   (votes (- (ceiling n 2) 1))
	   (bribed (subseq (stable-sort (loop for i from 1 below n collect i) #'<
					:key #'(lambda (i) (nth (- i 1) following)))
			   0 votes))
	   (proposal (make-list n :initial-element 0)))
      (dolist (i bribed)
	(setf (nth i proposal) (+ (nth (- i 1) following) 1)))
      (setf (first proposal) (- gold (reduce #'+ proposal)))
      proposal)))

(defun ch4e18-leaf? (tree)
  (every #'numberp tree))

(defun ch4e18-play (tree strategies)
  "The leaf of TREE reached when each player follows its list of choices in
  STRATEGIES, taking the next one at each of its nodes."
  (let ((choices (copy-list strategies)))
    (loop until (ch4e18-leaf? tree)
	  do (let ((player (first tree)))
	       (setf tree (cdr (assoc (pop (nth player choices)) (rest tree))))))
    tree))

(defun ch4e18-pure-equilibria? (p1 p2 equilibria)
  "Are EQUILIBRIA exactly the profiles where each player plays a best
  response?"
  (let ((best (remove-if-not
	       #'(lambda (o)
		   (let ((i (first o)) (j (second o)))
		     (and (= (payoff-entry p1 i j) (reduce #'max (mapcar #'(lambda (r) (nth j r)) p1)))
			  (= (payoff-entry p2 i j) (reduce #'max (nth i p2))))))
	       (ch4e18-outcomes p1))))
    (and (= (length equilibria) (length (remove-duplicates equilibria :test #'equal)))
	 (null (set-exclusive-or equilibria best :test #'equal)))))

(defun ch4e18-follow (tree strategy &optional history)
  "The payoffs of playing STRATEGY from the node TREE, reached by HISTORY."
  (loop until (ch4e18-leaf? tree)
	do (let ((action (cdr (assoc history strategy :test #'equal))))
	     (setf tree (cdr (assoc action (rest tree)))
		   history (append history (list action)))))
  tree)

(defun ch4e18-subgame-perfect? (tree strategy &optional history)
  "Is the action of STRATEGY, at each decision node, a best one for its
  player?"
  (or (ch4e18-leaf? tree)
      (let* ((player (first tree))
	     (value (nth player (ch4e18-follow tree strategy history))))
	(and (assoc (cdr (assoc history strategy :test #'equal)) (rest tree))
	     (every #'(lambda (move)
			(let ((h (append history (list (first move)))))
			  (and (<= (nth player (ch4e18-follow (rest move) strategy h)) value)
			       (ch4e18-subgame-perfect? (rest move) strategy h))))
		    (rest tree))))))

(defun ch4e18-mixed-equilibrium? (p1 p2 x y)
  "Are X and Y distributions, each a best response to the other, so that
  each player is indifferent among the actions it plays, and is the value of
  each player the expected payoff of the two strategies?"
  (let* ((row (mapcar #'(lambda (r) (dot-product r y)) p1))
	 (column (mapcar #'(lambda (j) (dot-product x (mapcar #'(lambda (r) (nth j r)) p2)))
			 (iota (length y))))
	 (best-row (reduce #'max row))
	 (best-column (reduce #'max column)))
    (and (every #'(lambda (p) (>= p -1e-9)) (append x y))
	 (ch4e18-close? (reduce #'+ x) 1) (ch4e18-close? (reduce #'+ y) 1)
	 (every #'(lambda (p r) (or (<= p 1e-9) (ch4e18-close? r best-row))) x row)
	 (every #'(lambda (p c) (or (<= p 1e-9) (ch4e18-close? c best-column))) y column)
	 (ch4e18-close? (dot-product x row) best-row)
	 (ch4e18-close? (dot-product x (mapcar #'(lambda (r) (dot-product r y)) p2)) best-column))))

(defun ch4e18-weighted-voting (q weights)
  #'(lambda (c) (if (>= (loop for i in c sum (nth i weights)) q) 1 0)))

(defun ch4e18-simple-games (n)
  "Every monotone game on N players with values 0 and 1 and v(N) = 1, as
  alists from coalitions to values."
  (let* ((players (iota n))
	 (all (coalitions players))
	 (games nil))
    (dolist (bits (ch4e18-bit-vectors (length all)) (nreverse games))
      (let ((v (mapcar #'cons all bits)))
	(when (and (= (cdr (assoc players v :test #'equal)) 1)
		   (= (cdr (assoc nil v)) 0)
		   (every #'(lambda (c)
			      (every #'(lambda (d)
					 (or (not (subsetp (car c) (car d))) (<= (cdr c) (cdr d))))
				     v))
			  v))
	  (push v games))))))

(defun ch4e18-bit-vectors (k)
  (if (= k 0)
      (list nil)
    (let ((rest (ch4e18-bit-vectors (- k 1))))
      (append (mapcar #'(lambda (b) (cons 0 b)) rest) (mapcar #'(lambda (b) (cons 1 b)) rest)))))

(defun ch4e18-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(deftest exercises-ch4e18
  "Test the exercises new in the 4th edition, chapter 18"

  ;; 4e18-Multiagent-Decision-Making/ex_3
  ;; 4e/18/GLDB
  "ch4e18-ex03: as in the authors' answer: steal is (weakly) dominant, and"
  "every outcome but (split, split) is a Nash equilibrium"
  ((setq ch4e18-golden-p1 '((50 0) (100 0))  ; rows and columns: split, steal
	 ch4e18-golden-p2 '((50 100) (0 0))))
  ((list (dominant-strategy ch4e18-golden-p1 nil)
	 (dominant-strategy (transpose ch4e18-golden-p2) nil)
	 (dominant-strategy ch4e18-golden-p1)
	 (pure-nash-equilibria ch4e18-golden-p1 ch4e18-golden-p2))
   '(1 1 nil ((0 1) (1 0) (1 1))))
  "every outcome but (steal, steal) maximizes the utilitarian social welfare;"
  "the egalitarian social welfare, the utility of the worse off, is"
  "maximized only by (split, split): the authors' answer adds (steal,"
  "steal), where both get 0"
  ((list (ch4e18-maximizers ch4e18-golden-p1 ch4e18-golden-p2 #'+)
	 (ch4e18-maximizers ch4e18-golden-p1 ch4e18-golden-p2 #'min))
   '(((0 0) (0 1) (1 0)) ((0 0))))

  ;; 4e18-Multiagent-Decision-Making/ex_4
  ;; 4e/18/SWGT
  "ch4e18-ex04: the statements that hold on every game with payoffs 1..3 are"
  "those that hold on random games with real payoffs, and some statements"
  "fail"
  ((ch4e18-seed 4))
  ((let ((small (ch4e18-columns-hold
		 (let ((all nil))
		   (dolist (x (ch4e18-cartesian (make-list 8 :initial-element '(1 2 3))) all)
		     (push (ch4e18-statements (list (subseq x 0 2) (subseq x 2 4))
					      (list (subseq x 4 6) (subseq x 6 8)))
			   all)))))
	 (real (ch4e18-columns-hold
		(loop repeat 3000
		      collect (flet ((matrix ()
				       (loop repeat 2
					     collect (loop repeat 2 collect (+ 0.1d0 (random 4.9d0))))))
				(let* ((p1 (matrix)) (p2 (matrix)))
				  (ch4e18-statements p1 p2)))))))
     (and (equal small real) (notevery #'identity small)))
   t)

  ;; 4e18-Multiagent-Decision-Making/ex_5
  ;; 4e/18/PIRT
  "ch4e18-ex05: as in the authors' answer, for 5, 4, 3, 2 and 1 pirates"
  ((mapcar #'ch4e18-pirates '(5 4 3 2))
   '((98 0 1 0 1) (99 0 1 0) (99 0 1) (100 0)))

  ;; 4e18-Multiagent-Decision-Making/ex_6
  ;; 4e/18/FBPK
  "ch4e18-ex06: as in the authors' answer: [0.5 LC, 0.5 RC] against"
  "[0.5 L, 0.5 R], outcome 75"
  ((multiple-value-bind (value s g)
       (solve-zero-sum-game '((65 80 85) (50 55 90) (90 55 50) (85 80 65)))
     (list (ch4e18-close? value 75 1e-6)
	   (every #'(lambda (x y) (ch4e18-close? x y 1e-6)) s '(1/2 0 0 1/2))
	   (every #'(lambda (x y) (ch4e18-close? x y 1e-6)) g '(1/2 0 1/2))))
   '(t t t))
  "both players use three actions, and the strategies of the authors'"
  "answer, rounded to 2 digits, guarantee the value within the rounding"
  ((let ((second-payoff '((67 80 85) (60 60 94) (94 60 60) (85 80 67))))
     (multiple-value-bind (value s g) (solve-zero-sum-game second-payoff)
       (list (= (round (* 100 value)) 7619)
	     (>= (count-if #'(lambda (p) (> p 1e-6)) s) 3)
	     (= (count-if #'(lambda (p) (> p 1e-6)) g) 3)
	     (> (reduce #'min (apply #'mapcar
				     #'(lambda (&rest column) (dot-product '(0.58 0 0.19 0.23) column))
				     second-payoff))
		(- value 0.5))
	     (< (reduce #'max (mapcar #'(lambda (row) (dot-product row '(0.48 0.04 0.48)))
				      second-payoff))
		(+ value 0.5)))))
   '(t t t t t))

  ;; 4e18-Multiagent-Decision-Making/ex_7
  ;; 4e/18/XFPS
  "ch4e18-ex07: the normal form, with rows AE, AF, BE, BF and columns C, D;"
  "the equilibria found are exactly the profiles of mutual best responses,"
  "and the plan of backward induction is subgame perfect, gives the payoffs"
  "it returns and is a Nash equilibrium of the normal form"
  ((let* ((tree '(0 (A 2 0) (B 1 (C 3 1) (D 0 (E 0 0) (F 1 2)))))
	  (rows '((A E) (A F) (B E) (B F)))
	  (columns '((C) (D)))
	  (p1 (mapcar #'(lambda (r) (mapcar #'(lambda (c) (first (ch4e18-play tree (list r c))))
					    columns))
		      rows))
	  (p2 (mapcar #'(lambda (r) (mapcar #'(lambda (c) (second (ch4e18-play tree (list r c))))
					    columns))
		      rows))
	  (equilibria (pure-nash-equilibria p1 p2)))
     (multiple-value-bind (payoffs strategy) (backward-induction tree)
       (flet ((choice (h) (cdr (assoc h strategy :test #'equal))))
	 (and (ch4e18-pure-equilibria? p1 p2 equilibria)
	      (ch4e18-subgame-perfect? tree strategy)
	      (equal payoffs (ch4e18-follow tree strategy))
	      (member (list (position (list (choice nil) (choice '(B D))) rows :test #'equal)
			    (position (list (choice '(B))) columns :test #'equal))
		      equilibria :test #'equal)
	      t))))
   t)

  ;; 4e18-Multiagent-Decision-Making/ex_8
  ;; 4e/18/XFTP
  "ch4e18-ex08: as in the authors' answer: veto c, then b, with payoffs (2, 2)"
  ((multiple-value-bind (payoffs strategy)
       (backward-induction '(0 (a 1 (b 2 2) (c 1 3)) (b 1 (a 3 1) (c 1 3)) (c 1 (a 3 1) (b 2 2))))
     (list (cdr (assoc nil strategy)) (cdr (assoc '(c) strategy :test #'equal)) payoffs))
   '(c b (2 2)))

  ;; 4e18-Multiagent-Decision-Making/ex_9
  ;; 4e/18/PIRI
  "ch4e18-ex09: the pure equilibria found are exactly the profiles of mutual"
  "best responses, and the mixed ones are distributions that make each"
  "player indifferent among the actions it plays, worth their expected payoff"
  ((let* ((p1 '((0 4 5) (5 0 4) (4 5 0)))
	  (p2 '((0 5 4) (4 0 5) (5 4 0)))
	  (equilibria (mixed-nash-equilibria p1 p2)))
     (and (ch4e18-pure-equilibria? p1 p2 (pure-nash-equilibria p1 p2))
	  equilibria
	  (every #'(lambda (e) (ch4e18-mixed-equilibrium? p1 p2 (first e) (second e))) equilibria)
	  t))
   t)

  ;; 4e18-Multiagent-Decision-Making/ex_10
  ;; 4e/18/TURO
  "ch4e18-ex10: as in the authors' answer: Avi T with 1/6, Bailey T with 2/3,"
  "payoffs 2/3 and 5/6"
  ((let* ((p1 '((1 0) (0 2)))		; Avi, rows and columns: Turf, Rose
	  (p2 '((5 0) (0 1)))		; Bailey
	  (mixed (remove-if-not #'(lambda (e) (< 0 (first (first e)) 1))
				(mixed-nash-equilibria p1 p2))))
     (destructuring-bind (x y) (first mixed)
       (list (pure-nash-equilibria p1 p2) (length mixed) (first x) (first y)
	     (dot-product x (mapcar #'(lambda (row) (dot-product row y)) p1))
	     (dot-product x (mapcar #'(lambda (row) (dot-product row y)) p2)))))
   '(((0 0) (1 1)) 1 1/6 2/3 2/3 5/6))

  ;; 4e18-Multiagent-Decision-Making/ex_11
  ;; 4e/18/CGNE
  "ch4e18-ex11: CORE-EMPTY? agrees with a search of the payoff vectors on a"
  "grid, on every simple game of 3 players, and some cores are empty"
  ((let ((players '(0 1 2))
	 (grid (loop for a from 0 to 6
		     append (loop for b from 0 to (- 6 a)
				  collect (list (/ a 6) (/ b 6) (/ (- 6 a b) 6)))))
	 (agree t)
	 (empty 0))
     (dolist (game (ch4e18-simple-games 3))
       (let* ((v #'(lambda (c) (cdr (assoc c game :test #'equal))))
	      (found (some #'(lambda (p) (in-core? players v (mapcar #'cons players p))) grid)))
	 (unless (eq (core-empty? players v) (not found)) (setf agree nil))
	 (unless found (incf empty))))
     (list agree (> empty 0)))
   '(t t))

  ;; 4e18-Multiagent-Decision-Making/ex_12
  ;; 4e/18/WVCG
  "ch4e18-ex12: the Shapley values as in the authors' answer; the authors'"
  "answer does not describe the cores: both are empty, since no player is"
  "in every winning coalition"
  ((loop for (q weights expected) in '((13 (7 7 3 3) (1/3 1/3 1/6 1/6))
				     (10 (3 3 3 3 1 1) (13/60 13/60 13/60 13/60 1/15 1/15)))
	 collect (let* ((players (iota (length weights)))
			(v (ch4e18-weighted-voting q weights)))
		   (list (equal (mapcar #'cdr (shapley-value players v)) expected)
			 (core-empty? players v)
			 (every #'(lambda (i) (= (funcall v (remove i players)) 1)) players))))
   '((t t t) (t t t)))

  ;; 4e18-Multiagent-Decision-Making/ex_13
  ;; 4e/18/CGOT
  "ch4e18-ex13: no quota and weights in -5..5 give the singleton game"
  ((loop for q from -5 to 5
	 always (loop for w1 from -5 to 5
		      always (loop for w2 from -5 to 5
				   always (let ((v (ch4e18-weighted-voting q (list w1 w2))))
					    (some #'(lambda (c)
						      (/= (funcall v c) (if (= (length c) 1) 1 0)))
						  '(() (0) (1) (0 1)))))))
   t)

  ;; 4e18-Multiagent-Decision-Making/ex_14
  ;; 4e/18/LOWG
  "ch4e18-ex14: the Shapley values of the landowner and of the workers as in"
  "the authors' answer"
  ((loop for (n f) in (list (list 3 #'(lambda (k) (* k k))) (list 4 #'(lambda (k) (* 2 k)))
			    (list 3 #'(lambda (k) (sqrt (float k 1d0)))))
	 always (let* ((players (cons 'L (iota n)))
		       (phi (shapley-value players
					   #'(lambda (c)
					       (if (member 'L c) (funcall f (- (length c) 1)) 0))))
		       (landowner (/ (loop for k from 0 to n sum (funcall f k)) (+ n 1))))
		  (and (ch4e18-close? (cdr (assoc 'L phi)) landowner 1e-6)
		       (loop for i below n
			     always (ch4e18-close? (cdr (assoc i phi))
						   (/ (- (funcall f n) landowner) n) 1e-6)))))
   t)
  ((let ((phi (shapley-value '(L 0 1 2)
			     #'(lambda (c) (if (member 'L c) (expt (- (length c) 1) 2) 0)))))
     (list (cdr (assoc 'L phi)) (< (abs (- (cdr (assoc 0 phi)) 1.8333)) 5e-5)))
   '(7/2 t))
  )
