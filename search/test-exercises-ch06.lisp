;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch06.lisp

;;;; Tests of the exercises of chapter 6

;;; Brute force on binary CSPs

(defun ch06-all-solutions (csp)
  "Every complete assignment of CSP that violates no constraint, found by
  enumerating all the complete assignments."
  (let ((solutions nil))
    (labels ((enum (vars alist)
	       (if (null vars)
		   (let ((solution (reverse alist)))
		     (when (csp-solution? csp solution)
		       (push solution solutions)))
		 (dolist (val (csp-domain csp (first vars)))
		   (enum (rest vars) (acons (first vars) val alist))))))
      (enum (csp-variables csp) nil))
    solutions))

(defun ch06-set-equal (a b)
  (and (subsetp a b :test #'equal) (subsetp b a :test #'equal)))

;;; Knights on a chessboard

(defun ch06-knight-attacks? (s1 s2 n)
  "Do knights on the squares S1 and S2 (row * N + column) attack each other?"
  (let ((dr (abs (- (floor s1 n) (floor s2 n))))
	(dc (abs (- (mod s1 n) (mod s2 n)))))
    (or (and (= dr 1) (= dc 2)) (and (= dr 2) (= dc 1)))))

(defun ch06-make-knights-csp (k n)
  "K knights on an NxN board, no two attacking each other: the value of
  variable i is the square of knight i, and the knights are numbered in
  the order of their squares (which also rules out two on one square)."
  (let ((vars (iota k)))
    (make-csp :variables vars :domain (iota (* n n))
	      :neighbors (mapcar #'(lambda (i) (cons i (remove i vars))) vars)
	      :constraint-fn #'(lambda (i si j sj)
				 (and (if (< i j) (< si sj) (> si sj))
				      (not (ch06-knight-attacks? si sj n)))))))

(defun ch06-max-knights (n)
  "The largest number of knights on an NxN board with no two attacking
  each other, by enumerating the sets of non-attacking knights."
  (let ((best 0))
    (labels ((extend (squares chosen size)
	       (setf best (max best size))
	       (loop for tail on squares
		     for s = (first tail)
		     when (notany #'(lambda (c) (ch06-knight-attacks? s c n))
				  chosen)
		     do (extend (rest tail) (cons s chosen) (+ size 1)))))
      (extend (iota (* n n)) nil 0))
    best))

;;; Binary CSPs from n-ary ones

(defun ch06-nary->binary (ncsp)
  "The binary CSP with the variables and domains of NCSP, when every
  constraint of NCSP has two variables."
  (let ((consts (nary-csp-constraints ncsp)))
    (make-csp :domains (nary-csp-domains ncsp)
	      :neighbors
	      (mapcar #'(lambda (var)
			  (cons var
				(loop for c in consts
				      for scope = (nary-constraint-scope c)
				      when (member var scope :test #'equal)
				      append (remove var scope :test #'equal))))
		      (nary-csp-variables ncsp))
	      :constraint-fn #'(lambda (x xv y yv)
				 (nary-csp-consistent?
				  ncsp (list (cons x xv) (cons y yv)))))))

(defun ch06-pair-ok? (var val pair)
  "Does VAR = VAL agree with the value PAIR (a . b) of the auxiliary
  variable of A + B = C?"
  (ecase var
    (A (= val (car pair)))
    (B (= val (cdr pair)))
    (C (= val (+ (car pair) (cdr pair))))))

(defun ch06-make-sum-csps (digits)
  "A + B = C over DIGITS, as an n-ary CSP and as a binary CSP with an
  auxiliary variable P whose values are the pairs (a . b)."
  (values
   (make-nary-csp :domains `((A ,@digits) (B ,@digits) (C ,@digits))
		  :constraints (list (make-nary-constraint
				      :scope '(A B C)
				      :condition #'(lambda (a b c)
						     (= (+ a b) c)))))
   (make-csp :domains `((A ,@digits) (B ,@digits) (C ,@digits)
			(P ,@(loop for a in digits
				   append (loop for b in digits
						collect (cons a b)))))
	     :neighbors '((A P) (B P) (C P) (P A B C))
	     :constraint-fn #'(lambda (x xv y yv)
				(cond ((eq y 'P) (ch06-pair-ok? x xv yv))
				      ((eq x 'P) (ch06-pair-ok? y yv xv))
				      (t t))))))

(defun ch06-nary-solutions (ncsp)
  "Every solution of the n-ary CSP NCSP, by enumeration."
  (let ((solutions nil))
    (labels ((enum (domains alist)
	       (if (null domains)
		   (when (nary-csp-consistent? ncsp alist)
		     (push (reverse alist) solutions))
		 (dolist (val (cdr (first domains)))
		   (enum (rest domains)
			 (acons (car (first domains)) val alist))))))
      (enum (nary-csp-domains ncsp) nil))
    solutions))

;;; Backtracking with forward checking, MRV and LCV on n-ary CSPs

(defun ch06-nary-filter (ncsp assignment domains)
  "Forward checking: remove from DOMAINS (an alist of the unassigned
  variables) the values that violate a constraint whose other variables
  are all in ASSIGNMENT.  Return the new domains, or :fail when one of
  them becomes empty."
  (let ((new nil))
    (dolist (d domains (nreverse new))
      (let ((vals (remove-if-not
		   #'(lambda (val)
		       (nary-csp-consistent? ncsp (acons (car d) val assignment)))
		   (cdr d))))
	(when (null vals) (return :fail))
	(push (cons (car d) vals) new)))))

(defun ch06-lcv-order (ncsp var values assignment others)
  "VALUES of VAR, those that leave the most values to the OTHERS first."
  (stable-sort (copy-list values) #'>
	       :key #'(lambda (val)
			(let ((domains (ch06-nary-filter
					ncsp (acons var val assignment) others)))
			  (if (eq domains :fail)
			      -1
			    (reduce #'+ domains
				    :key #'(lambda (d) (length (cdr d)))))))))

(defun ch06-nary-backtracking (ncsp)
  "Backtracking search on the n-ary CSP NCSP with forward checking, the
  MRV variable order and the LCV value order.  Return the solution as an
  alist, or nil."
  (labels ((extend (assignment domains)
	     (if (null domains)
		 assignment
	       (let* ((d (the-smallest #'(lambda (d) (length (cdr d)))
				       domains))
		      (var (car d))
		      (others (remove d domains)))
		 (dolist (val (ch06-lcv-order ncsp var (cdr d) assignment
					      others)
			      nil)
		   (let* ((assignment2 (acons var val assignment))
			  (domains2 (ch06-nary-filter ncsp assignment2 others)))
		     (unless (eq domains2 :fail)
		       (let ((result (extend assignment2 domains2)))
			 (when result (return result))))))))))
    (let ((domains (ch06-nary-filter ncsp nil (nary-csp-domains ncsp))))
      (unless (eq domains :fail)
	(extend nil domains)))))

;;; Zebra

(defun ch06-zebra-without (var house)
  "Solve the Zebra CSP with HOUSE removed from the domain of VAR (or the
  full CSP when VAR is nil); return the solution and the CSP."
  (let ((csp (make-zebra-csp)))
    (when var
      (setf (gethash var (csp-domains csp))
	    (remove house (csp-domain csp var))))
    (values (backtracking-search csp :select-unassigned-variable #'mrv
				 :inference #'forward-checking)
	    csp)))

;;; Random binary CSPs

(defun ch06-random-binary-csp (nvars ndomain density tightness)
  "A random binary CSP: each pair of variables is constrained with
  probability DENSITY, and each pair of values of a constrained pair is
  then forbidden with probability TIGHTNESS."
  (let ((vars (iota nvars))
	(forbidden (make-hash-table :test #'equal))
	(neighbors (mapcar #'list (iota nvars))))
    (dolist (x vars)
      (dolist (y vars)
	(when (and (< x y) (< (random 1.0) density))
	  (push y (cdr (assoc x neighbors)))
	  (push x (cdr (assoc y neighbors)))
	  (dotimes (a ndomain)
	    (dotimes (b ndomain)
	      (when (< (random 1.0) tightness)
		(setf (gethash (list x y a b) forbidden) t)))))))
    (make-csp :variables vars :domain (iota ndomain) :neighbors neighbors
	      :constraint-fn #'(lambda (x xv y yv)
				 (not (if (< x y)
					  (gethash (list x y xv yv) forbidden)
					(gethash (list y x yv xv) forbidden)))))))

(defun ch06-arc-consistency-agrees? (csp)
  "Do AC-3, AC-3b and AC-4 give the same verdict on CSP, and, when it is
  consistent, the same domains?"
  (let* ((c3 (copy-csp-fresh csp))
	 (c3b (copy-csp-fresh csp))
	 (c4 (copy-csp-fresh csp))
	 (r3 (ac-3 c3))
	 (r3b (ac-3b c3b))
	 (r4 (ac-4 c4)))
    (and (eq r3 r3b) (eq r3 r4)
	 (or (null r3)
	     (every #'(lambda (var)
			(and (ch06-set-equal (csp-curr-domain c3 var)
					     (csp-curr-domain c3b var))
			     (ch06-set-equal (csp-curr-domain c3 var)
					     (csp-curr-domain c4 var))))
		    (csp-variables csp))))))

;;; Random planar maps

(defun ch06-random-planar-map (rows cols)
  "The neighbors alist of a planar map: the cells of a ROWS x COLS grid,
  each adjacent to the cells beside, above and below it, and to one of the
  two diagonals of each 2x2 block, chosen at random (both would cross)."
  (let ((neighbors (mapcar #'list (iota (* rows cols)))))
    (flet ((link (a b)
	     (push b (cdr (assoc a neighbors)))
	     (push a (cdr (assoc b neighbors)))))
      (dotimes (r rows)
	(dotimes (c cols)
	  (let ((v (+ (* r cols) c)))
	    (when (< (+ c 1) cols) (link v (+ v 1)))
	    (when (< (+ r 1) rows) (link v (+ v cols)))
	    (when (and (< (+ c 1) cols) (< (+ r 1) rows))
	      (if (< (random 1.0) 0.5)
		  (link v (+ v cols 1))
		(link (+ v 1) (+ v cols))))))))
    neighbors))

(defun ch06-planar-solvers-agree? (neighbors)
  "On the map NEIGHBORS, do backtracking, forward checking and MAC find a
  valid 4-coloring, does min-conflicts find one too, and do the three
  complete solvers agree on whether 3 colors suffice?"
  (flet ((csp (colors) (make-map-coloring-csp colors neighbors)))
    (let ((four (list (backtracking-search (csp '(R G B Y)))
		      (backtracking-search (csp '(R G B Y))
					   :inference #'forward-checking)
		      (backtracking-search (csp '(R G B Y)) :inference #'mac)
		      (min-conflicts (csp '(R G B Y)))))
	  (three (list (backtracking-search (csp '(R G B)))
		       (backtracking-search (csp '(R G B))
					    :inference #'forward-checking)
		       (backtracking-search (csp '(R G B)) :inference #'mac))))
      (and (every #'(lambda (s) (csp-solution? (csp '(R G B Y)) s)) four)
	   (or (every #'null three)
	       (every #'(lambda (s) (csp-solution? (csp '(R G B)) s))
		      three))))))

;;; Tree-structured CSPs

(defun ch06-tree-solver-without-arc-consistency (csp)
  "TREE-CSP-SOLVER without the pass from the leaves up: give the root its
  first value, and each child the first value consistent with its parent."
  (let ((assignment (make-csp-assignment))
	(root (first (csp-variables csp))))
    (multiple-value-bind (order parents) (csp-topological-sort csp root)
      (csp-support-pruning csp)
      (setf (gethash root assignment) (first (csp-curr-domain csp root)))
      (dolist (Xi (rest order) (csp-assignment->alist csp assignment))
	(multiple-value-bind (value found?)
	    (csp-consistent-child-value (gethash Xi parents) Xi csp assignment)
	  (unless found? (return nil))
	  (setf (gethash Xi assignment) value))))))

(defun ch06-chain-csp ()
  "A chain A - B - C of different values, where only B = 1 extends to C."
  (make-csp :domains '((A 1 2) (B 1 2) (C 2))
	    :neighbors (parse-neighbors "A: B; B: C")
	    :constraint-fn #'different-values-constraint))

;;; Domino tilings

(defun ch06-domino-csp (squares)
  "Tiling the SQUARES (a list of (row col)) with dominoes: each square is
  a variable whose value is the adjacent square that shares its domino."
  (flet ((adjacent (s)
	   (remove-if-not #'(lambda (s2)
			      (= 1 (+ (abs (- (first s) (first s2)))
				      (abs (- (second s) (second s2))))))
			  squares)))
    (let ((adjacency (mapcar #'(lambda (s) (cons s (adjacent s))) squares)))
      (make-csp :variables squares :domains adjacency :neighbors adjacency
		:constraint-fn #'(lambda (x xv y yv)
				   (eq (equal xv y) (equal yv x)))))))

(defun ch06-board (rows cols &optional removed)
  (loop for r below rows
	nconc (loop for c below cols
		    unless (member (list r c) removed :test #'equal)
		    collect (list r c))))

(defun ch06-tiling? (solution)
  "Is every square the partner of its partner?"
  (and solution
       (every #'(lambda (pair)
		  (equal (cdr (assoc (cdr pair) solution :test #'equal))
			 (car pair)))
	      solution)))

(defun ch06-tree-graph? (csp)
  "Is the constraint graph of CSP a tree: connected, with one edge less
  than its variables?"
  (let ((n (length (csp-variables csp))))
    (and (= (- n 1)
	    (/ (reduce #'+ (csp-variables csp)
		       :key #'(lambda (v) (length (csp-var-neighbors csp v))))
	       2))
	 (= n (length (csp-topological-sort csp (first (csp-variables csp))))))))

;;; Binary CSPs from lists of constraints

(defun ch06-binary-csp (domains constraints)
  "A binary CSP from DOMAINS, an alist ((var . values) ...), and
  CONSTRAINTS, a list of (var1 var2 test) where (test val1 val2) says
  whether the values are compatible; the neighbors follow from CONSTRAINTS."
  (let ((neighbors (mapcar #'(lambda (d) (list (car d))) domains))
	(tests (make-hash-table :test #'equal)))
    (dolist (c constraints)
      (destructuring-bind (a b test) c
	(push b (cdr (assoc a neighbors :test #'equal)))
	(push a (cdr (assoc b neighbors :test #'equal)))
	(setf (gethash (cons a b) tests) test
	      (gethash (cons b a) tests)
	      #'(lambda (y x) (funcall test x y)))))
    (make-csp :variables (mapcar #'car domains) :domains domains
	      :neighbors neighbors
	      :constraint-fn #'(lambda (var1 val1 var2 val2)
				 (funcall (gethash (cons var1 var2) tests)
					  val1 val2)))))

(defun ch06-solve (csp)
  "Backtracking search with MRV and forward checking."
  (backtracking-search csp :select-unassigned-variable #'mrv
		       :inference #'forward-checking))

;;; Floor planning, class scheduling and Hamiltonian tours

(defun ch06-disjoint-test (w1 h1 w2 h2)
  "Do rooms W1 x H1 and W2 x H2 with lower-left corners C1 and C2 not
  overlap?"
  #'(lambda (c1 c2)
      (destructuring-bind (x1 y1) c1
	(destructuring-bind (x2 y2) c2
	  (or (<= (+ x1 w1) x2) (<= (+ x2 w2) x1)
	      (<= (+ y1 h1) y2) (<= (+ y2 h2) y1))))))

(defun ch06-floor-plan-csp (width height rooms)
  "Place ROOMS, a list of (w h), by their lower-left corners on a WIDTH x
  HEIGHT plot so that no two overlap; room i is variable i."
  (ch06-binary-csp
   (loop for (w h) in rooms
	 for i from 0
	 collect (cons i (loop for x from 0 to (- width w)
			       nconc (loop for y from 0 to (- height h)
					   collect (list x y)))))
   (loop for (w1 h1) in rooms
	 for i from 0
	 nconc (loop for (w2 h2) in (nthcdr (+ i 1) rooms)
		     for j from (+ i 1)
		     collect (list i j (ch06-disjoint-test w1 h1 w2 h2))))))

(defun ch06-class-test (same-teacher?)
  "Two classes take different (time room) slots, and different times when
  they have the same teacher."
  #'(lambda (a b)
      (and (not (equal a b))
	   (or (not same-teacher?) (not (equal (first a) (first b)))))))

(defun ch06-schedule-csp (teachers times rooms)
  "Class i, taught by the i-th of TEACHERS, gets a (time room) slot."
  (let ((slots (loop for time in times
		     nconc (loop for room in rooms collect (list time room)))))
    (ch06-binary-csp
     (loop for i from 0 below (length teachers) collect (cons i slots))
     (loop for p in teachers
	   for i from 0
	   nconc (loop for q in (nthcdr (+ i 1) teachers)
		       for j from (+ i 1)
		       collect (list i j (ch06-class-test (eq p q))))))))

(defun ch06-tour-test (neighbors consecutive?)
  "Two positions of the tour hold different cities, adjacent in NEIGHBORS
  when the positions are CONSECUTIVE?."
  #'(lambda (a b)
      (and (not (eq a b))
	   (or (not consecutive?)
	       (member b (cdr (assoc a neighbors)))))))

(defun ch06-tour-csp (graph)
  "A Hamiltonian tour of GRAPH (in the format of PARSE-NEIGHBORS): position
  i of the tour, variable i, holds a city, the first one fixed."
  (let* ((neighbors (parse-neighbors graph))
	 (cities (mapcar #'car neighbors))
	 (n (length cities)))
    (ch06-binary-csp
     (loop for i below n
	   collect (cons i (if (= i 0) (list (first cities)) cities)))
     (loop for i below n
	   nconc (loop for j from (+ i 1) below n
		       collect (list i j (ch06-tour-test
					  neighbors
					  (or (= j (+ i 1))
					      (and (= i 0) (= j (- n 1)))))))))))

;;; Conflict-directed backjumping

(defun ch06-backjumping (csp order)
  "Conflict-directed backjumping with the variables in ORDER and the values
  in domain order: return the solution as an alist, or nil, and the number
  of assignments made."
  (let ((assignment nil) (nodes 0))
    (labels
	((culprit (var val i)
	   ;; the earliest variable before VAR in ORDER that rules out VAL
	   (find-if #'(lambda (u)
			(and (member u (csp-var-neighbors csp var)
				     :test #'equal)
			     (not (csp-check csp var val u
					     (cdr (assoc u assignment
							 :test #'equal))))))
		    (subseq order 0 i)))
	 (solve (i)
	   ;; the solution, or nil and the conflict set
	   (if (= i (length order))
	       (values (reverse assignment) nil)
	     (let ((var (nth i order)) (conflicts nil))
	       (dolist (val (csp-domain csp var) (values nil conflicts))
		 (let ((u (culprit var val i)))
		   (if u
		       (pushnew u conflicts :test #'equal)
		     (progn
		       (push (cons var val) assignment)
		       (incf nodes)
		       (multiple-value-bind (solution sub) (solve (+ i 1))
			 (pop assignment)
			 (when solution
			   (return (values solution nil)))
			 (unless (member var sub :test #'equal)
			   ;; VAR is not to blame: jump back over it
			   (return (values nil sub)))
			 (dolist (w sub)
			   (unless (equal w var)
			     (pushnew w conflicts :test #'equal))))))))))))
      (values (solve 0) nodes))))

(defun ch06-order-selector (order)
  "A variable selector that takes the variables in ORDER."
  #'(lambda (assignment csp)
      (declare (ignore csp))
      (find-if-not #'(lambda (var) (csp-assigned? var assignment)) order)))

;;; Cycle cutsets

(defun ch06-forest? (neighbors removed)
  "Is the graph NEIGHBORS, an alist, acyclic without the vertices REMOVED?"
  (let ((parent (make-hash-table :test #'equal)))
    (labels ((root (x)
	       (let ((p (gethash x parent x)))
		 (if (equal p x)
		     x
		   (setf (gethash x parent) (root p))))))
      (loop for (a . bs) in neighbors
	    always (loop for b in bs
			 always (or (not (string< (symbol-name a)
						  (symbol-name b)))
				    (member a removed) (member b removed)
				    (let ((ra (root a)) (rb (root b)))
				      (and (not (equal ra rb))
					   (setf (gethash ra parent) rb)))))))))

(defun ch06-subsets (xs k)
  "The subsets of XS with K elements, in the order of XS."
  (cond ((= k 0) (list nil))
	((< (length xs) k) nil)
	(t (append (mapcar #'(lambda (s) (cons (first xs) s))
			   (ch06-subsets (rest xs) (- k 1)))
		   (ch06-subsets (rest xs) k)))))

(defun ch06-cycle-cutset (neighbors)
  "A smallest cycle cutset, trying the subsets of 0, 1, 2, ... vertices."
  (let ((vars (mapcar #'car neighbors)))
    (loop for k from 0 to (length vars)
	  do (dolist (s (ch06-subsets vars k))
	       (when (ch06-forest? neighbors s)
		 (return-from ch06-cycle-cutset s))))))

(defun ch06-min-cutset-size (neighbors)
  "The size of a smallest cycle cutset, by trying every subset."
  (let ((vars (mapcar #'car neighbors)))
    (loop for mask below (expt 2 (length vars))
	  for s = (loop for v in vars
			for i from 0
			when (logbitp i mask) collect v)
	  when (ch06-forest? neighbors s)
	    minimize (length s))))

(defun ch06-cutset-minimal? (graph)
  (let* ((neighbors (parse-neighbors graph))
	 (cutset (ch06-cycle-cutset neighbors)))
    (and (ch06-forest? neighbors cutset)
	 (= (length cutset) (ch06-min-cutset-size neighbors)))))

;;;; Helpers for the values of the community answers

(defun ch06-revise-in-order (assignment)
  "The domains of the Australia CSP with the variables of ASSIGNMENT fixed,
  after revising the arcs in the order of the community answer."
  (let ((csp (make-australia-csp)))
    (loop for (var . val) in assignment
	  do (setf (gethash var (csp-domains csp)) (list val)))
    (csp-support-pruning csp)
    (loop for (xi xj) in '((SA WA) (SA V) (NT WA) (NT SA) (NSW V) (NSW SA)
			   (Q SA) (Q NT) (Q NSW))
	  do (csp-revise csp xi xj nil))
    (mapcar #'(lambda (var) (cons var (csp-curr-domain csp var)))
	    '(SA WA NT Q NSW V T))))

(defun ch06-two-two-four-solutions ()
  "The values of TWO in the solutions of TWO + TWO = FOUR, by brute force."
  (let ((solutions nil))
    (dotimes (tt 10)
      (dotimes (w 10)
	(dotimes (o 10)
	  (dotimes (f 10)
	    (dotimes (u 10)
	      (dotimes (r 10)
		(when (and (/= tt 0) (/= f 0)
			   (= 6 (length (remove-duplicates (list tt w o f u r))))
			   (= (* 2 (+ (* 100 tt) (* 10 w) o))
			      (+ (* 1000 f) (* 100 o) (* 10 u) r)))
		  (push (+ (* 100 tt) (* 10 w) o) solutions))))))))
    (sort solutions #'<)))

(deftest exercises-ch06
  "Test the exercises of chapter 6"

  ;; 6-Constraint-Satisfaction-Problems/ex_1
  "ch06-ex01: the solutions of the Australia CSP, counted by brute force:"
  "none with 2 colors, some with 3 and 4; backtracking fails exactly with 2."
  ((length (ch06-all-solutions (make-australia-csp '(R G)))) 0)
  ((length (ch06-all-solutions (make-australia-csp '(R G B)))) (> * 0))
  ((length (ch06-all-solutions (make-australia-csp '(R G B Y)))) (> * 0))
  ((backtracking-search (make-australia-csp '(R G))) nil)
  ((setq ch06-csp (make-australia-csp '(R G B))))
  ((backtracking-search ch06-csp) (csp-solution? ch06-csp *))
  ((setq ch06-csp (make-australia-csp '(R G B Y))))
  ((backtracking-search ch06-csp) (csp-solution? ch06-csp *))

  ;; 6-Constraint-Satisfaction-Problems/ex_2
  "ch06-ex02: k knights on an n x n board: backtracking places the most"
  "knights found by brute force, and fails with one more."
  ((setq ch06-k (ch06-max-knights 3)) (> * 0))
  ((setq ch06-csp (ch06-make-knights-csp ch06-k 3)))
  ((backtracking-search ch06-csp) (csp-solution? ch06-csp *))
  ((backtracking-search (ch06-make-knights-csp (+ ch06-k 1) 3)) nil)
  ((setq ch06-k (ch06-max-knights 4)) (> * 0))
  ((setq ch06-csp (ch06-make-knights-csp ch06-k 4)))
  ((backtracking-search ch06-csp :inference #'forward-checking)
   (csp-solution? ch06-csp *))
  ((backtracking-search (ch06-make-knights-csp (+ ch06-k 1) 4)
			:inference #'forward-checking)
   nil)
  "ceil(n^2 / 2) for n >= 3, and all 4 squares for n = 2, as in the"
  "community answer"
  ((list (ch06-max-knights 2) (ch06-max-knights 3) (ch06-max-knights 4))
   '(4 5 8))

  ;; 6-Constraint-Satisfaction-Problems/ex_3
  "ch06-ex03: backtracking on the crossword with a variable per word fills"
  "every slot with a word of its list, and the crossing letters agree."
  ((setq ch06-ncsp (make-word-crossword-csp)))
  ((setq ch06-csp (ch06-nary->binary ch06-ncsp)))
  ((backtracking-search ch06-csp :select-unassigned-variable #'mrv
			:inference #'forward-checking)
   (and (= (length *) 5)
	(every #'(lambda (pair)
		   (member (cdr pair)
			   (cdr (assoc (car pair) (nary-csp-domains ch06-ncsp)))
			   :test #'equal))
	       *)
	(nary-csp-consistent? ch06-ncsp *)))

  ;; 6-Constraint-Satisfaction-Problems/ex_4
  "ch06-ex04: floor planning, class scheduling and Hamiltonian tours as"
  "CSPs: the solutions satisfy every constraint, infeasible instances fail."
  ((setq ch06-csp (ch06-floor-plan-csp 4 3 '((2 2) (2 2) (4 1)))))
  ((ch06-solve ch06-csp) (csp-solution? ch06-csp *))
  ((ch06-solve (ch06-floor-plan-csp 3 3 '((2 2) (2 2)))) nil)
  ((setq ch06-csp (ch06-schedule-csp '(P1 P1 P2 P2 P3) '(9 10) '(r1 r2 r3))))
  ((ch06-solve ch06-csp) (csp-solution? ch06-csp *))
  ((backtracking-search (ch06-schedule-csp '(P1 P1 P1) '(9 10) '(r1 r2)))
   nil)
  ((setq ch06-csp (ch06-tour-csp "A: B E; B: C D; C: D; D: E")))
  ((backtracking-search ch06-csp :inference #'forward-checking)
   (csp-solution? ch06-csp *))
  "D hangs on A alone, so there is no tour:"
  ((backtracking-search (ch06-tour-csp "A: B C D; B: C")) nil)

  ;; 6-Constraint-Satisfaction-Problems/ex_5
  "ch06-ex05: backtracking with forward checking, MRV and LCV solves"
  "TWO + TWO = FOUR with distinct digits and the column sums."
  ((setq ch06-ncsp (make-two-two-four-csp)))
  ((ch06-nary-backtracking ch06-ncsp)
   (and * (two-two-four-solution? *) (nary-csp-consistent? ch06-ncsp *)))
  "The puzzle has 7 solutions, among them 734 + 734 = 1468, as in the"
  "community answer"
  ((ch06-two-two-four-solutions) '(734 765 836 846 867 928 938))

  ;; 6-Constraint-Satisfaction-Problems/ex_6
  "ch06-ex06: with an auxiliary variable for the pair (A, B), A + B = C"
  "becomes a binary CSP whose solutions, projected on A, B and C, are"
  "those of the ternary constraint."
  ((multiple-value-setq (ch06-ncsp ch06-csp) (ch06-make-sum-csps '(0 1 2 3))))
  ((mapcar #'(lambda (s) (remove 'P s :key #'car))
	   (ch06-all-solutions ch06-csp))
   (ch06-set-equal * (ch06-nary-solutions ch06-ncsp)))
  ((length (ch06-nary-solutions ch06-ncsp)) 10)
  ((backtracking-search ch06-csp)
   (nary-csp-consistent? ch06-ncsp (remove 'P * :key #'car)))

  ;; 6-Constraint-Satisfaction-Problems/ex_7
  "ch06-ex07: the solution of the Zebra CSP has no conflict, and it is"
  "unique: excluding its house for any one attribute leaves no solution."
  ((multiple-value-setq (ch06-solution ch06-csp) (ch06-zebra-without nil nil)))
  ((csp-solution? ch06-csp ch06-solution) *)
  "The Japanese owns the zebra and the Norwegian drinks water, as in the"
  "community answer"
  ((mapcar #'(lambda (var) (cdr (assoc var ch06-solution)))
	   '(Zebra Japanese Water Norwegian Blue))
   '(5 5 1 1 2))
  ((remove-if #'(lambda (pair) (null (ch06-zebra-without (car pair) (cdr pair))))
	      ch06-solution)
   nil)

  ;; 6-Constraint-Satisfaction-Problems/ex_8
  "ch06-ex08: conflict-directed backjumping colours the graph with no more"
  "assignments than chronological backtracking in the same order."
  ((setq ch06-graph "A1: A2 H; A2: A3 H; A3: A4 H; A4: H; H: T; T: F1 F2"))
  ((setq ch06-order '(A1 H A4 F1 A2 F2 A3 T)))
  ((setq ch06-csp (make-map-coloring-csp '(R G B) ch06-graph)))
  ((setq ch06-cbj (multiple-value-list
		   (ch06-backjumping ch06-csp ch06-order)))
   (csp-solution? ch06-csp (first *)))
  ((setq ch06-bt (make-map-coloring-csp '(R G B) ch06-graph)))
  ((backtracking-search ch06-bt :select-unassigned-variable
		       (ch06-order-selector ch06-order))
   (csp-solution? ch06-bt *))
  ((<= (second ch06-cbj) (csp-nassigns ch06-bt)) t)
  "With two colours the odd cycle A1 A2 H cannot be coloured:"
  ((ch06-backjumping (make-map-coloring-csp '(R G) ch06-graph) ch06-order)
   nil)

  ;; 6-Constraint-Satisfaction-Problems/ex_10
  "ch06-ex10: on random planar maps, backtracking, forward checking, MAC"
  "and min-conflicts find 4-colorings, and agree on 3-colorability."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 10)) t))
  ((loop repeat 8 always (ch06-planar-solvers-agree?
			  (ch06-random-planar-map 4 4)))
   t)

  ;; 6-Constraint-Satisfaction-Problems/ex_11
  "ch06-ex11: AC-3 on Australia with WA = green and V = red wipes out a"
  "domain."
  ((setq ch06-csp (make-australia-csp)))
  ((progn (setf (gethash 'WA (csp-domains ch06-csp)) '(G)
		(gethash 'V (csp-domains ch06-csp)) '(R))
	  (ac-3 ch06-csp))
   nil)
  "As in the community answer: the revisions in the order of the answer"
  "empty Q"
  ((ch06-revise-in-order '((WA . G) (V . R)))
   '((SA B) (WA G) (NT R) (Q) (NSW G) (V R) (T R G B)))
  ((some #'(lambda (var) (null (csp-curr-domain ch06-csp var)))
	 (csp-variables ch06-csp))
   *)

  ;; 6-Constraint-Satisfaction-Problems/ex_12
  "ch06-ex12: AC-3 on Australia with WA = red and V = blue wipes out a"
  "domain."
  ((setq ch06-csp (make-australia-csp)))
  ((progn (setf (gethash 'WA (csp-domains ch06-csp)) '(R)
		(gethash 'V (csp-domains ch06-csp)) '(B))
	  (ac-3 ch06-csp))
   nil)
  "As in the community answer: the revisions in the order of the answer"
  "empty Q"
  ((ch06-revise-in-order '((WA . R) (V . B)))
   '((SA G) (WA R) (NT B) (Q) (NSW R) (V B) (T R G B)))
  ((some #'(lambda (var) (null (csp-curr-domain ch06-csp var)))
	 (csp-variables ch06-csp))
   *)

  ;; 6-Constraint-Satisfaction-Problems/ex_14
  "ch06-ex14: on random binary CSPs, AC-4 prunes the same values as AC-3"
  "and AC-3b."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 14)) t))
  ((loop for tightness in '(0.2 0.4 0.6)
	 always (loop repeat 15
		      always (ch06-arc-consistency-agrees?
			      (ch06-random-binary-csp 6 4 0.5 tightness))))
   t)

  ;; 6-Constraint-Satisfaction-Problems/ex_15
  "ch06-ex15: the tree CSP solver solves a chain that assigning from the"
  "root down, without arc consistency from the leaves up, gets stuck on."
  ((setq ch06-csp (ch06-chain-csp)))
  ((tree-csp-solver ch06-csp) (csp-solution? ch06-csp *))
  ((ch06-tree-solver-without-arc-consistency (ch06-chain-csp)) nil)
  "The chain of the community answer, A in {2, 1}, B in {1, 2}, C in {1}:"
  "the tree solver returns A = 1, B = 2, C = 1"
  ((tree-csp-solver (make-csp :domains '((A 2 1) (B 1 2) (C 1))
			      :neighbors (parse-neighbors "A: B; B: C")
			      :constraint-fn #'different-values-constraint))
   (equal (mapcar #'(lambda (v) (cdr (assoc v *))) '(A B C)) '(1 2 1)))

  ;; 6-Constraint-Satisfaction-Problems/ex_16
  "ch06-ex16: min-conflicts on the easy Sudoku returns nil or a solution"
  "that keeps the given digits."
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 16)) t))
  ((setq ch06-csp (make-sudoku-csp *easy-sudoku*)))
  "The puzzle has 32 given digits, as in the community answer"
  ((count-if #'digit-char-p *easy-sudoku*) 32)
  ((min-conflicts ch06-csp :max-steps 2000)
   (or (null *)
       (and (csp-solution? ch06-csp *)
	    (every #'(lambda (cell)
		       (let ((d (digit-char-p (char *easy-sudoku* cell))))
			 (or (null d) (= d (cdr (assoc cell *))))))
		   (iota 81)))))

  ;; 6-Constraint-Satisfaction-Problems/ex_19
  "ch06-ex19: the cycle cutset found leaves a forest and is as small as"
  "any found by brute force; fixing SA, the tree solver colours the rest."
  ((every #'ch06-cutset-minimal?
	  (list *australia-neighbors* "A: B; B: C; C: D; D: E; E: A"
		"A: B C D; B: C D; C: D" "A: B C; B: C; C: D E; D: E"
		"A: B; B: C; D: "))
   t)
  ((ch06-cycle-cutset (parse-neighbors *australia-neighbors*)) '(SA))
  "As in the community answer (and SA above): the smallest cutsets of"
  "Australia, of the complete graph on 5 vertices and of two triangles"
  ((mapcar #'(lambda (graph) (length (ch06-cycle-cutset (parse-neighbors graph))))
	   (list *australia-neighbors* "A: B C D E; B: C D E; C: D E; D: E"
		 "A: B C; B: C; D: E F; E: F"))
   '(1 3 2))
  ((setq ch06-csp
	 (make-csp :variables '(WA NT Q NSW V) :domain '(G B)
		   :neighbors (loop for (v . ns)
				    in (parse-neighbors *australia-neighbors*)
				    unless (eq v 'SA)
				    collect (cons v (remove 'SA ns)))
		   :constraint-fn #'different-values-constraint)))
  ((tree-csp-solver ch06-csp)
   (csp-solution? (make-australia-csp)
		  (list* (cons 'SA 'R) (cons 'T 'G) *)))

  ;; 6-Constraint-Satisfaction-Problems/ex_20
  "ch06-ex20: dominoes as a CSP over the squares tile a 2x5 board, cannot"
  "tile the 4x4 board without two opposite corners, and a 1x6 strip has a"
  "tree as constraint graph (a 2x3 board does not)."
  ((setq ch06-csp (ch06-domino-csp (ch06-board 2 5))))
  ((backtracking-search ch06-csp :inference #'forward-checking)
   (and (csp-solution? ch06-csp *) (ch06-tiling? *)))
  ((backtracking-search (ch06-domino-csp (ch06-board 4 4 '((0 0) (3 3))))
			:inference #'forward-checking)
   nil)
  ((ch06-tree-graph? (ch06-domino-csp (ch06-board 1 6))) t)
  ((ch06-tree-graph? (ch06-domino-csp (ch06-board 2 3))) nil)
  "As in the community answer: 8 tilings of the 2x5 board, and one of the"
  "row of 6 squares, the one the tree solver finds"
  ((length (ch06-all-solutions (ch06-domino-csp (ch06-board 2 5)))) 8)
  ((ch06-all-solutions (ch06-domino-csp (ch06-board 1 6)))
   (and (= (length *) 1)
	(ch06-set-equal (first *)
			(tree-csp-solver (ch06-domino-csp (ch06-board 1 6))))
	(ch06-set-equal (first *)
			(loop for c below 6
			      collect (cons (list 0 c)
					    (list 0 (if (evenp c) (+ c 1)
						      (- c 1))))))))
  )

