;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/test-exercises-ch4e6.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 6

;;; Helpers on the binary CSPs of csp-4e.lisp

(defun ch4e6-all-neighbors (variables)
  (mapcar #'(lambda (v) (cons v (remove v variables :test #'equal))) variables))

(defun ch4e6-different (var1 val1 var2 val2)
  (declare (ignore var1 var2))
  (not (equal val1 val2)))

(defun ch4e6-solutions (csp)
  "All the complete consistent assignments, as alists, by enumeration (the
  first variable varying slowest)."
  (labels ((extend (vars partial)
	     (if (null vars)
		 (let ((solution (reverse partial)))
		   (when (csp-solution? csp solution) (list solution)))
	       (loop for value in (csp-domain csp (first vars))
		     append (extend (rest vars) (acons (first vars) value partial))))))
    (extend (csp-variables csp) nil)))

(defun ch4e6-arc-consistent? (csp)
  (every #'(lambda (var1)
	     (every #'(lambda (var2)
			(every #'(lambda (val1)
				   (some #'(lambda (val2)
					     (funcall (csp-constraint-fn csp) var1 val1 var2 val2))
					 (csp-curr-domain csp var2)))
			       (csp-curr-domain csp var1)))
		    (csp-var-neighbors csp var1)))
	 (csp-variables csp)))

(defun ch4e6-assignment (&rest pairs)
  "A CSP assignment (a hash table) with the given variables and values."
  (let ((assignment (make-csp-assignment)))
    (loop for (var value) on pairs by #'cddr
	  do (setf (gethash var assignment) value))
    assignment))

(defun ch4e6-random-csp (n d density tightness)
  "A random binary CSP: each pair of variables is constrained with
  probability DENSITY, and each constraint forbids a fraction TIGHTNESS of
  the value pairs."
  (let ((allowed (make-hash-table :test #'equal))
	(neighbors (mapcar #'list (iota n)))
	(pairs (loop for x below d append (loop for y below d collect (list x y)))))
    (loop for a below n
	  do (loop for b from (+ a 1) below n
		   do (when (< (random 1.0) density)
			(let ((ok (subseq (ch4e6-shuffle pairs) 0
					  (round (* (length pairs) (- 1 tightness))))))
			  (setf (gethash (list a b) allowed) ok
				(gethash (list b a) allowed)
				(mapcar #'reverse ok))
			  (push b (cdr (assoc a neighbors)))
			  (push a (cdr (assoc b neighbors)))))))
    (make-csp :variables (iota n)
	      :domain (iota d)
	      :neighbors (mapcar #'(lambda (entry) (cons (car entry) (reverse (cdr entry))))
				 neighbors)
	      :constraint-fn #'(lambda (var1 val1 var2 val2)
				 (member (list val1 val2) (gethash (list var1 var2) allowed)
					 :test #'equal)))))

(defun ch4e6-shuffle (list)
  "A random permutation of LIST."
  (let ((v (coerce list 'vector)))
    (loop for i from (- (length v) 1) downto 1
	  do (rotatef (aref v i) (aref v (random (+ i 1)))))
    (coerce v 'list)))

(defun ch4e6-ac3-domains (csp &optional arcs)
  "The domains left by AC-3 with the queue in the given order, NIL if it
  finds the CSP inconsistent (it then stops at once, with domains that
  depend on the order)."
  (setf (csp-curr-domains csp) nil)
  (when (ac-3 csp :queue arcs :arc-heuristic #'no-arc-heuristic)
    (mapcar #'(lambda (v) (cons v (sort (copy-list (csp-curr-domain csp v)) #'<)))
	    (csp-variables csp))))

(defun ch4e6-curr-domains (csp)
  (mapcar #'(lambda (v) (cons v (copy-list (csp-curr-domain csp v))))
	  (csp-variables csp)))

(defun ch4e6-subset? (a b)
  (every #'(lambda (x) (member x b :test #'equal)) a))

(defun ch4e6-same-set? (a b)
  (and (ch4e6-subset? a b) (ch4e6-subset? b a)))

;;; The Futoshiki of the figure

(defparameter *ch4e6-less*
  '(((1 1) (1 2)) ((1 3) (2 3)) ((1 4) (2 4)) ((3 2) (2 2)) ((3 2) (4 2)))
  "X11 < X12, X13 < X23, X14 < X24, X32 < X22 and X32 < X42.")

(defun ch4e6-futoshiki ()
  "The 4x4 Futoshiki of the figure, a cell (i j) for X_ij, with X34 = 3 and
  X43 = 2 as unary constraints on the domains."
  (let ((cells (loop for i from 1 to 4 append (loop for j from 1 to 4 collect (list i j)))))
    (flet ((same-line? (A B)
	     (or (= (first A) (first B)) (= (second A) (second B))))
	   (less? (A B) (member (list A B) *ch4e6-less* :test #'equal)))
      (make-csp :variables cells
		:domains (mapcar #'(lambda (c)
				     (cons c (cond ((equal c '(3 4)) (list 3))
						   ((equal c '(4 3)) (list 2))
						   (t (list 1 2 3 4)))))
				 cells)
		:neighbors (mapcar #'(lambda (c)
				       (cons c (remove-if-not
						#'(lambda (d) (and (not (equal c d))
								   (same-line? c d)))
						cells)))
				   cells)
		:constraint-fn #'(lambda (var1 val1 var2 val2)
				   (not (or (and (same-line? var1 var2) (= val1 val2))
					    (and (less? var1 var2) (>= val1 val2))
					    (and (less? var2 var1) (>= val2 val1)))))))))

;;; The restaurant CSP

(defun ch4e6-restaurant ()
  "Unary constraints as domains: B in {P, R}, C /= S, D /= Q."
  (make-csp :domains '((A P Q R S) (B P R) (C P Q R) (D P R S))
	    :neighbors '((A B C) (B A C) (C A B D) (D C))
	    :constraint-fn #'(lambda (var1 val1 var2 val2)
			       (if (or (and (eq var1 'A) (eq var2 'C))
				       (and (eq var1 'C) (eq var2 'A)))
				   (eq val1 val2)
				 (not (eq val1 val2))))))

;;; Cutset conditioning on a cycle

(defun ch4e6-cutset-conditioning (csp X)
  "Solve a CSP whose graph is a tree once X is removed: for each value of X,
  keep the values of its neighbors consistent with it and solve the rest
  as a tree."
  (let ((rest (remove X (csp-variables csp) :test #'equal)))
    (dolist (value (csp-domain csp X) nil)
      (let* ((tree (make-csp
		    :variables rest
		    :domains (mapcar #'(lambda (v)
					 (cons v (remove-if-not
						  #'(lambda (y)
						      (or (not (member v (csp-var-neighbors csp X)
								       :test #'equal))
							  (funcall (csp-constraint-fn csp) X value v y)))
						  (csp-domain csp v))))
				     rest)
		    :neighbors (mapcar #'(lambda (v)
					   (cons v (remove X (csp-var-neighbors csp v)
							   :test #'equal)))
				       rest)
		    :constraint-fn (csp-constraint-fn csp)))
	     (assignment (tree-csp-solver tree)))
	(when assignment
	  (return (append assignment (list (cons X value)))))))))

(defun ch4e6-cycle-csp (n d constraint-fn)
  (make-csp :variables (iota n)
	    :domain (iota d)
	    :neighbors (loop for i below n
			     collect (list i (mod (- i 1) n) (mod (+ i 1) n)))
	    :constraint-fn constraint-fn))

(defun ch4e6-random-cycle-csp (n d)
  (let ((allowed (make-hash-table :test #'equal)))
    (dotimes (i n)
      (let ((ok (loop for a below d
		      append (loop for b below d
				   when (< (random 1.0) 0.6) collect (list a b)))))
	(setf (gethash (list i (mod (+ i 1) n)) allowed) ok
	      (gethash (list (mod (+ i 1) n) i) allowed) (mapcar #'reverse ok))))
    (ch4e6-cycle-csp n d #'(lambda (var1 val1 var2 val2)
			     (member (list val1 val2) (gethash (list var1 var2) allowed)
				     :test #'equal)))))

;;; Planning as a CSP on the map of Romania

(defun ch4e6-plan-as-csp (problem states T-steps)
  "The CSP of the authors' answer with S_t+1 = Result(S_t, A_t) made binary:
  Z_t is the pair (S_t A_t), Z_0 starts in the initial state and Z_T-1
  reaches a goal.  Return the list of the actions, or NIL."
  (flet ((result (state action)
	   (if (eq action 'noop) state action)))
    (let* ((variables (iota T-steps))
	   (domains (mapcar
		     #'(lambda (tt)
			 (cons tt (loop for s in states
					append (loop for a in (append (mapcar #'car (successors problem s))
								      (list 'noop))
						     when (and (or (> tt 0)
								   (eq s (problem-initial-state problem)))
							       (or (< tt (- T-steps 1))
								   (goal-test problem (result s a))))
						       collect (list s a)))))
		     variables))
	   (csp (make-csp :variables variables
			  :domains domains
			  :neighbors (mapcar #'(lambda (tt)
						 (cons tt (remove-if-not
							   #'(lambda (u) (< -1 u T-steps))
							   (list (- tt 1) (+ tt 1)))))
					     variables)
			  :constraint-fn #'(lambda (var1 val1 var2 val2)
					     (when (> var1 var2)
					       (rotatef var1 var2)
					       (rotatef val1 val2))
					     (eq (first val2)
						 (result (first val1) (second val1)))))))
      (multiple-value-bind (solution found)
	  (backtracking-search csp :inference #'forward-checking)
	(when found
	  (mapcar #'(lambda (pair) (second (cdr pair))) solution))))))

(defun ch4e6-plan-reaches-goal? (problem plan)
  (let ((state (problem-initial-state problem)))
    (dolist (action plan)
      (unless (eq action 'noop) (setf state action)))
    (goal-test problem state)))

(deftest exercises-ch4e6
  "Test the exercises new in the 4th edition, chapter 6"

  ;; 4e6-Constraint-Satisfaction-Problems/ex_1
  ;; 4e/6/MDBS
  "ch4e6-ex01: the seating CSP, with the unary constraint on G written as a"
  "binary one: backtracking finds one of its solutions"
  ((setq ch4e6-people
	 (make-csp :domain '(1 2 3 4 5 6)
		   :neighbors (ch4e6-all-neighbors '(M D B S T G))
		   :constraint-fn
		   #'(lambda (var1 val1 var2 val2)
		       (and (/= val1 val2)
			    (not (and (eq var1 'G) (not (member val1 '(1 6)))))
			    (not (and (eq var2 'G) (not (member val2 '(1 6)))))
			    (if (member (list var1 var2)
					'((B M) (M B) (B D) (D B) (S T) (T S))
					:test #'equal)
				(= (abs (- val1 val2)) 1)
			      t))))))
  ((setq ch4e6-solution (backtracking-search ch4e6-people)))
  ((member ch4e6-solution (ch4e6-solutions ch4e6-people) :test #'equal)
   (not (null *)))
  ((flet ((v (x) (cdr (assoc x ch4e6-solution))))
     (and (member (v 'G) '(1 6))
	  (= (abs (- (v 'S) (v 'T))) 1)
	  (< (min (v 'M) (v 'D)) (v 'B) (max (v 'M) (v 'D)))))
   (not (null *)))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_2
  ;; 4e/6/XYAC
  "ch4e6-ex02: revising X against Y leaves exactly the values with a support"
  "in Y, and Y is untouched"
  ((let* ((constraint #'(lambda (var1 val1 var2 val2)
			  (declare (ignore var2))
			  (destructuring-bind (x y) (if (eq var1 'X)
							(list val1 val2)
						      (list val2 val1))
			    (and (< x y) (> (+ x y) 8)))))
	  (csp (make-csp :domains '((X 1 2 3 4 5 6) (Y 2 4 6))
			 :neighbors '((X Y) (Y X)) :constraint-fn constraint)))
     (csp-support-pruning csp)
     (csp-revise csp 'X 'Y nil)
     (list (equal (csp-curr-domain csp 'X)
		  (remove-if-not #'(lambda (x)
				     (some #'(lambda (y) (funcall constraint 'X x 'Y y))
					   '(2 4 6)))
				 '(1 2 3 4 5 6)))
	   (csp-curr-domain csp 'Y)))
   '(t (2 4 6)))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_3
  ;; 4e/6/CPTF
  "ch4e6-ex03: (viii) false, as in the authors' answer: any order of the"
  "queue gives the same domains; (vi) true: what forward checking removes"
  "after X0 = x, arc consistency removes too"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 3)) t))
  ((loop repeat 50
	 always (let* ((csp (ch4e6-random-csp 6 3 0.5 0.4))
		       (arcs (csp-all-arcs csp))
		       (domains (ch4e6-ac3-domains csp arcs)))
		  (and (loop repeat 3
			     always (progn (setf arcs (ch4e6-shuffle arcs))
					   (equal (ch4e6-ac3-domains csp arcs) domains)))
		       (loop for x in (csp-domain csp 0)
			     always (let ((fc nil))
				      (setf (csp-curr-domains csp) nil)
				      (csp-support-pruning csp)
				      (forward-checking csp 0 x (ch4e6-assignment 0 x) nil)
				      (setf fc (ch4e6-curr-domains csp))
				      (setf (csp-curr-domains csp) nil)
				      (csp-support-pruning csp)
				      (setf (gethash 0 (csp-curr-domains csp)) (list x))
				      (or (not (ac-3 csp :arc-heuristic #'no-arc-heuristic))
					  (every #'(lambda (v)
						     (ch4e6-subset? (csp-curr-domain csp v)
								    (cdr (assoc v fc))))
						 (csp-variables csp))))))))
   t)
  "(vii) false: on the chain X - Y - Z with X /= Y and Y /= Z, after X = 1"
  "arc consistency removes 1 from Z (through Y = {2}), forward checking"
  "does not; (i) false: so the CSP is not arc consistent after forward"
  "checking"
  ((let ((chain (make-csp :domain '(1 2) :neighbors '((X Y) (Y X Z) (Z Y))
			  :constraint-fn #'ch4e6-different)))
     (csp-support-pruning chain)
     (forward-checking chain 'X 1 (ch4e6-assignment 'X 1) nil)
     (list (csp-curr-domain chain 'Z)
	   (ch4e6-arc-consistent? chain)
	   (progn (setf (gethash 'X (csp-curr-domains chain)) (list 1))
		  (ac-3 chain :arc-heuristic #'no-arc-heuristic)
		  (csp-curr-domain chain 'Z))))
   '((1 2) nil (1)))
  "(iv) true: two search algorithms can return different solutions"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 3)) t))
  ((let* ((colors (make-csp :domain '(1 2 3) :neighbors '((A B) (B A) (C))
			    :constraint-fn #'ch4e6-different))
	  (found (list (backtracking-search colors)
		       (backtracking-search colors :order-domain-values #'lcv))))
     (dotimes (i 20)
       (push (min-conflicts colors) found))
     (length (remove-duplicates found :test #'equal)))
   (> * 1))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_4
  ;; 4e/6/FUTO
  "ch4e6-ex04: the Futoshiki is solved; (b) the two arcs between X14 and"
  "X24 alone keep the values AC-3 keeps there; (c)-(e) arc consistency"
  "keeps the solution and agrees with AC-4"
  ((setq ch4e6-futo (ch4e6-futoshiki)
	 ch4e6-futo-solution (backtracking-search (ch4e6-futoshiki)
						  :select-unassigned-variable #'mrv
						  :inference #'forward-checking)))
  ((csp-solution? (ch4e6-futoshiki) ch4e6-futo-solution) t)
  ((let ((local (ch4e6-futoshiki)))
     (csp-support-pruning local)
     (dotimes (i 2)
       (csp-revise local '(1 4) '(2 4) nil)
       (csp-revise local '(2 4) '(1 4) nil))
     (list (not (null (ac-3 ch4e6-futo)))
	   (ch4e6-arc-consistent? ch4e6-futo)
	   (every #'(lambda (v) (ch4e6-subset? (csp-curr-domain ch4e6-futo v)
					       (csp-curr-domain local v)))
		  '((1 4) (2 4)))))
   '(t t t))
  ((every #'(lambda (pair) (member (cdr pair) (csp-curr-domain ch4e6-futo (car pair))))
	  ch4e6-futo-solution)
   t)
  ((let ((other (ch4e6-futoshiki)))
     (ac-4 other)
     (every #'(lambda (v) (equal (sort (copy-list (csp-curr-domain other v)) #'<)
				 (sort (copy-list (csp-curr-domain ch4e6-futo v)) #'<)))
	    (csp-variables ch4e6-futo)))
   t)

  ;; 4e6-Constraint-Satisfaction-Problems/ex_5
  ;; 4e/6/ABCT
  "ch4e6-ex05: on the triangle with two colors, AC-3 and AC-4 agree and"
  "find no inconsistency, though there is no solution; with A = 1, arc"
  "consistency removes 1 from B"
  ((flet ((triangle (domains)
	    (make-csp :domains domains :neighbors (ch4e6-all-neighbors '(A B C))
		      :constraint-fn #'ch4e6-different)))
     (let* ((two '((A 1 2) (B 1 2) (C 1 2)))
	    (csp (triangle two))
	    (consistent (not (null (ac-3 csp))))
	    (other (triangle two)))
       (list (eq (not (null (ac-4 other))) consistent)
	     (every #'(lambda (v) (equal (sort (copy-list (csp-curr-domain csp v)) #'<)
					 (sort (copy-list (csp-curr-domain other v)) #'<)))
		    '(A B C))
	     (eq (ch4e6-arc-consistent? csp) consistent)
	     (eq (nth-value 1 (backtracking-search (triangle two)))
		 (not (null (ch4e6-solutions (triangle two)))))
	     (let ((csp (triangle '((A 1) (B 1 2 3) (C 2 3)))))
	       (and (ac-3 csp) (ch4e6-curr-domains csp))))))
   '(t t t t ((A 1) (B 2 3) (C 2 3))))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_7
  ;; 4e/6/RCSP
  "ch4e6-ex07: the solving effort is low at both ends and peaks in a"
  "critical range of the ratio of constraints to variables, as in the"
  "authors' answer"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 7)) t))
  ((let* ((n 15)
	  (ratios '(0.5 1 1.5 2 3 4 7))
	  (work (mapcar #'(lambda (r)
			    (loop repeat 20
				  sum (let ((csp (ch4e6-random-csp
						  n 3 (min 1 (/ r (/ (- n 1) 2))) 0.33)))
					(backtracking-search csp)
					(csp-nassigns csp))))
			ratios))
	  (most (reduce #'max work))
	  (peak (position most work)))
     (and (< 0 peak (- (length ratios) 1))
	  (< (first work) (/ most 2))
	  (< (car (last work)) (/ most 2))))
   (not (null *)))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_8
  ;; 4e/6/BCTA
  "ch4e6-ex08: (b) backtracking in alphabetical order returns the first"
  "solution in that order; (c) forward checking after A = P removes exactly"
  "the values that clash with it; (d) the conflicts of B are its violated"
  "constraints, and min-conflicts takes the fewest"
  ((equal (backtracking-search (ch4e6-restaurant))
	  (first (ch4e6-solutions (ch4e6-restaurant))))
   t)
  ((let ((csp (ch4e6-restaurant))
	 (removals (make-csp-removals)))
     (csp-support-pruning csp)
     (forward-checking csp 'A 'P (ch4e6-assignment 'A 'P) removals)
     (let ((removed (coerce removals 'list))
	   (clashing (loop for var in (csp-var-neighbors csp 'A)
			   append (loop for val in (csp-domain csp var)
					unless (funcall (csp-constraint-fn csp) 'A 'P var val)
					  collect (cons var val)))))
       (and (= (length removed) (length clashing))
	    (ch4e6-same-set? removed clashing))))
   t)
  ((let ((csp (ch4e6-restaurant))
	 (current (ch4e6-assignment 'A 'P 'B 'P 'C 'P 'D 'P)))
     (and (every #'(lambda (b)
		     (= (csp-nconflicts csp 'B b current)
			(count-if-not #'(lambda (X)
					  (funcall (csp-constraint-fn csp) 'B b X
						   (gethash X current)))
				      (csp-var-neighbors csp 'B))))
		 (csp-domain csp 'B))
	  (= (csp-nconflicts csp 'B (csp-min-conflicts-value csp 'B current) current)
	     (reduce #'min (mapcar #'(lambda (b) (csp-nconflicts csp 'B b current))
				   (csp-domain csp 'B))))))
   t)

  ;; 4e6-Constraint-Satisfaction-Problems/ex_9
  ;; 4e/6/CGCS
  "ch4e6-ex09: cutset conditioning on a cycle, with the cutset {0}, gives the"
  "same answer as backtracking: a solution exactly when there is one; the"
  "odd cycle has no solution with two colors, and one with three"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 9)) t))
  ((loop for n from 3 to 8
	 always (loop for d in '(2 3)
		      always (let* ((csp (ch4e6-random-cycle-csp n d))
				    (result (ch4e6-cutset-conditioning csp 0)))
			       (and (eq (null result)
					(null (nth-value 1 (backtracking-search csp))))
				    (or (null result) (csp-solution? csp result))))))
   t)
  ((mapcar #'(lambda (d)
	       (not (null (ch4e6-cutset-conditioning
			   (ch4e6-cycle-csp 5 d #'ch4e6-different) 0))))
	   '(2 3))
   '(nil t))

  ;; 4e6-Constraint-Satisfaction-Problems/ex_11
  ;; 4e/6/SPCS
  "ch4e6-ex11: a plan of T steps (padded with NoOp) exists exactly from the"
  "shortest length on, as in the authors' answer, and it reaches the goal"
  ((let* ((problem (make-romanian-problem))
	  (states (sort (mapcar #'first *romania-map*) #'string< :key #'symbol-name))
	  (shortest (length (solution-actions (breadth-first-graph-search problem)))))
     (loop for steps from 1 to (+ shortest 1)
	   always (let ((plan (ch4e6-plan-as-csp problem states steps)))
		    (and (eq (not (null plan)) (>= steps shortest))
			 (or (null plan)
			     (and (ch4e6-plan-reaches-goal? problem plan)
				  (>= (count 'noop plan :test-not #'eq) shortest)))))))
   t)
  )
