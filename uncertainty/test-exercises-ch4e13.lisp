;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e13.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 13

;;; Networks are written as strings of edges, "A->B C->B", and built with
;;; random CPTs (drawn from *RANDOM-STATE*, seeded by each test) unless the
;;; CPTs are given.  Events are alists ((variable . value) ...).

(defun ch4e13-split (string)
  (loop with start = 0
	for pos = (position #\Space string :start start)
	for piece = (subseq string start pos)
	unless (string= piece "") collect piece
	while pos do (setf start (+ pos 1))))

(defun ch4e13-symbol (name)
  (intern (string-upcase name) (symbol-package 'ch4e13-symbol)))

(defun ch4e13-names (string)
  "\"A B C\" -> (A B C)"
  (mapcar #'ch4e13-symbol (ch4e13-split string)))

(defun ch4e13-edges (string)
  "\"A->B C->B\" -> ((A B) (C B))"
  (mapcar #'(lambda (token)
	      (let ((p (search "->" token)))
		(list (ch4e13-symbol (subseq token 0 p))
		      (ch4e13-symbol (subseq token (+ p 2))))))
	  (ch4e13-split string)))

(defun ch4e13-rows (n)
  "Every list of N Boolean values, true before false, the first varying
  slowest."
  (if (= n 0)
      (list nil)
    (loop for v in '(t nil)
	  append (mapcar #'(lambda (r) (cons v r)) (ch4e13-rows (- n 1))))))

(defun ch4e13-events (variables)
  (mapcar #'(lambda (row) (mapcar #'cons variables row)) (ch4e13-rows (length variables))))

(defun ch4e13-random-cpt (n)
  (if (= n 0)
      (+ 0.1d0 (random 0.8d0))
    (mapcar #'(lambda (row) (cons row (+ 0.1d0 (random 0.8d0)))) (ch4e13-rows n))))

(defun ch4e13-make-dag (pairs nodes cpts)
  "A Boolean network with the edges PAIRS and the isolated NODES, the CPTs
  taken from the alist CPTS or else random; the nodes are added parents
  first."
  (let* ((names (remove-duplicates (append (apply #'append pairs) nodes) :from-end t))
	 (parents (mapcar #'(lambda (v)
			      (cons v (loop for (a b) in pairs when (eq b v) collect a)))
			  names))
	 (order nil))
    (loop while (< (length order) (length names))
	  do (let ((ready (remove-if-not
			   #'(lambda (v)
			       (and (not (member v order))
				    (every #'(lambda (p) (member p order))
					   (cdr (assoc v parents)))))
			   names)))
	       (when (null ready) (error "The edges make a cycle: ~A" pairs))
	       (setf order (append order ready))))
    (bayes-net (mapcar #'(lambda (v)
			   (let ((ps (cdr (assoc v parents)))
				 (given (assoc v cpts)))
			     (list v ps (if given (cdr given) (ch4e13-random-cpt (length ps))))))
		       order))))

(defun ch4e13-dag (edges &optional (nodes "") cpts)
  (ch4e13-make-dag (ch4e13-edges edges) (ch4e13-names nodes) cpts))

(defun ch4e13-node-cpt (node)
  "The CPT of NODE as BAYES-NET takes it: a number for a root."
  (if (bn-node-parents node)
      (bn-node-cpt node)
    (cdr (first (bn-node-cpt node)))))

(defun ch4e13-edges-of (bn)
  (loop for node in (bayes-net-nodes bn)
	append (mapcar #'(lambda (p) (list p (bn-node-variable node))) (bn-node-parents node))))

(defun ch4e13-pt (distribution)
  "P(T) in a distribution alist."
  (cdr (assoc t distribution)))

(defun ch4e13-close? (a b &optional (tolerance 1e-9))
  (<= (abs (- a b)) (max tolerance (* tolerance (max (abs a) (abs b))))))

(defun ch4e13-sorted (variables)
  (sort (copy-list variables) #'string< :key #'symbol-name))

(defun ch4e13-combinations (list k)
  (cond ((= k 0) (list nil))
	((null list) nil)
	(t (append (mapcar #'(lambda (c) (cons (first list) c))
			   (ch4e13-combinations (rest list) (- k 1)))
		   (ch4e13-combinations (rest list) k)))))

(defun ch4e13-permutations (list)
  (if (null list)
      (list nil)
    (loop for x in list
	  append (mapcar #'(lambda (p) (cons x p))
			 (ch4e13-permutations (remove x list :count 1))))))

(defun ch4e13-subset? (a b)
  (every #'(lambda (x) (member x b :test #'equal)) a))

;;; Joint distributions of Boolean networks

(defun ch4e13-joint (bn)
  (let ((variables (bn-variables bn)))
    (make-joint-prob-dist
     :variables variables
     :table (mapcar #'(lambda (e)
			(cons (mapcar #'cdr e)
			      (reduce #'* (mapcar #'(lambda (node)
						      (bn-probability
						       node (event-value (bn-node-variable node) e) e))
						  (bayes-net-nodes bn)))))
		    (ch4e13-events variables)))))

(defun ch4e13-prob (P event)
  "P(EVENT) for a partial event, by summing out the other variables."
  (let ((variables (joint-prob-dist-variables P)))
    (loop for (vals . p) in (joint-prob-dist-table P)
	  when (every #'(lambda (pair)
			  (eq (nth (position (car pair) variables) vals) (cdr pair)))
		      event)
	    sum p)))

(defun ch4e13-restrict (e variables)
  (mapcar #'(lambda (v) (assoc v e)) variables))

(defun ch4e13-independent? (P X Y &optional Z)
  "Are X and Y independent given Z in P?  By INDEPENDENT? on each slice of
  P with the values of Z fixed."
  (every #'(lambda (z)
	     (independent?
	      (list X Y)
	      (make-joint-prob-dist
	       :variables (list X Y)
	       :table (mapcar #'(lambda (xy)
				  (cons (mapcar #'cdr xy)
					(/ (ch4e13-prob P (append xy z)) (ch4e13-prob P z))))
			      (ch4e13-events (list X Y))))))
	 (ch4e13-events Z)))

(defun ch4e13-fits? (G P)
  "Does P factorize as the product of its conditionals P(X | parents in G)?"
  (let ((variables (joint-prob-dist-variables P)))
    (every #'(lambda (entry)
	       (let* ((e (mapcar #'cons variables (car entry)))
		      (q (reduce #'* (mapcar #'(lambda (node)
						 (let ((ps (bn-node-parents node)))
						   (/ (ch4e13-prob P (ch4e13-restrict
								      e (cons (bn-node-variable node) ps)))
						      (ch4e13-prob P (ch4e13-restrict e ps)))))
					     (bayes-net-nodes G)))))
		 (ch4e13-close? (cdr entry) q)))
	   (joint-prob-dist-table P))))

(defun ch4e13-marginal (P variables)
  "The joint of VARIABLES, summing the others out of P."
  (make-joint-prob-dist
   :variables variables
   :table (mapcar #'(lambda (e) (cons (mapcar #'cdr e) (ch4e13-prob P e)))
		  (ch4e13-events variables))))

;;; Independences asserted by a structure

(defun ch4e13-independences (bn &optional variables given)
  "The (X Y Z) over VARIABLES (all of BN's by default), X before Y by name
  and Z a subset of the others, that BN asserts by d-separation; the
  variables GIVEN are added to every Z."
  (let ((variables (ch4e13-sorted (or variables (bn-variables bn))))
	(result nil))
    (loop for (X . tail) on variables
	  do (dolist (Y tail)
	       (let ((rest (remove-if #'(lambda (v) (or (eq v X) (eq v Y))) variables)))
		 (loop for k from 0 to (length rest)
		       do (dolist (Z (ch4e13-combinations rest k))
			    (when (d-separated? X Y (append Z given) bn)
			      (push (list X Y Z) result)))))))
    result))

(defun ch4e13-can-represent? (G H &optional variables given)
  "Can G represent every distribution of H?  G asserts no independence that
  H does not."
  (ch4e13-subset? (ch4e13-independences G variables)
		  (ch4e13-independences H variables given)))

(defun ch4e13-minimal? (G ok)
  "Does G satisfy OK, and lose it when any one of its edges is removed?"
  (and (funcall ok G)
       (notany #'(lambda (edge)
		   (funcall ok (ch4e13-make-dag (remove edge (ch4e13-edges-of G) :test #'equal)
						(bn-variables G) nil)))
	       (ch4e13-edges-of G))))

(defun ch4e13-acyclic? (pairs)
  (let ((nodes (remove-duplicates (apply #'append pairs)))
	(done nil))
    (loop while (< (length done) (length nodes))
	  do (let ((ready (remove-if-not
			   #'(lambda (v)
			       (and (not (member v done))
				    (every #'(lambda (pair) (or (not (eq (second pair) v))
								(member (first pair) done)))
					   pairs)))
			   nodes)))
	       (when (null ready) (return-from ch4e13-acyclic? nil))
	       (setf done (append done ready))))
    t))

(defun ch4e13-all-dags (nodes)
  "Every DAG over NODES, as a list of edges, fewest edges first."
  (let ((pairs (ch4e13-combinations nodes 2))
	(found nil))
    (labels ((choose (pairs edges)
	       (if (null pairs)
		   (when (ch4e13-acyclic? edges) (push (reverse edges) found))
		 (destructuring-bind (a b) (first pairs)
		   (choose (rest pairs) edges)
		   (choose (rest pairs) (cons (list a b) edges))
		   (choose (rest pairs) (cons (list b a) edges))))))
      (choose pairs nil))
    (stable-sort (nreverse found) #'< :key #'length)))

(defun ch4e13-satisfies? (G holds fails)
  (and (every #'(lambda (r) (d-separated? (first r) (second r) (third r) G)) holds)
       (notany #'(lambda (r) (d-separated? (first r) (second r) (third r) G)) fails)))

(defun ch4e13-numbers-agree? (G holds fails)
  "On a network of structure G with random CPTs, the relations HOLDS are
  independences and the relations FAILS are not."
  (let ((P (ch4e13-joint G)))
    (and (every #'(lambda (r) (ch4e13-independent? P (first r) (second r) (third r))) holds)
	 (notany #'(lambda (r) (ch4e13-independent? P (first r) (second r) (third r))) fails))))

(defun ch4e13-removals (pairs relations)
  "The smallest sets of edges whose removal makes every relation (X Y Z)
  hold."
  (let ((nodes (remove-duplicates (apply #'append pairs))))
    (loop for k from 0 to (length pairs)
	  do (let ((found (remove-if-not
			   #'(lambda (cut)
			       (let ((G (ch4e13-make-dag (set-difference pairs cut :test #'equal)
							 nodes nil)))
				 (every #'(lambda (r) (d-separated? (first r) (second r) (third r) G))
					relations)))
			   (ch4e13-combinations pairs k))))
	       (when found (return found))))))

(defun ch4e13-fewest-arrows (original nodes)
  "The fewest arrows to add to the reversed net so that it can represent
  every distribution of the original one."
  (let* ((target (ch4e13-independences (ch4e13-make-dag original nodes nil)))
	 (reversed (mapcar #'reverse original))
	 (candidates (loop for (a b) in (ch4e13-permutations-2 nodes)
			   unless (or (member (list a b) reversed :test #'equal)
				      (member (list b a) reversed :test #'equal))
			     collect (list a b))))
    (loop for k from 0 to (length candidates)
	  do (dolist (extra (ch4e13-combinations candidates k))
	       (let ((edges (append reversed extra)))
		 (when (and (ch4e13-acyclic? edges)
			    (ch4e13-subset? (ch4e13-independences (ch4e13-make-dag edges nodes nil))
					    target))
		   (return-from ch4e13-fewest-arrows k)))))))

(defun ch4e13-permutations-2 (nodes)
  "The ordered pairs of distinct NODES."
  (loop for a in nodes append (loop for b in nodes unless (eq a b) collect (list a b))))

(defun ch4e13-orientations (pairs)
  "Every acyclic orientation of the undirected edges PAIRS."
  (let ((found nil))
    (labels ((choose (pairs edges)
	       (if (null pairs)
		   (when (ch4e13-acyclic? edges) (push (reverse edges) found))
		 (destructuring-bind (a b) (first pairs)
		   (choose (rest pairs) (cons (list a b) edges))
		   (choose (rest pairs) (cons (list b a) edges))))))
      (choose pairs nil))
    (nreverse found)))

(defun ch4e13-naive-bayes-posterior (P cls features e flat)
  "P(CLS | e) under the naive Bayes model with the class prior and the
  P(feature | CLS) of P, the features in FLAT given the same conditional
  for both classes."
  (flet ((score (c)
	   (let ((prior (ch4e13-prob P (list (cons cls c)))))
	     (reduce #'* (mapcar #'(lambda (f)
				     (if (member f flat)
					 1/2
				       (/ (ch4e13-prob P (list (assoc f e) (cons cls c))) prior)))
				 features)
		     :initial-value prior))))
    (/ (score t) (+ (score t) (score nil)))))

(defun ch4e13-ancestors (bn variables)
  (let ((found nil) (frontier (copy-list variables)))
    (loop while frontier
	  do (let ((v (pop frontier)))
	       (unless (member v found)
		 (push v found)
		 (setf frontier (append (bn-node-parents (bn-variable-node v bn)) frontier)))))
    found))

(defun ch4e13-steps (query e bn order)
  (nth-value 1 (elimination-ask query e bn :order order)))

(defun ch4e13-largest (steps)
  (reduce #'max (mapcar #'(lambda (step) (length (cdr step))) steps)))

(defun ch4e13-widest-scope (steps)
  "The scope of the first step with the most variables, sorted by name."
  (let ((best (first steps)))
    (dolist (step steps (ch4e13-sorted (cdr best)))
      (when (> (length (cdr step)) (length (cdr best)))
	(setf best step)))))

;;; The search problem of the authors' answer for d-separation (4e/13/DSEP)

(defstructure (ch4e13-dsep-problem (:include problem))
  "A state is a node and the direction, :up (entered from a child) or :down
  (entered from a parent), of an active trail from X; the goal is any
  state at TARGET."
  bn target z ancestors)

(defun ch4e13-make-dsep-problem (bn X Y Z)
  (make-ch4e13-dsep-problem :initial-state (list X :up) :bn bn :target Y :z Z
			    :ancestors (ch4e13-ancestors bn Z)))

(defmethod successors ((problem ch4e13-dsep-problem) state)
  (let* ((bn (ch4e13-dsep-problem-bn problem))
	 (z (ch4e13-dsep-problem-z problem))
	 (v (first state))
	 (direction (second state))
	 (parents (mapcar #'(lambda (p) (list p :up)) (bn-node-parents (bn-variable-node v bn))))
	 (children (mapcar #'(lambda (c) (list (bn-node-variable c) :down)) (bn-children v bn)))
	 (moves nil))
    (cond ((not (member v z))
	   (when (eq direction :up) (setf moves (append moves parents)))
	   (setf moves (append moves children)))
	  ((eq direction :down)
	   (setf moves (append moves parents))))
    (when (and (eq direction :down) (not (member v z))
	       (member v (ch4e13-dsep-problem-ancestors problem)))
      (setf moves (append moves parents)))
    (mapcar #'(lambda (s) (cons s s)) moves)))

(defmethod goal-test ((problem ch4e13-dsep-problem) state)
  (and (eq (first state) (ch4e13-dsep-problem-target problem))
       (not (member (first state) (ch4e13-dsep-problem-z problem)))))

(defun ch4e13-uniform-cost (problem)
  (graph-search problem #'(lambda (q nodes) (enqueue-by-priority q nodes #'node-g-cost))))

;;; The search for an elimination order of the authors' answer (4e/13/ELMO)

(defstructure (ch4e13-elimination-order (:include problem))
  "A state is the list of the variables eliminated so far, an action
  eliminates one more, and its cost is the size of the table that the join
  step creates, i.e., of the product of the factors that mention the
  variable, before it is summed out."
  bn query e hidden)

(defun ch4e13-make-elimination-order (bn query e)
  (make-ch4e13-elimination-order
   :initial-state nil :bn bn :query query :e e
   :hidden (remove-if #'(lambda (v) (or (eq v query) (assoc v e))) (bn-variables bn))))

(defmethod successors ((problem ch4e13-elimination-order) state)
  (mapcar #'(lambda (v) (cons v (append state (list v))))
	  (remove-if #'(lambda (v) (member v state)) (ch4e13-elimination-order-hidden problem))))

(defmethod goal-test ((problem ch4e13-elimination-order) state)
  (= (length state) (length (ch4e13-elimination-order-hidden problem))))

(defmethod edge-cost ((problem ch4e13-elimination-order) node action state)
  (declare (ignore action))
  (let* ((rest (remove-if #'(lambda (v) (member v state))
			  (ch4e13-elimination-order-hidden problem)))
	 (steps (ch4e13-steps (ch4e13-elimination-order-query problem)
			      (ch4e13-elimination-order-e problem)
			      (ch4e13-elimination-order-bn problem)
			      (append state rest))))
    (let ((step (nth (length (node-state node)) steps)))
      (expt 2 (length (adjoin (car step) (cdr step)))))))

;;; Weighted model counting (4e/13/WMCX)

(defun ch4e13-wmc (sentence weight)
  "The sum over the models of SENTENCE of the product of the weights of
  their literals; WEIGHT maps each symbol to (weight-if-true . weight-if-false)."
  (let ((symbols (prop-symbols-in sentence)))
    (loop for row in (ch4e13-rows (length symbols))
	  when (eval-truth sentence (mapcar #'(lambda (s v) (cons s (if v 'true 'false)))
					    symbols row))
	    sum (reduce #'* (mapcar #'(lambda (s v)
					(let ((w (cdr (assoc s weight))))
					  (if v (car w) (cdr w))))
				    symbols row)))))

(defun ch4e13-literal (variable value)
  (if value variable (list 'not variable)))

(defun ch4e13-cpt-sentence (bn)
  "A translation of BN: a parameter symbol R for each row of each CPT, true
  exactly in the worlds that use that row, weighted by its entry.  Return
  the conjunction and the weights."
  (let ((clauses nil) (weight nil))
    (dolist (node (bayes-net-nodes bn))
      (let ((X (bn-node-variable node)))
	(push (cons X (cons 1 1)) weight)
	(dolist (row (ch4e13-rows (length (bn-node-parents node))))
	  (dolist (value '(t nil))
	    (let ((R (ch4e13-symbol (format nil "R~A~A~{~A~}" X (if value "T" "F")
					    (mapcar #'(lambda (r) (if r "T" "F")) row))))
		  (p (bn-probability node t (mapcar #'cons (bn-node-parents node) row))))
	      (push `(<=> ,R (and ,(ch4e13-literal X value)
				  ,@(mapcar #'ch4e13-literal (bn-node-parents node) row)))
		    clauses)
	      (push (cons R (cons (if value p (- 1 p)) 1)) weight))))))
    (values (cons 'and (reverse clauses)) weight)))

(defparameter *ch4e13-dags*
  '((1 . "") (2 . "A->C") (3 . "B->A B->C") (4 . "A->B A->C B->C") (5 . "A->B B->C")
    (6 . "A->B C->B")))

(defparameter *ch4e13-cdbv*
  '((1 . "X->Y Y->Z") (2 . "X->Z W->Y") (3 . "X->Y W->Y Z->Y") (4 . "Y->X W->X Z->W")
    (5 . "X->Y Z->W") (6 . "X->Y W->Z")))

(defparameter *ch4e13-pabc*
  '((1 . "") (2 . "A->B") (3 . "A->C") (4 . "C->A") (5 . "A->B A->C C->B") (6 . "A->B A->C")
    (7 . "A->C C->B") (8 . "B->C C->A")))

(defparameter *ch4e13-gten*
  '((1 . "") (2 . "A->B") (3 . "B->C") (4 . "A->C B->C") (5 . "C->A C->B") (6 . "B->A B->C")
    (7 . "C->A A->B") (8 . "C->B B->A") (9 . "A->B A->C B->C") (10 . "B->A C->A B->C")))

(defparameter *ch4e13-door*
  '((1 . "Z->X Z->Y X->Y") (2 . "Z->X X->Y U->Z U->Y") (3 . "Z->Y X->Y U->Z U->X")
    (4 . "Z->X Z->A X->A A->Y") (5 . "Z->X X->A A->Y U->Z U->A")
    (6 . "Z->A X->A A->Y U->Z U->X") (7 . "X->Y U->Z V->Z U->X V->Y") (8 . "Z->Y X->Y")
    (9 . "Z->X X->Y") (10 . "Z->X X->Y U->X U->Y") (11 . "Z->Y X->Z") (12 . "A->Z X->A A->Y")
    (13 . "Z->A X->A A->Y") (14 . "X->Z X->Y") (15 . "X->Z Z->A X->Y U->A U->Y")
    (16 . "X->Z X->Y U->Z U->Y") (17 . "X->Z Y->Z X->Y") (18 . "Y->Z X->Y")))

(defun ch4e13-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(deftest exercises-ch4e13
  "Test the exercises new in the 4th edition, chapter 13"

  ;; 4e13-Probabilistic-Reasoning/ex_2
  ;; 4e/13/DAGS
  "ch4e13-ex02: d-separation and fitting the CPTs of the graph to a generic"
  "P agree"
  ((ch4e13-seed 2))
  ((loop for given in '("C->B C->A B->A" "A->B B->C")
	 always (let* ((H (ch4e13-dag given))
		       (P (ch4e13-joint H)))
		  (equal (loop for (g . s) in *ch4e13-dags*
			       when (ch4e13-can-represent? (ch4e13-dag s "A B C") H) collect g)
			 (loop for (g . s) in *ch4e13-dags*
			       when (ch4e13-fits? (ch4e13-dag s "A B C") P) collect g))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_3
  ;; 4e/13/ABDE
  "ch4e13-ex03: (a) P(A, B, D, E), (b) given A = a, (c) given D = d, E = e:"
  "the nets of the authors' answer represent it and no edge can be removed"
  ((ch4e13-seed 3))
  ((let* ((N (ch4e13-dag "A->C B->C C->D C->E"))
	  (P (ch4e13-joint N))
	  (marginal (ch4e13-dag "A->D A->E B->D B->E D->E")))
     (list (ch4e13-minimal? marginal #'(lambda (G) (ch4e13-can-represent? G N '(A B D E))))
	   (ch4e13-fits? marginal (ch4e13-marginal P '(A B D E)))
	   (ch4e13-minimal? (ch4e13-dag "B->C C->D C->E")
			    #'(lambda (G) (ch4e13-can-represent? G N '(B C D E) '(A))))
	   (ch4e13-minimal? (ch4e13-dag "A->B A->C B->C")
			    #'(lambda (G) (ch4e13-can-represent? G N '(A B C) '(D E))))))
   '(t t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_4
  ;; 4e/13/RMVE
  "ch4e13-ex04: the smallest cuts make the relations hold in the numbers"
  "too, and no smaller cut would do"
  ((ch4e13-seed 4))
  ((loop for (edges relations) in '(("A->D B->D B->F C->F D->E E->F"
				     ((A B (F)) (A F (D)) (B C ())))
				    ("A->B A->D B->C B->D B->E C->E C->F D->E E->F"
				     ((A D (B)) (A F (C)) (C D (B)))))
	 always (let* ((pairs (ch4e13-edges edges))
		       (nodes (remove-duplicates (apply #'append pairs))))
		  (every #'(lambda (cut)
			     (and (ch4e13-numbers-agree?
				   (ch4e13-make-dag (set-difference pairs cut :test #'equal) nodes nil)
				   relations nil)
				  (every #'(lambda (c)
					     (let ((G (ch4e13-make-dag
						       (set-difference pairs (remove c cut :test #'equal)
								       :test #'equal)
						       nodes nil)))
					       (notevery #'(lambda (r) (d-separated? (first r) (second r)
										     (third r) G))
							 relations)))
					 cut)))
			 (ch4e13-removals pairs relations))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_5
  ;; 4e/13/REVB
  "ch4e13-ex05: the nets of the authors' answer can represent the original,"
  "with the fewest arrows"
  ((loop for (original nodes answer) in '(("A->B" "A B C" "B->A")
					  ("A->B C->B" "A B C" "B->A B->C A->C")
					  ("D->A B->D B->E B->C" "A B C D E"
					   "A->D D->B E->B C->B D->C D->E E->C"))
	 always (let ((G0 (ch4e13-dag original nodes)))
		  (and (ch4e13-can-represent? (ch4e13-dag answer nodes) G0)
		       (= (ch4e13-fewest-arrows (ch4e13-edges original) (ch4e13-names nodes))
			  (- (length (ch4e13-edges answer)) (length (ch4e13-edges original)))))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_6
  ;; 4e/13/MINB
  "ch4e13-ex06: each structure with the fewest arrows meets the constraints"
  "in the numbers too"
  ((ch4e13-seed 6))
  ((loop for (nodes holds fails) in '(((A B C) ((A B ())) ((A B (C))))
				      ((A B C D) ((A D (C)) (A B ()) (B C ())) ((A B (D))))
				      ((A B C D) ((A B ()) (C D (A B))) ((C D (A)) (C D (B)))))
	 always (let* ((good (remove-if-not #'(lambda (edges)
						(ch4e13-satisfies? (ch4e13-make-dag edges nodes nil)
								   holds fails))
					    (ch4e13-all-dags nodes)))
		       (fewest (remove-if-not #'(lambda (e) (= (length e) (length (first good))))
					      good)))
		  (every #'(lambda (edges)
			     (ch4e13-numbers-agree? (ch4e13-make-dag edges nodes nil) holds fails))
			 fewest)))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_7
  ;; 4e/13/BFSH
  "ch4e13-ex07: (a) the naive Bayes assumption fails, but P(F | W, C, R) ="
  "P(F | W, C), so naive Bayes with a flat P(R | F) gives the true"
  "posterior, as in the authors' answer"
  ((ch4e13-seed 7))
  ((setq ch4e13-first (ch4e13-dag "F->W F->C W->R")
	 ch4e13-second (ch4e13-dag "F->A F->B A->W B->R B->C")))
  ((let ((P (ch4e13-joint ch4e13-first)))
     (list (d-separated? 'W 'R 'F ch4e13-first)
	   (d-separated? 'F 'R '(W C) ch4e13-first)
	   (every #'(lambda (e)
		      (ch4e13-close? (ch4e13-pt (enumeration-ask 'F e ch4e13-first))
				     (ch4e13-naive-bayes-posterior P 'F '(W C R) e '(R))))
		  (ch4e13-events '(W C R)))))
   '(nil t t))
  "(b) R and C are dependent given F, and naive Bayes cannot represent the"
  "posterior"
  ((let ((Q (ch4e13-marginal (ch4e13-joint ch4e13-second) '(F W C R))))
     (list (d-separated? 'R 'C 'F ch4e13-second)
	   (some #'(lambda (e)
		     (some #'(lambda (flat)
			       (not (ch4e13-close?
				     (ch4e13-pt (enumeration-ask 'F e ch4e13-second))
				     (ch4e13-naive-bayes-posterior Q 'F '(W C R) e flat))))
			   '(() (W) (C) (R))))
		 (ch4e13-events '(W C R)))))
   '(nil t))

  ;; 4e13-Probabilistic-Reasoning/ex_8
  ;; 4e/13/MRBL
  "ch4e13-ex08: given its Markov blanket, Y is irrelevant to the other"
  "variables: without Y, its children's CPTs (now given fewer parents)"
  "reset at random, the posteriors are the same"
  ((ch4e13-seed 8))
  ((let* ((edges "A->B A->Y Y->C B->C Y->D E->D D->F C->G")
	  (net (ch4e13-dag edges))
	  (blanket (ch4e13-sorted (markov-blanket 'Y net)))
	  (others (remove-if #'(lambda (v) (or (eq v 'Y) (member v blanket))) (bn-variables net)))
	  (reduced (ch4e13-make-dag
		    (remove-if #'(lambda (e) (member 'Y e)) (ch4e13-edges edges)) '(Y)
		    (loop for node in (bayes-net-nodes net)
			  unless (or (eq (bn-node-variable node) 'Y)
				     (member 'Y (bn-node-parents node)))
			    collect (cons (bn-node-variable node) (ch4e13-node-cpt node))))))
     (every #'(lambda (mb)
		(every #'(lambda (X)
			   (ch4e13-close? (ch4e13-pt (enumeration-ask X mb net))
					  (ch4e13-pt (enumeration-ask X mb reduced))))
		       others))
	    (ch4e13-events blanket)))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_10
  ;; 4e/13/BNCI
  "ch4e13-ex10: d-separation and the numbers of a generic net agree"
  ((ch4e13-seed 10))
  ((let* ((net (ch4e13-dag "A->B A->C B->D B->F C->D D->E"))
	  (P (ch4e13-joint net)))
     (every #'(lambda (r)
		(eq (d-separated? (first r) (second r) (third r) net)
		    (ch4e13-independent? P (first r) (second r) (third r))))
	    '((A E ()) (B C (A)) (F C (A)) (B C (A E)))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_11
  ;; 4e/13/CIBN
  "ch4e13-ex11: only (viii) is guaranteed, the rest undetermined, as in the"
  "authors' answer"
  ((let ((net (ch4e13-dag "A->B A->C B->D C->D C->F D->F D->E E->G F->H")))
     (mapcar #'(lambda (r) (d-separated? (first r) (second r) (third r) net))
	     '((B C ()) (B C (G)) (B C (H)) (A D (G)) (A D (H)) (B C (A F)) (F B (D A))
	       (F B (D C)))))
   '(nil nil nil nil nil nil nil t))

  ;; 4e13-Probabilistic-Reasoning/ex_12
  ;; 4e/13/TFBN
  "ch4e13-ex12: d-separation agrees with variable elimination on a generic"
  "net"
  ((ch4e13-seed 12))
  ((let ((net (ch4e13-dag
	       "A->D A->E B->D B->E B->F C->E C->F D->G D->H E->G E->H E->K F->H F->K")))
     (every #'(lambda (r)
		(destructuring-bind (X Y Z) r
		  (let ((same (mapcar #'(lambda (e)
					  (ch4e13-close?
					   (ch4e13-pt (elimination-ask X (acons Y t e) net))
					   (ch4e13-pt (elimination-ask X (acons Y nil e) net))))
				      (ch4e13-events Z))))
		    (if (d-separated? X Y Z net)
			(every #'identity same)
		      (notevery #'identity same)))))
	    '((A C ()) (A C (E)) (A C (G)) (A K ()) (A G (D E F)) (A B (D E F)) (A C (D F K))
	      (A G (D)))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_13
  ;; 4e/13/BNNT
  "ch4e13-ex13: (i), (ii), (iv), (v) true and (iii) false, as in the"
  "authors' answer"
  ((ch4e13-seed 13))
  ((let ((P (ch4e13-joint (ch4e13-dag "X->Y Y->Z"))))
     (flet ((c (event given)
	      #'(lambda (e) (/ (ch4e13-prob P (ch4e13-restrict e (append event given)))
			       (ch4e13-prob P (ch4e13-restrict e given))))))
       (mapcar #'(lambda (factors)
		   (every #'(lambda (e)
			      (ch4e13-close? (reduce #'* (mapcar #'(lambda (f) (funcall f e)) factors))
					     (ch4e13-prob P e)))
			  (ch4e13-events '(X Y Z))))
	       (list (list (c '(X) nil) (c '(Y) '(X)) (c '(Z) '(X Y)))
		     (list (c '(X) nil) (c '(Y) '(X)) (c '(Z) '(Y)))
		     (list (c '(X) nil) (c '(Y) '(Z)) (c '(Z) '(X)))
		     (list (c '(Z) nil) (c '(Y) '(Z)) (c '(X) '(Y Z)))
		     (list (c '(Z) nil) (c '(Y) '(Z)) (c '(X) '(Y)))))))
   '(t t nil t t))

  ;; 4e13-Probabilistic-Reasoning/ex_14
  ;; 4e/13/PRRV
  "ch4e13-ex14: Q is the net B <- A -> C with the conditionals of P, and it"
  "gives them back; when B and C are independent given A in P as well, Q"
  "is P"
  ((ch4e13-seed 14))
  ((flet ((given-a (P X a)
	    (/ (ch4e13-prob P (list (cons 'A a) (cons X t))) (ch4e13-prob P (list (cons 'A a))))))
     (flet ((make-q (P)
	      (bayes-net `((A () ,(ch4e13-prob P '((A . t))))
			   (B (A) (((t) . ,(given-a P 'B t)) ((nil) . ,(given-a P 'B nil))))
			   (C (A) (((t) . ,(given-a P 'C t)) ((nil) . ,(given-a P 'C nil))))))))
       (let* ((P (ch4e13-joint (ch4e13-dag "A->B A->C B->C")))
	      (Q (make-q P))
	      (P2 (ch4e13-joint (ch4e13-dag "A->B A->C"))))
	 (list (every #'(lambda (a)
			  (and (ch4e13-close? (ch4e13-pt (enumeration-ask 'B (list (cons 'A a)) Q))
					      (given-a P 'B a))
			       (ch4e13-close? (ch4e13-pt (enumeration-ask 'C (list (cons 'A a)) Q))
					      (given-a P 'C a))))
		      '(t nil))
	       (ch4e13-independent? (ch4e13-joint Q) 'B 'C '(A))
	       (every #'(lambda (q p) (ch4e13-close? (cdr q) (cdr p)))
		      (joint-prob-dist-table (ch4e13-joint (make-q P2)))
		      (joint-prob-dist-table P2))))))
   '(t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_15
  ;; 4e/13/CDBV
  "ch4e13-ex15: a joint consistent with the tables: P(W) = .6 whatever X,"
  "and P(W | Z) fixes P(Z = 0) = 2/3; W is independent of X, and the"
  "dependences X-Y and W-Z are what a net must keep"
  ((setq ch4e13-cdbv-net (bayes-net '((X () 1/4) (Y (X) (((nil) . 7/10) ((t) . 9/10)))
				      (Z () 1/3) (W (Z) (((nil) . 4/5) ((t) . 1/5)))))))
  ((let* ((net ch4e13-cdbv-net)
	  (P (ch4e13-joint net)))
     (list (mapcar #'(lambda (x) (ch4e13-pt (enumeration-ask 'W (list (cons 'X x)) net)))
		   '(t nil))
	   (mapcar #'(lambda (z) (ch4e13-pt (enumeration-ask 'W (list (cons 'Z z)) net)))
		   '(nil t))
	   (ch4e13-independent? P 'W 'X)
	   (ch4e13-independent? P 'X 'Y)
	   (ch4e13-independent? P 'W 'Z)))
   '((3/5 3/5) (4/5 1/5) t nil nil))
  "4, 5, 6 can represent it, and 5, 6 are minimal, as in the authors' answer"
  ((flet ((ok (G) (and (not (d-separated? 'X 'Y nil G)) (not (d-separated? 'W 'Z nil G)))))
     (list (loop for (g . s) in *ch4e13-cdbv*
		 when (ok (ch4e13-dag s "W X Y Z")) collect g)
	   (loop for (g . s) in *ch4e13-cdbv*
		 when (ch4e13-minimal? (ch4e13-dag s "W X Y Z") #'ok) collect g)))
   '((4 5 6) (5 6)))

  ;; 4e13-Probabilistic-Reasoning/ex_16
  ;; 4e/13/ABCE
  "ch4e13-ex16: the labelings of the figure (centre -> top right, centre ->"
  "bottom left, top right -> top left, top right -> D, D -> bottom left,"
  "bottom left -> top left) that meet the assertions meet them in the"
  "numbers too"
  ((ch4e13-seed 16))
  ((let* ((assertions '((A B (D E)) (E D (B)) (E C (A B)) (C D (A B))))
	  (labelings
	   (loop for (centre tr tl bl) in (ch4e13-permutations '(A B C E))
		 for edges = (list (list centre tr) (list centre bl) (list tr tl) (list tr 'D)
				   (list 'D bl) (list bl tl))
		 when (ch4e13-satisfies? (ch4e13-make-dag edges nil nil) assertions nil)
		   collect edges)))
     (and labelings
	  (every #'(lambda (edges)
		     (ch4e13-numbers-agree? (ch4e13-make-dag edges nil nil) assertions nil))
		 labelings)))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_17
  ;; 4e/13/DSEP
  "ch4e13-ex17: (a) as in the authors' answer"
  ((setq ch4e13-dsep (ch4e13-dag "A->B B->C B->D C->E C->F D->F D->G")))
  ((list (remove-if-not #'(lambda (v) (d-separated? 'E v '(B) ch4e13-dsep)) '(A C D F G))
	 (remove-if-not #'(lambda (v) (d-separated? 'G v '(B F) ch4e13-dsep)) '(A C D E)))
   '((A D G) (A)))
  "(b) the search problem finds Y exactly when X and Y are not d-separated"
  ((let ((net ch4e13-dsep))
     (loop for (X Y) in (ch4e13-permutations-2 (bn-variables net))
	   always (loop for k from 0 to 2
			always (every #'(lambda (Z)
					  (eq (null (ch4e13-uniform-cost
						     (ch4e13-make-dsep-problem net X Y Z)))
					      (d-separated? X Y Z net)))
				      (ch4e13-combinations
				       (remove-if #'(lambda (v) (or (eq v X) (eq v Y)))
						  (bn-variables net))
				       k)))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_18
  ;; 4e/13/MUMP
  "ch4e13-ex18: (a) the rows given in the question, and the completed table"
  "sums to 1; (b), (c) enumeration agrees with the sums over the table and"
  "with elimination"
  ((setq ch4e13-mump (bayes-net '((I () 4/5) (R () 2/5)
				  (M (I R) (((t t) . 0) ((t nil) . 0) ((nil t) . 7/10)
					    ((nil nil) . 1/5)))))))
  ((let* ((net ch4e13-mump)
	  (P (ch4e13-joint net))
	  (r-given-m (ch4e13-pt (enumeration-ask 'R '((M . t)) net))))
     (list (mapcar #'(lambda (irm) (ch4e13-prob P (mapcar #'cons '(I R M) irm)))
		   '((nil t t) (nil t nil) (nil nil t) (nil nil nil)))
	   (reduce #'+ (joint-prob-dist-table P) :key #'cdr)
	   (= (ch4e13-pt (enumeration-ask 'M nil net)) (ch4e13-prob P '((M . t))))
	   (= r-given-m (/ (ch4e13-prob P '((R . t) (M . t))) (ch4e13-prob P '((M . t)))))
	   (= r-given-m (ch4e13-pt (elimination-ask 'R '((M . t)) net)))))
   '((7/125 3/125 3/125 12/125) 1 t t t))
  "(d) on the net of the second figure, d-separation agrees with a generic"
  "net"
  ((ch4e13-seed 18))
  ((let* ((big (ch4e13-dag "V->I V->R F->R I->M R->M"))
	  (Q (ch4e13-joint big)))
     (every #'(lambda (r)
		(eq (d-separated? (first r) (second r) (third r) big)
		    (ch4e13-independent? Q (first r) (second r) (third r))))
	    '((V M (I R)) (V M (R)) (M F (R)) (V F ()) (V F (M)) (V F (I)))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_19
  ;; 4e/13/NINE
  "ch4e13-ex19: as in the authors' answer (which marks (c) to be checked:"
  "it is right)"
  ((let* ((edges (format nil "~{~A ~}"
			 (append (loop for i in '(1 2 3)
				       append (loop for j in '(1 2)
						    collect (format nil "X~D~D->X~D~D" i j i (+ j 1))))
				 (loop for i in '(1 2)
				       append (loop for j in '(1 2 3)
						    collect (format nil "X~D~D->X~D~D" i j (+ i 1) j))))))
	  (net (ch4e13-dag edges))
	  (others (remove 'X31 (bn-variables net))))
     (mapcar #'(lambda (Z)
		 (ch4e13-sorted (remove-if-not #'(lambda (v) (and (not (member v Z))
								  (d-separated? 'X31 v Z net)))
					       others)))
	     '(() (X11) (X11 X33))))
   '(() (X12 X13) ()))

  ;; 4e13-Probabilistic-Reasoning/ex_20
  ;; 4e/13/EDGD
  "ch4e13-ex20: the orientations that meet the relations meet them in the"
  "numbers too"
  ((ch4e13-seed 20))
  ((loop for (skeleton holds fails) in
	 '((((A B) (B C) (C D) (C E) (B F) (F G) (G H))
	    ((D G ()) (D E ()) (H F ())) ((D A ())))
	   (((B C) (C D) (C E) (B F) (F G) (G C)) ((D F ()) (D E ())) ((D G ()))))
	 always (let ((found (remove-if-not #'(lambda (edges)
						(ch4e13-satisfies? (ch4e13-make-dag edges nil nil)
								   holds fails))
					    (ch4e13-orientations skeleton))))
		  (and found
		       (every #'(lambda (edges)
				  (ch4e13-numbers-agree? (ch4e13-make-dag edges nil nil) holds fails))
			      found))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_21
  ;; 4e/13/PABC
  "ch4e13-ex21: the equation holds exactly when B is independent of A and"
  "C, on the graphs of the authors' answer"
  ((ch4e13-seed 21))
  ((let ((holds nil) (agree t))
     (loop for (index . edges) in *ch4e13-pabc*
	   do (let* ((G (ch4e13-dag edges "A B C"))
		     (P (ch4e13-joint G))
		     (numbers (every #'(lambda (e)
					 (ch4e13-close?
					  (* (ch4e13-prob P (ch4e13-restrict e '(A B)))
					     (ch4e13-prob P (ch4e13-restrict e '(C))))
					  (* (ch4e13-prob P (ch4e13-restrict e '(A)))
					     (ch4e13-prob P (ch4e13-restrict e '(B C))))))
				     (ch4e13-events '(A B C)))))
		(unless (eq numbers (d-separated? 'B '(A C) nil G))
		  (setf agree nil))
		(when numbers (push index holds))))
     (list agree (reverse holds)))
   '(t (1 3 4)))

  ;; 4e13-Probabilistic-Reasoning/ex_22
  ;; 4e/13/GTEN
  "ch4e13-ex22: d-separation and fitting each G to a generic distribution"
  "of B agree"
  ((ch4e13-seed 22))
  ((loop for edges in '("C->A" "A->B B->C" "A->B C->B")
	 always (let* ((B (ch4e13-dag edges "A B C"))
		       (P (ch4e13-joint B)))
		  (equal (loop for (g . s) in *ch4e13-gten*
			       when (ch4e13-can-represent? (ch4e13-dag s "A B C") B) collect g)
			 (loop for (g . s) in *ch4e13-gten*
			       when (ch4e13-fits? (ch4e13-dag s "A B C") P) collect g))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_23
  ;; 4e/13/DOOM
  "ch4e13-ex23: as in the authors' answer (in units of 1/10000)"
  ((setq ch4e13-doom (bayes-net '((E () 2/5) (M () 1/10)
				  (S (E M) (((t t) . 1) ((t nil) . 4/5) ((nil t) . 3/10)
					    ((nil nil) . 1/10)))
				  (B (M) (((t) . 1) ((nil) . 1/10)))))))
  ((let ((net ch4e13-doom))
     (mapcar #'(lambda (p) (round (* 10000 p)))
	     (list (ch4e13-prob (ch4e13-joint net) '((E) (S) (M) (B)))
		   (ch4e13-pt (enumeration-ask 'B nil net))
		   (ch4e13-pt (enumeration-ask 'M '((B . t)) net))
		   (ch4e13-pt (enumeration-ask 'M '((S . t) (B . t) (E . t)) net))
		   (ch4e13-pt (enumeration-ask 'E '((M . t)) net)))))
   '(4374 1900 5263 5814 4000))
  ((equal (elimination-ask 'M '((S . t) (B . t) (E . t)) ch4e13-doom)
	  (enumeration-ask 'M '((S . t) (B . t) (E . t)) ch4e13-doom))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_24
  ;; 4e/13/BGEN
  "ch4e13-ex24: enumeration and elimination agree, and (a) is the product"
  "of the CPT entries; G and B are d-separated, and the numbers agree"
  ((let ((net (bayes-net '((G () 1/10) (A (G) (((t) . 1) ((nil) . 1/10))) (B () 2/5)
			   (S (A B) (((t t) . 1) ((t nil) . 9/10) ((nil t) . 4/5)
				     ((nil nil) . 1/10)))))))
     (list (every #'(lambda (q)
		      (equal (enumeration-ask (first q) (second q) net)
			     (elimination-ask (first q) (second q) net)))
		  '((A ()) (A ((B . t))) (A ((S . t) (B . t))) (G ((A . t))) (G ((B . t)))))
	   (ch4e13-prob (ch4e13-joint net) '((G . t) (A . t) (B . t) (S . t)))
	   (d-separated? 'G 'B nil net)
	   (d-separated? 'A 'B nil net)
	   (= (ch4e13-pt (enumeration-ask 'G '((B . t)) net))
	      (ch4e13-pt (enumeration-ask 'G nil net)))))
   '(t 1/25 t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_25
  ;; 4e/13/BTST
  "ch4e13-ex25: as in the authors' answer"
  ((let ((net (bayes-net '((A () 1/10) (B () 1/2) (T (A) (((t) . 1) ((nil) . 1/5)))
			   (S (A B) (((t t) . 1) ((t nil) . 4/5) ((nil t) . 1)
				     ((nil nil) . 0)))))))
     (list (ch4e13-prob (ch4e13-joint net) '((A) (B . t) (T) (S . t)))
	   (ch4e13-pt (enumeration-ask 'A '((B . t)) net))
	   (ch4e13-pt (enumeration-ask 'A '((T . t) (S . t) (B . t)) net))
	   (ch4e13-pt (enumeration-ask 'A '((T . t) (S . t)) net))))
   '(9/25 1/10 5/14 1/2))
  "(e) a common cause G of A and B removes A independent of B, and B of T"
  ((let ((aged (ch4e13-dag "G->A G->B A->T A->S B->S")))
     (list (d-separated? 'A 'B nil aged) (d-separated? 'B 'T nil aged)))
   '(nil nil))
  "(f) on the net of the second figure: only (ii) guaranteed, as in the"
  "authors' answer"
  ((let ((second (ch4e13-dag "U->V U->W V->X W->X X->Y X->Z W->Z")))
     (mapcar #'(lambda (r) (d-separated? (first r) (second r) (third r) second))
	     '((V W ()) (V W (U)) (V W (U Y)) (V Z (U X)) (X Z (W)))))
   '(nil t nil nil nil))

  ;; 4e13-Probabilistic-Reasoning/ex_26
  ;; 4e/13/BJNT
  "ch4e13-ex26: (a) the joint is P(A) P(B) P(C | A, B); (b)-(d) enumeration"
  "agrees with the sums over the joint and with elimination"
  ((let* ((pc '(((t t) . 1) ((t nil) . 0) ((nil t) . 1/2) ((nil nil) . 0)))
	  (net (bayes-net `((A () 1/4) (B () 3/4) (C (A B) ,pc))))
	  (P (ch4e13-joint net)))
     (list (every #'(lambda (e)
		      (let ((a (cdr (assoc 'A e))) (b (cdr (assoc 'B e))) (c (cdr (assoc 'C e))))
			(= (ch4e13-prob P e)
			   (* (if a 1/4 3/4) (if b 3/4 1/4)
			      (let ((p (cdr (assoc (list a b) pc :test #'equal))))
				(if c p (- 1 p)))))))
		  (ch4e13-events '(A B C)))
	   (= (ch4e13-pt (enumeration-ask 'C nil net)) (ch4e13-prob P '((C . t))))
	   (= (* (ch4e13-pt (enumeration-ask 'A '((B . t)) net))
		 (ch4e13-pt (enumeration-ask 'B nil net)))
	      (ch4e13-prob P '((A . t) (B . t))))
	   (= (* (ch4e13-pt (enumeration-ask 'A '((B . t) (C . t)) net))
		 (ch4e13-pt (elimination-ask 'B '((C . t)) net)))
	      (/ (ch4e13-prob P '((A . t) (B . t) (C . t))) (ch4e13-prob P '((C . t)))))))
   '(t t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_27
  ;; 4e/13/BJTW
  "ch4e13-ex27: as in the authors' answer (the last in units of 1/1000)"
  ((let ((net (bayes-net '((A () 4/5) (B (A) (((t) . 4/5) ((nil) . 1/2)))
			   (C (B) (((t) . 4/5) ((nil) . 1/2))) (D (B) (((t) . 7/10) ((nil) . 1/10)))))))
     (list (ch4e13-pt (enumeration-ask 'A nil net))
	   (ch4e13-prob (ch4e13-joint net) '((A . t) (B) (C) (D . t)))
	   (round (* 1000 (ch4e13-pt (enumeration-ask 'A '((B) (C) (D . t)) net))))))
   '(4/5 1/125 615))

  ;; 4e13-Probabilistic-Reasoning/ex_28
  ;; 4e/13/PACL
  "ch4e13-ex28: (a), (b) P -> W with 5 pellets out of 20"
  ((let ((small (bayes-net '((P () 1/4) (W (P) (((t) . 7/10) ((nil) . 1/5)))))))
     (list (equal (enumeration-ask 'W nil small) (elimination-ask 'W nil small))
	   (equal (enumeration-ask 'P '((W . t)) small) (elimination-ask 'P '((W . t)) small))))
   '(t t))
  "(c), (d) the net of the figure"
  ((setq ch4e13-pacl (bayes-net '((M () 1/2) (P () 1/4)
				  (W (M P) (((t t) . 3/5) ((t nil) . 1/10) ((nil t) . 4/5)
					    ((nil nil) . 3/10)))
				  (B (P) (((t) . 4/5) ((nil) . 2/5)))))))
  ((let* ((net ch4e13-pacl)
	  (P (ch4e13-joint net)))
     (list (= (ch4e13-prob P '((M) (P . t) (W . t) (B)))
	      (* (cdr (assoc nil (enumeration-ask 'M nil net)))
		 (ch4e13-pt (enumeration-ask 'P '((M)) net))
		 (ch4e13-pt (enumeration-ask 'W '((M) (P . t)) net))
		 (cdr (assoc nil (enumeration-ask 'B '((M) (P . t) (W . t)) net)))))
	   (every #'(lambda (r)
		      (eq (d-separated? (first r) (second r) (third r) net)
			  (ch4e13-independent? P (first r) (second r) (third r))))
		  '((W B ()) (W B (P)) (M P ()) (M P (W)) (M B ()) (M B (P)) (M B (W))))))
   '(t t))
  "(e)-(g) the half table of the question is the joint of the net but for"
  "its first entry, .08, where the CPTs of the figure give .5 * .25 * .6 *"
  ".8 = .06"
  ((let ((P (ch4e13-joint ch4e13-pacl)))
     (list (mapcar #'(lambda (entry)
		       (= (ch4e13-prob P (mapcar #'cons '(M P W B) (car entry))) (cdr entry)))
		   '(((t t t t) . 2/25) ((t t t nil) . 3/200) ((t t nil t) . 1/25)
		     ((t t nil nil) . 1/100) ((t nil t t) . 3/200) ((t nil t nil) . 9/400)
		     ((t nil nil t) . 27/200) ((t nil nil nil) . 81/400)))
	   (ch4e13-prob P '((M . t) (P . t) (W . t) (B . t)))))
   '((nil t t t t t t t) 3/50))
  "and fighting or running is decided by a decision network on it"
  ((let* ((decision (make-decision-network
		     :bn ch4e13-pacl :decision 'fight :actions '(fight run)
		     :utility-variables '(W)
		     :utility #'(lambda (a event)
				  (cond ((eq a 'run) -1) ((event-value 'W event) 10) (t -5)))))
	  (e '((M . t) (B . t)))
	  (win (ch4e13-pt (enumeration-ask 'W e ch4e13-pacl))))
     (list (= (decision-network-expected-utility decision 'fight e) (- (* 10 win) (* 5 (- 1 win))))
	   (eq (decision-network-best-action decision e)
	       (if (> (decision-network-expected-utility decision 'fight e)
		      (decision-network-expected-utility decision 'run e))
		   'fight 'run))))
   '(t t))

  ;; 4e13-Probabilistic-Reasoning/ex_30
  ;; 4e/13/ELIM
  "ch4e13-ex30: the variables that are not ancestors of the query or of the"
  "evidence can be dropped"
  ((ch4e13-seed 30))
  ((let* ((net (ch4e13-dag (concatenate 'string "A->G B->G G->M C->H M->H M->I I->D I->E "
					"M->L L->F L->K M->N N->J N->O J->O M->P M->Q P->R Q->R")))
	  (keep (ch4e13-ancestors net '(Q E)))
	  (pruned (bayes-net (loop for node in (bayes-net-nodes net)
				   when (member (bn-node-variable node) keep)
				     collect (list (bn-node-variable node) (bn-node-parents node)
						   (ch4e13-node-cpt node))))))
     (list (ch4e13-close? (ch4e13-pt (elimination-ask 'Q '((E . t)) net))
			  (ch4e13-pt (enumeration-ask 'Q '((E . t)) pruned)))
	   (< (length keep) (length (bn-variables net)))))
   '(t t))

  ;; 4e13-Probabilistic-Reasoning/ex_31
  ;; 4e/13/ELMU
  "ch4e13-ex31: the factors of the authors' answer, +y left out"
  ((ch4e13-seed 31))
  ((setq ch4e13-elmu (ch4e13-dag "U->W V->W V->X V->T W->Y X->Y T->Z")))
  ((multiple-value-bind (posterior steps)
       (elimination-ask 'Z '((Y . t)) ch4e13-elmu :order '(U V W T X))
     (list (mapcar #'(lambda (step) (cons (car step) (ch4e13-sorted (cdr step)))) steps)
	   (ch4e13-close? (ch4e13-pt posterior)
			  (ch4e13-pt (enumeration-ask 'Z '((Y . t)) ch4e13-elmu)))))
   '(((U V W) (V T W X) (W T X) (T X Z) (X Z)) t))
  "(d) T, X, W, U, V keeps every factor at 2 variables, the fewest of any"
  "order"
  ((list (ch4e13-largest (ch4e13-steps 'Z '((Y . t)) ch4e13-elmu '(T X W U V)))
	 (reduce #'min (mapcar #'(lambda (order)
				   (ch4e13-largest (ch4e13-steps 'Z '((Y . t)) ch4e13-elmu order)))
			       (ch4e13-permutations '(U V W T X)))))
   '(2 2))

  ;; 4e13-Probabilistic-Reasoning/ex_33
  ;; 4e/13/ELMO
  "ch4e13-ex33: first A and then B, with cost 4 + 4 = 8, as in the authors'"
  "answer; first B and then A costs 8 + 4 = 12"
  ((ch4e13-seed 33))
  ((let* ((problem (ch4e13-make-elimination-order
		    (ch4e13-dag "A->B B->C B->D C->E D->E") 'D '((E . t) (C . t))))
	  (node (ch4e13-uniform-cost problem)))
     (list (node-state node) (node-g-cost node)
	   (+ (edge-cost problem (make-node :state nil) 'B '(B))
	      (edge-cost problem (make-node :state '(B)) 'A '(B A)))))
   '((A B) 8 12))

  ;; 4e13-Probabilistic-Reasoning/ex_34
  ;; 4e/13/TANB
  "ch4e13-ex34: (a), (b) the posterior of the class, with no evidence and"
  "with all the features; (c), (d) every order gives the same posterior,"
  "and the best ones keep the factors smallest"
  ((ch4e13-seed 34))
  ((let* ((net (ch4e13-dag
		"Y->X1 Y->X2 Y->X3 Y->X4 Y->X5 Y->X6 X1->X2 X2->X3 X2->X4 X4->X5 X4->X6"))
	  (features '(X1 X2 X3 X4 X5 X6)))
     (list (every #'(lambda (e)
		      (ch4e13-close? (ch4e13-pt (enumeration-ask 'Y e net))
				     (ch4e13-pt (elimination-ask 'Y e net))))
		  (cons nil (ch4e13-events features)))
	   (every #'(lambda (q)
		      (destructuring-bind (X e) q
			(let ((exact (ch4e13-pt (enumeration-ask X e net)))
			      (sizes nil))
			  (and (every #'(lambda (order)
					  (multiple-value-bind (posterior steps)
					      (elimination-ask X e net :order order)
					    (push (ch4e13-largest steps) sizes)
					    (ch4e13-close? (ch4e13-pt posterior) exact)))
				      (ch4e13-permutations
				       (remove-if #'(lambda (v) (or (eq v X) (assoc v e)))
						  (bn-variables net))))
			       (< (reduce #'min sizes) (reduce #'max sizes))))))
		  '((Y ((X5 . t))) (X3 ((X5 . t)))))))
   '(t t))

  ;; 4e13-Probabilistic-Reasoning/ex_35
  ;; 4e/13/CHEA
  "ch4e13-ex35: (a), (d) enumeration agrees with elimination; (c) the net"
  "asserts D independent of C given H, and nothing else; (e), (f) the"
  "decision network and the value of perfect information on H"
  ((setq ch4e13-chea
	 (bayes-net '((H () 4/5)
		      (D (H) (((t) . ((5 . 1/3) (10 . 1/3) (11 . 1/3)))
			      ((nil) . ((5 . 1/4) (10 . 1/2) (11 . 1/4))))
		       (5 10 11))
		      (C (H) (((t) . 1/4) ((nil) . 4/5)))))))
  ((let* ((net ch4e13-chea)
	  (e '((D . 10) (C . t)))
	  (honest (ch4e13-pt (enumeration-ask 'H e net)))
	  (payoff '(((arrest nil) . 4) ((arrest t) . -10) ((continue nil) . -2)
		    ((continue t) . 1)))
	  (decision (make-decision-network
		     :bn net :decision 'act :actions '(arrest continue) :utility-variables '(H)
		     :utility #'(lambda (a event)
				  (cdr (assoc (list a (event-value 'H event)) payoff
					      :test #'equal)))))
	  (meu #'(lambda (e) (nth-value 1 (decision-network-best-action decision e)))))
     (list (equal (enumeration-ask 'H '((D . 11)) net) (elimination-ask 'H '((D . 11)) net))
	   (= honest (ch4e13-pt (elimination-ask 'H e net)))
	   (loop for h in '(t nil)
		 always (loop for c in '(t nil)
			      always (equal (enumeration-ask 'D (list (cons 'H h) (cons 'C c)) net)
					    (enumeration-ask 'D (list (cons 'H h)) net))))
	   (every #'(lambda (a)
		      (= (decision-network-expected-utility decision a e)
			 (+ (* honest (cdr (assoc (list a t) payoff :test #'equal)))
			    (* (- 1 honest) (cdr (assoc (list a nil) payoff :test #'equal))))))
		  '(arrest continue))
	   (>= (- (+ (* honest (funcall meu (extend-event e 'H t)))
		     (* (- 1 honest) (funcall meu (extend-event e 'H nil))))
		  (funcall meu e))
	       0)))
   '(t t t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_36
  ;; 4e/13/VELT
  "ch4e13-ex36: the pointwise product and the sum, as in the authors' answer"
  ((let* ((f1 (make-factor :variables '(A B)
			   :table '(((t t) . 1/10) ((t nil) . 1/2) ((nil t) . 1/5)
				    ((nil nil) . 1/2))))
	  (f3 (make-factor :variables '(B D)
			   :table '(((t t) . 1/5) ((t nil) . 1/5) ((nil t) . 1/2)
				    ((nil nil) . 1/10))))
	  (joined (pointwise-product (list f1 f3)))
	  (f4 (sum-out-factor 'B joined)))
     (list (mapcar #'(lambda (e) (factor-value joined e)) (ch4e13-events '(A B D)))
	   (mapcar #'(lambda (e) (factor-value f4 e)) (ch4e13-events '(A D)))))
   '((1/50 1/50 1/4 1/20 1/25 1/25 1/4 1/20) (27/100 7/100 29/100 9/100)))

  ;; 4e13-Probabilistic-Reasoning/ex_37
  ;; 4e/13/BPAH
  "ch4e13-ex37: each factor is over variables still to be eliminated, or the"
  "query"
  ((ch4e13-seed 37))
  ((let ((net (ch4e13-dag "A->D B->E C->F D->H E->H F->H"))
	 (order '(B E C F D)))
     (multiple-value-bind (posterior steps) (elimination-ask 'A '((H . t)) net :order order)
       (list (mapcar #'car steps)
	     (ch4e13-close? (ch4e13-pt posterior)
			    (ch4e13-pt (enumeration-ask 'A '((H . t)) net)))
	     (loop for step in steps
		   for i from 1
		   always (ch4e13-subset? (cdr step) (cons 'A (nthcdr i order)))))))
   '((B E C F D) t t))

  ;; 4e13-Probabilistic-Reasoning/ex_38
  ;; 4e/13/LATT
  "ch4e13-ex38: eliminating row by row from the corner of the evidence keeps"
  "the factors small, and gives the posterior of the default order"
  ((ch4e13-seed 38))
  ((let* ((m 4) (n 5)
	  (net (ch4e13-dag
		(format nil "~{~A ~}"
			(append (loop for i from 1 to m
				      append (loop for j from 1 below n
						   collect (format nil "V~D~D->V~D~D" i j i (+ j 1))))
				(loop for i from 1 below m
				      append (loop for j from 1 to n
						   collect (format nil "V~D~D->V~D~D" i j (+ i 1) j)))))))
	  (e (list (cons (ch4e13-symbol (format nil "V~D~D" m n)) t)))
	  (hidden (remove-if #'(lambda (v) (or (eq v 'V11) (assoc v e))) (bn-variables net)))
	  (order (sort (copy-list hidden) #'>
		       :key #'(lambda (v) (let ((name (symbol-name v)))
					    (+ (* 10 (digit-char-p (char name 1)))
					       (digit-char-p (char name 2))))))))
     (multiple-value-bind (posterior steps) (elimination-ask 'V11 e net :order order)
       (multiple-value-bind (default default-steps) (elimination-ask 'V11 e net)
	 (list (ch4e13-close? (ch4e13-pt posterior) (ch4e13-pt default))
	       (<= (ch4e13-largest steps) (ch4e13-largest default-steps))))))
   '(t t))

  ;; 4e13-Probabilistic-Reasoning/ex_39
  ;; 4e/13/CUTS
  "ch4e13-ex39: (a) alphabetical elimination, as in the authors' answer; (b)"
  "with A instantiated the factors are those of N'; (c) the two"
  "instantiated results, weighted by P(a | +f), give P(H | +f)"
  ((ch4e13-seed 39))
  ((let ((N (ch4e13-dag "A->B A->C A->D A->E A->G B->E C->F D->G E->H F->H G->H"))
	 (N1 (ch4e13-dag "B->E C->F D->G E->H F->H G->H")))
     (list (ch4e13-widest-scope (ch4e13-steps 'H '((F . t)) N '(A B C D E G)))
	   (ch4e13-widest-scope (ch4e13-steps 'H '((F . t)) N1 '(B C D E G)))
	   (mapcar #'(lambda (a)
		       (ch4e13-largest (ch4e13-steps 'H (list '(F . t) (cons 'A a)) N
						     '(B C D E G))))
		   '(t nil))
	   (ch4e13-close?
	    (loop for a in '(t nil)
		  sum (* (ch4e13-pt (elimination-ask 'H (list '(F . t) (cons 'A a)) N))
			 (cdr (assoc a (enumeration-ask 'A '((F . t)) N)))))
	    (ch4e13-pt (enumeration-ask 'H '((F . t)) N)))))
   '((B C D E G) (G H) (2 2) t))

  ;; 4e13-Probabilistic-Reasoning/ex_40
  ;; 4e/13/WMCX
  "ch4e13-ex40: (a) the value given in the question"
  ((ch4e13-wmc '(and (or A B) (or (not B) (not C)) (or (not B) C))
	       '((A 7/10 . 3/10) (B 7/10 . 3/10) (C 7/10 . 3/10)))
   21/100)
  "(b) a translation of the chain A -> B -> C: a parameter symbol R for each"
  "row of each CPT, true exactly in the worlds that use that row, weighted"
  "by its entry"
  ((ch4e13-seed 40))
  ((let ((net (ch4e13-dag "A->B B->C")))
     (multiple-value-bind (S weight) (ch4e13-cpt-sentence net)
       (every #'(lambda (evidence)
		  (let* ((e (mapcar #'(lambda (pair) (ch4e13-literal (car pair) (cdr pair)))
				    evidence))
			 (p-true (ch4e13-wmc `(and ,S B ,@e) weight))
			 (p-false (ch4e13-wmc `(and ,S (not B) ,@e) weight)))
		    (ch4e13-close? (/ p-true (+ p-true p-false))
				   (ch4e13-pt (enumeration-ask 'B evidence net)))))
	      '(() ((C . t)) ((A) (C . t))))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_41
  ;; 4e/13/BLNK
  "ch4e13-ex41: as in the authors' answer for A, C, G, H, I, J, K; for B, D,"
  "E, F the authors' answer leaves out the other parents of a child (B: I,"
  "via E -> I and F -> I; D: F, via F -> G; E: F, via F -> I; F: D and E,"
  "via D -> G and E -> I)"
  ((setq ch4e13-blnk (ch4e13-dag (concatenate 'string "A->E A->B B->C B->E B->F B->I C->D "
					      "C->F C->G D->G D->K E->H E->I F->G F->I "
					      "F->J G->J G->K"))))
  ((mapcar #'(lambda (v) (cons v (ch4e13-sorted (markov-blanket v ch4e13-blnk))))
	   '(A B C D E F G H I J K))
   '((A B E) (B A C E F I) (C B D F G) (D C F G K) (E A B F H I) (F B C D E G I J)
     (G C D F J K) (H E) (I B E F) (J F G) (K D G)))
  "given its blanket, each variable is d-separated from the rest"
  ((every #'(lambda (v)
	      (let* ((mb (markov-blanket v ch4e13-blnk))
		     (rest (remove-if #'(lambda (w) (or (eq w v) (member w mb)))
				      (bn-variables ch4e13-blnk))))
		(or (null rest) (d-separated? v rest mb ch4e13-blnk))))
	  (bn-variables ch4e13-blnk))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_42
  ;; 4e/13/XYZS
  "ch4e13-ex42: rejection keeps exactly the samples consistent with the"
  "evidence, and both samplers converge to the exact posterior"
  ((setq ch4e13-xyz (bayes-net '((X () 2/5) (Y (X) (((t) . 2/3) ((nil) . 3/4)))
				 (Z (Y) (((t) . 1/3) ((nil) . 1/5)))))))
  ((ch4e13-seed 42))
  ((let* ((net ch4e13-xyz)
	  (e '((X . t) (Z . t)))
	  (exact (ch4e13-pt (enumeration-ask 'Y e net)))
	  (samples '(((X . t) (Y . t) (Z . t)) ((X) (Y . t) (Z . t)) ((X) (Y) (Z . t))
		     ((X . t) (Y) (Z)) ((X . t) (Y) (Z . t)))))
     (list (every #'(lambda (s)
		      (eq (consistent-event? s e)
			  (and (cdr (assoc 'X s)) (cdr (assoc 'Z s)) t)))
		  samples)
	   (< (abs (- (ch4e13-pt (rejection-sampling 'Y e net 20000)) exact)) 0.03)
	   (< (abs (- (ch4e13-pt (likelihood-weighting 'Y e net 20000)) exact)) 0.02)
	   (= exact (ch4e13-pt (elimination-ask 'Y e net)))))
   '(t t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_43
  ;; 4e/13/HIJK
  "ch4e13-ex43: the blankets, as in the authors' answer, and the Gibbs"
  "distribution of each, P(X | all the others), is the product of the"
  "answer: P(A | +b, +e) ~ P(A) P(+e | A, +b), P(F | ...) ~ P(F | +b, +c)"
  "P(+i | +e, F) P(+j | F, +g), P(K | +g)"
  ((ch4e13-seed 43))
  ((setq ch4e13-hijk (ch4e13-dag "A->E B->E B->F C->F C->G D->G E->H E->I F->I F->J G->J G->K")))
  ((mapcar #'(lambda (v) (ch4e13-sorted (markov-blanket v ch4e13-hijk))) '(A F K))
   '((B E) (B C E G I J) (G)))
  ((let* ((net ch4e13-hijk)
	  (state (mapcar #'(lambda (v) (cons v t)) (bn-variables net))))
     (flet ((p (X value event)
	      (bn-probability (bn-variable-node X net) value (extend-event event X value)))
	    (normalized (f) (/ (funcall f t) (+ (funcall f t) (funcall f nil)))))
       (let ((expected
	      (list (cons 'A (normalized #'(lambda (a) (* (p 'A a state)
							  (p 'E t (extend-event state 'A a))))))
		    (cons 'F (normalized #'(lambda (f) (* (p 'F f state)
							  (p 'I t (extend-event state 'F f))
							  (p 'J t (extend-event state 'F f))))))
		    (cons 'K (normalized #'(lambda (k) (p 'K k state)))))))
	 (every #'(lambda (pair)
		    (ch4e13-close? (ch4e13-pt (enumeration-ask (car pair)
							       (remove (car pair) state :key #'car)
							       net))
				   (cdr pair)))
		expected))))
   t)

  ;; 4e13-Probabilistic-Reasoning/ex_44
  ;; 4e/13/DANC
  "ch4e13-ex44: the likelihood weight of a sample is the product of the CPT"
  "entries of the evidence, and the samplers converge to the exact"
  "posteriors"
  ((setq ch4e13-dancing
	 (bayes-net '((S () 9/10) (C () 1/2) (M (S) (((t) . 4/5) ((nil) . 1/10)))
		      (N (S) (((t) . 7/10) ((nil) . 9/10)))
		      (D (C M N) (((t t t) . 9/10) ((t t nil) . 4/5) ((t nil t) . 4/5)
				  ((t nil nil) . 1/5) ((nil t t) . 4/5) ((nil t nil) . 1/2)
				  ((nil nil t) . 3/5) ((nil nil nil) . 1/10)))))))
  ((ch4e13-seed 44))
  ((let* ((net ch4e13-dancing)
	  (e '((S) (D))))
     (list (every #'(lambda (sample)
		      (< 0 (reduce #'* (mapcar #'(lambda (pair)
						   (bn-probability (bn-variable-node (car pair) net)
								   (cdr pair) sample))
					       e))
			 1))
		  '(((S) (C . t) (M . t) (N . t) (D)) ((S) (C . t) (M) (N) (D))))
	   (< (abs (- (ch4e13-pt (likelihood-weighting 'M e net 20000))
		      (ch4e13-pt (enumeration-ask 'M e net))))
	      0.02)
	   (let ((exact (ch4e13-pt (enumeration-ask 'M '((D . t) (S . t)) net))))
	     (and (< (abs (- (ch4e13-pt (rejection-sampling 'M '((D . t) (S . t)) net 20000))
			     exact))
		     0.02)
		  (= exact (ch4e13-pt (elimination-ask 'M '((D . t) (S . t)) net)))))))
   '(t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_45
  ;; 4e/13/MONY
  "ch4e13-ex45: (b), (c) as in the authors' answer"
  ((setq ch4e13-money
	 (let ((values (loop for v from 1 to 100 collect v)))
	   (flet ((uniform-below (k)
		    (mapcar #'(lambda (v) (cons v (if (<= v k) (/ 1 k) 0))) values)))
	     (bayes-net
	      (list (list 'A nil (mapcar #'(lambda (v) (cons v 1/100)) values) values)
		    (list 'B '(A) (mapcar #'(lambda (a) (cons (list a) (uniform-below a))) values)
			  values)
		    (list 'C '(B) (mapcar #'(lambda (b) (cons (list b) (uniform-below b))) values)
			  values)
		    (list 'D '(C) (mapcar #'(lambda (c) (cons (list c) (uniform-below c))) values)
			  values)))))))
  ((let ((PB (elimination-ask 'B nil ch4e13-money))
	 (PA (elimination-ask 'A '((B . 30)) ch4e13-money)))
     (list (every #'(lambda (b)
		      (= (cdr (assoc b PB))
			 (/ (loop for a from b to 100 sum (/ 1 a)) 100)))
		  '(1 7 50 100))
	   (loop for a from 30 to 100
		 always (= (* a (cdr (assoc a PA))) (* 30 (cdr (assoc 30 PA)))))))
   '(t t))
  "(d) rejection keeps only the first sample, with A > 50: estimate 1"
  ((let ((samples '((52 21 10 5) (34 21 6 3) (96 48 12 2) (13 12 10 1) (54 12 11 6)
		    (91 32 31 29))))
     (remove-if-not #'(lambda (s) (consistent-event? (mapcar #'cons '(A B C D) s) '((D . 5))))
		    samples))
   '((52 21 10 5)))
  "(e) the weights P(D = 5 | c) and the estimate, as in the authors' answer"
  "(whose question renames A, B, C, D to S, J, B, X), and the exact value"
  "(in units of 1/1000)"
  ((let* ((samples '((52 21 10 5) (34 21 4 5) (87 12 10 5) (41 12 5 5) (91 32 4 5)))
	  (weights (mapcar #'(lambda (s)
			       (bn-probability (bn-variable-node 'D ch4e13-money) 5
					       (mapcar #'cons '(A B C D) s)))
			   samples))
	  (PA (elimination-ask 'A '((D . 5)) ch4e13-money)))
     (list weights
	   (/ (loop for w in weights for s in samples when (> (first s) 50) sum w)
	      (reduce #'+ weights))
	   (round (* 1000 (loop for a from 51 to 100 sum (cdr (assoc a PA)))))))
   '((1/10 0 1/10 1/5 0) 1/2 511))

  ;; 4e13-Probabilistic-Reasoning/ex_46
  ;; 4e/13/SMPL
  "ch4e13-ex46: the hint of the question, P(f, m) = .181, is not what the"
  "CPTs of the figure give (in units of 1/10000); the prior probability of a"
  "sample is the product of the CPT entries along it, and prior sampling"
  "draws it with that frequency"
  ((setq ch4e13-smpl
	 (bayes-net '((R () 2/5) (E (R) (((t) . 3/10) ((nil) . 3/5)))
		      (W (R) (((t) . 9/10) ((nil) . 1/5)))
		      (M (E W) (((t t) . 1/10) ((t nil) . 9/20) ((nil t) . 7/20) ((nil nil) . 9/10)))
		      (F (W) (((t) . 3/20) ((nil) . 3/4)))))))
  ((ch4e13-seed 46))
  ((let* ((net ch4e13-smpl)
	  (P (ch4e13-joint net))
	  (sample '((R . t) (E) (W . t) (M) (F . t))))
     (list (round (* 10000 (ch4e13-prob P '((F . t) (M . t)))))
	   (= (ch4e13-prob P '((F . t) (M . t)))
	      (* (ch4e13-pt (enumeration-ask 'M '((F . t)) net))
		 (ch4e13-pt (enumeration-ask 'F nil net))))
	   (every #'(lambda (s)
		      (= (ch4e13-prob P s)
			 (reduce #'* (mapcar #'(lambda (node)
						 (bn-probability
						  node (event-value (bn-node-variable node) s) s))
					     (bayes-net-nodes net)))))
		  (list '((R . t) (E . t) (W) (M . t) (F . t)) sample))
	   (< (abs (- (/ (loop repeat 20000 count (equal (prior-sample net) sample)) 20000)
		      (ch4e13-prob P sample)))
	      0.005)))
   '(2682 t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_48
  ;; 4e/13/SMP2
  "ch4e13-ex48: (a) the fraction of rejected samples is 1 - P(+a); (b), (c)"
  "likelihood weighting converges to the exact posterior; (d) Gibbs"
  "sampling handles the downstream evidence of P(C | +d), with 5000 sweeps"
  "of the 3 nonevidence variables (GIBBS-ASK counts single steps)"
  ((setq ch4e13-smp2
	 (bayes-net '((A () 1/10) (B () 7/10)
		      (C (A B) (((t t) . 1/4) ((nil t) . 3/5) ((t nil) . 1/2) ((nil nil) . 1/5)))
		      (D (C) (((t) . 1/2) ((nil) . 4/5)))))))
  ((ch4e13-seed 48))
  ((let* ((net ch4e13-smp2)
	  (kept (loop repeat 20000 count (event-value 'A (prior-sample net))))
	  (e '((A . t) (D . t))))
     (list (< (abs (- (- 1 (/ kept 20000)) (- 1 (ch4e13-pt (enumeration-ask 'A nil net))))) 0.01)
	   (< (abs (- (cdr (assoc nil (likelihood-weighting 'B e net 20000)))
		      (cdr (assoc nil (enumeration-ask 'B e net)))))
	      0.02)
	   (< (abs (- (ch4e13-pt (gibbs-ask 'C '((D . t)) net (* 3 5000)))
		      (ch4e13-pt (enumeration-ask 'C '((D . t)) net))))
	      0.03)))
   '(t t t))

  ;; 4e13-Probabilistic-Reasoning/ex_49
  ;; 4e/13/ZGZG
  "ch4e13-ex49: (a) D1 is independent of S4, as in the authors' answer, also"
  "in the numbers; (b) P(s1, -s2 | D1) = P(s1 | D1) sum_d2 P(d2) P(-s2 |"
  "D1, d2), as in the authors' answer; (d) with the symptoms observed, the"
  "blanket of a disease has at most two diseases; (g) D1 is not"
  "independent of S3 given S1, S2: the expert is wrong"
  ((ch4e13-seed 49))
  ((let* ((k 3)
	  (net (ch4e13-dag (format nil "~{D~D->S~D D~D->S~D ~}"
				   (loop for i from 1 to k append (list i i i (+ i 1))))))
	  (symptoms (loop for j from 1 to (+ k 1) collect (ch4e13-symbol (format nil "S~D" j))))
	  (P (ch4e13-joint net)))
     (flet ((p (X value event) (bn-probability (bn-variable-node X net) value event)))
       (list (d-separated? 'D1 'S4 nil net)
	     (ch4e13-close? (ch4e13-pt (enumeration-ask 'D1 '((S4 . t)) net))
			    (ch4e13-pt (enumeration-ask 'D1 nil net)))
	     (every #'(lambda (d1)
			(ch4e13-close?
			 (/ (ch4e13-prob P (list '(S1 . t) '(S2) (cons 'D1 d1)))
			    (ch4e13-prob P (list (cons 'D1 d1))))
			 (* (p 'S1 t (list (cons 'D1 d1)))
			    (loop for d2 in '(t nil)
				  sum (* (p 'D2 d2 nil)
					 (p 'S2 nil (list (cons 'D1 d1) (cons 'D2 d2))))))))
		    '(t nil))
	     (loop for i from 1 to k
		   always (<= (count-if-not #'(lambda (v) (member v symptoms))
					    (markov-blanket (ch4e13-symbol (format nil "D~D" i)) net))
			      2))
	     (d-separated? 'D1 'S3 '(S1 S2) net))))
   '(t t t t nil))

  ;; 4e13-Probabilistic-Reasoning/ex_52
  ;; 4e/13/DOOR
  "ch4e13-ex52: in the back-door graph (the arrows out of X removed),"
  "d-separation of X and Y, with and without Z, agrees with the numbers"
  ((ch4e13-seed 52))
  ((loop for (nil . edges) in *ch4e13-door*
	 always (let* ((back-door (remove 'X (ch4e13-edges edges) :key #'first))
		       (net (ch4e13-make-dag back-door '(X Y Z) nil))
		       (P (ch4e13-joint net)))
		  (every #'(lambda (Z)
			     (eq (d-separated? 'X 'Y Z net) (ch4e13-independent? P 'X 'Y Z)))
			 '(() (Z)))))
   t)
  )
