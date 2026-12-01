;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch14.lisp

;;;; Tests of the exercises of chapter 14

(defun ch14-p (dist &optional (value t))
  (probability-of value dist))

;;; A bag of three coins with heads probabilities PA, PB and PC

(defun ch14-coin-net (pa pb pc)
  "The coin drawn (A, B or C, uniformly) and three flips X1, X2, X3."
  (bayes-net (cons '(coin () ((a . 1/3) (b . 1/3) (c . 1/3)) (a b c))
		   (loop for x in '(x1 x2 x3)
			 collect `(,x (coin) (((a) . ,pa) ((b) . ,pb) ((c) . ,pc)))))))

(defun ch14-boolean-coin-net (pa pb pc)
  "The same model with Boolean variables only, so that ELIMINATION-ASK
  applies: IS-A is true for coin A, IS-B for coin B, neither for coin C."
  (bayes-net (cons '(is-a () 1/3)
		   (cons '(is-b (is-a) (((t) . 0) ((nil) . 1/2)))
			 (loop for x in '(x1 x2 x3)
			       collect `(,x (is-a is-b) (((t t) . ,pa) ((t nil) . ,pa)
							 ((nil t) . ,pb)
							 ((nil nil) . ,pc))))))))

(defun ch14-coin-check (pa pb pc)
  "Two heads and one tail: the posterior of the coin by enumeration on the
  three-valued network agrees with elimination (and enumeration) on the
  Boolean one, and its most likely coin is the one of largest likelihood
  p^2 (1 - p)."
  (let* ((e '((x1 . t) (x2 . t) (x3 . nil)))
	 (posterior (enumeration-ask 'coin e (ch14-coin-net pa pb pc)))
	 (boolean (ch14-boolean-coin-net pa pb pc))
	 (likelihood #'(lambda (coin)
			 (let ((p (ecase coin (a pa) (b pb) (c pc))))
			   (* p p (- 1 p))))))
    (and (approximately-equal (ch14-p posterior 'a)
			      (ch14-p (elimination-ask 'is-a e boolean)) 1e-5)
	 (approximately-equal (ch14-p posterior 'b)
			      (ch14-p (elimination-ask 'is-b e boolean)) 1e-5)
	 (approximately-equal (ch14-p posterior 'a)
			      (ch14-p (enumeration-ask 'is-a e boolean)) 1e-5)
	 (eq (car (the-biggest #'cdr posterior))
	     (the-biggest likelihood '(a b c))))))

;;; The chain X -> Y -> Z with random CPTs

(defun ch14-random-chain ()
  (let ((px (random 1.0d0)) (y1 (random 1.0d0)) (y0 (random 1.0d0))
	(z1 (random 1.0d0)) (z0 (random 1.0d0)))
    (values (bayes-net `((x () ,px)
			 (y (x) (((t) . ,y1) ((nil) . ,y0)))
			 (z (y) (((t) . ,z1) ((nil) . ,z0)))))
	    z1 z0)))

;;; Noisy-OR and its deterministic version with auxiliary variables

(defparameter *ch14-cause-priors* '((cold . 1/10) (flu . 1/20) (malaria . 1/100)))
(defparameter *ch14-inhibitions* '((cold . 3/5) (flu . 1/5) (malaria . 1/10)))

(defun ch14-noisy-or-net ()
  (bayes-net
   (append (mapcar #'(lambda (c) (list (car c) () (cdr c))) *ch14-cause-priors*)
	   (list (list 'fever (mapcar #'car *ch14-cause-priors*)
		       (mapcar #'(lambda (vals)
				   (cons vals
					 (- 1 (reduce #'* (mapcar #'(lambda (v q)
								      (if v (cdr q) 1))
								  vals *ch14-inhibitions*)))))
			       (all-assignments (mapcar #'car *ch14-cause-priors*))))))))

(defun ch14-fires (cause)
  (intern (format nil "CH14-~A-FIRES" cause)))

(defun ch14-deterministic-or-net ()
  "Each cause fires (is not inhibited) with probability 1 - q, and Fever
  is the deterministic OR of the firings."
  (bayes-net
   (append (mapcar #'(lambda (c) (list (car c) () (cdr c))) *ch14-cause-priors*)
	   (mapcar #'(lambda (q)
		       (list (ch14-fires (car q)) (list (car q))
			     `(((t) . ,(- 1 (cdr q))) ((nil) . 0))))
		   *ch14-inhibitions*)
	   (let ((fires (mapcar #'(lambda (q) (ch14-fires (car q))) *ch14-inhibitions*)))
	     (list (list 'fever fires
			 (mapcar #'(lambda (vals) (cons vals (if (some #'identity vals) 1 0)))
				 (all-assignments fires))))))))

(defun ch14-evidence-combinations (variables)
  "All the events that leave each of VARIABLES unobserved, true or false."
  (if (null variables)
      (list nil)
    (let ((rest (ch14-evidence-combinations (rest variables))))
      (append rest
	      (mapcar #'(lambda (e) (cons (cons (first variables) t) e)) rest)
	      (mapcar #'(lambda (e) (cons (cons (first variables) nil) e)) rest)))))

;;; The telescopes: N stars, and the counts M1, M2 of two telescopes

(defun ch14-telescope-cpt (e f)
  "P(M | N) for N in 1..3 and M in 0..4: out of focus (probability F) the
  telescope counts no star; otherwise it is off by one star either way with
  probability E."
  (loop for n from 1 to 3
	collect (cons (list n)
		      (loop for m from 0 to 4
			    collect (cons m (+ (if (= m 0) f 0)
					       (* (- 1 f)
						  (+ (if (= m n) (- 1 e) 0)
						     (if (= m (- n 1)) (/ e 2) 0)
						     (if (= m (+ n 1)) (/ e 2) 0)))))))))

(defun ch14-telescope-net (e f)
  (let ((cpt (ch14-telescope-cpt e f)))
    (bayes-net `((n () ((1 . 1/3) (2 . 1/3) (3 . 1/3)) (1 2 3))
		 (m1 (n) ,cpt (0 1 2 3 4))
		 (m2 (n) ,cpt (0 1 2 3 4))))))

(defun ch14-telescope-posterior (e f m1 m2)
  "P(N | M1, M2) written out: the prior times the two likelihoods, normalized."
  (let ((cpt (ch14-telescope-cpt e f)))
    (normalize-distribution
     (loop for n from 1 to 3
	   collect (cons n (* 1/3
			      (probability-of m1 (cdr (assoc (list n) cpt :test #'equal)))
			      (probability-of m2 (cdr (assoc (list n) cpt :test #'equal)))))))))

;;; The politics network

(defparameter *ch14-politics-net*
  (bayes-net '((b () 9/10)
	       (m () 1/10)
	       (i (b m) (((t t) . 9/10) ((t nil) . 1/2) ((nil t) . 1/2) ((nil nil) . 1/10)))
	       (g (b i m) (((t t t) . 9/10) ((t t nil) . 4/5) ((t nil t) . 0)
			   ((t nil nil) . 0) ((nil t t) . 1/5) ((nil t nil) . 1/10)
			   ((nil nil t) . 0) ((nil nil nil) . 0)))
	       (j (g) (((t) . 9/10) ((nil) . 0))))))

(defun ch14-joint-entry (bn event)
  "The probability of a complete EVENT by enumeration over all the nodes."
  (enumerate-all (bayes-net-nodes bn) event))

;;; Counting the work of enumeration and elimination

(defun ch14-count-calls (names thunk)
  "Call THUNK while counting the calls of the global functions NAMES."
  (let ((count 0)
	(originals (mapcar #'symbol-function names)))
    (unwind-protect
	 (progn
	   (loop for name in names
		 for original in originals
		 do (let ((f original))
		      (setf (symbol-function name)
			    #'(lambda (&rest args) (incf count) (apply f args)))))
	   (funcall thunk)
	   count)
      (loop for name in names
	    for original in originals
	    do (setf (symbol-function name) original)))))

(defun ch14-x (i)
  (intern (format nil "CH14-X~D" i)))

(defun ch14-chain-net (n)
  (bayes-net (cons `(,(ch14-x 1) () 1/2)
		   (loop for i from 2 to n
			 collect `(,(ch14-x i) (,(ch14-x (- i 1)))
				   (((t) . 3/4) ((nil) . 1/4)))))))

(defun ch14-chain-counts (n)
  "The calls of the CPTs and factors made by enumeration and by elimination
  for P(X1 | Xn = true) on the chain of N variables."
  (let ((bn (ch14-chain-net n))
	(e (list (cons (ch14-x n) t))))
    (list (ch14-count-calls '(bn-probability)
			    #'(lambda () (enumeration-ask (ch14-x 1) e bn)))
	  (ch14-count-calls '(bn-probability factor-value)
			    #'(lambda () (elimination-ask (ch14-x 1) e bn))))))

;;; A 3-SAT sentence as a Bayes net

(defun ch14-literal-holds (literal event)
  (if (consp literal)
      (not (cdr (assoc (second literal) event)))
    (cdr (assoc literal event))))

(defun ch14-sat-net (variables clauses)
  "Root variables of prior 1/2, one deterministic node per clause (the OR of
  its literals) and the node CH14-SAT, the AND of the clauses."
  (let ((names (loop for i from 1 to (length clauses)
		     collect (intern (format nil "CH14-CLAUSE-~D" i)))))
    (bayes-net
     (append
      (mapcar #'(lambda (v) (list v () 1/2)) variables)
      (loop for clause in clauses
	    for name in names
	    collect (let ((parents (remove-duplicates
				    (mapcar #'(lambda (l) (if (consp l) (second l) l))
					    clause))))
		      (list name parents
			    (mapcar #'(lambda (vals)
					(cons vals
					      (if (some #'(lambda (l)
							    (ch14-literal-holds
							     l (mapcar #'cons parents vals)))
							clause)
						  1 0)))
				    (all-assignments parents)))))
      (list (list 'ch14-sat names
		  (mapcar #'(lambda (vals) (cons vals (if (every #'identity vals) 1 0)))
			  (all-assignments names))))))))

(defun ch14-count-models (variables clauses)
  (count-if #'(lambda (vals)
		(let ((event (mapcar #'cons variables vals)))
		  (every #'(lambda (clause)
			     (some #'(lambda (l) (ch14-literal-holds l event)) clause))
			 clauses)))
	    (all-assignments variables)))

(defun ch14-sat-check (variables clauses)
  (let ((p (ch14-p (enumeration-ask 'ch14-sat nil (ch14-sat-net variables clauses))))
	(model (dpll-satisfiable (cons 'and (mapcar #'(lambda (c) (cons 'or c))
						    clauses)))))
    (and (= (* p (expt 2 (length variables))) (ch14-count-models variables clauses))
	 (eq (> p 0) (not (null model))))))

;;; The Markov chain of Gibbs sampling

(defun ch14-gibbs-matrix (bn evidence variables)
  "The transition matrix over the assignments of the nonevidence VARIABLES
  (in the order of ALL-ASSIGNMENTS) when Gibbs sampling picks one of them
  at random and samples it given its Markov blanket."
  (let ((states (all-assignments variables))
	(k (length variables)))
    (mapcar
     #'(lambda (y)
	 (mapcar
	  #'(lambda (y2)
	      (/ (loop for v in variables
		       for i from 0
		       sum (if (loop for j below k
				     always (or (= j i) (eq (nth j y) (nth j y2))))
			       (let ((p (markov-blanket-probability
					 (bn-variable-node v bn)
					 (append (mapcar #'cons variables y) evidence)
					 bn)))
				 (if (nth i y2) p (- 1 p)))
			     0))
		 k))
	  states))
     states)))

(defun ch14-stationary (matrix &optional (steps 2000))
  "The stationary distribution of a Markov chain, by power iteration."
  (let ((pi-vector (normalize-vector (make-list (length matrix) :initial-element 1))))
    (dotimes (i steps pi-vector)
      (setf pi-vector (matrix-vector-multiply (transpose matrix) pi-vector)))))

;;; Arc reversal on a Boolean network

(defun ch14-cpt-of (parents fn)
  "A Boolean CPT on PARENTS whose entry for each assignment, given as an
  event, is (FN event)."
  (mapcar #'(lambda (vals) (cons vals (funcall fn (mapcar #'cons parents vals))))
	  (all-assignments parents)))

(defun ch14-reverse-arc (bn x y)
  "The network BN with the arc X -> Y reversed: Y gets the parents of X and
  its own (but X), X gets those and Y, and the new CPTs come from
  P(y | ...) = sum_x P(y | x, ...) P(x | ...) and Bayes' rule.  X and Y must
  be consecutive in the topological order, or have no node between them
  that depends on X."
  (let* ((node-x (bn-variable-node x bn))
	 (node-y (bn-variable-node y bn))
	 (y-parents (remove-duplicates (append (remove x (bn-node-parents node-y))
					       (bn-node-parents node-x))
				       :from-end t))
	 (x-parents (append y-parents (list y))))
    (flet ((joint-xy (xv yv event)
	     ;; P(x, y | the parents of both), from the old CPTs
	     (let ((full (extend-event (extend-event event x xv) y yv)))
	       (* (bn-probability node-x xv full) (bn-probability node-y yv full)))))
      (let ((new-y (make-bn-node
		    :variable y :parents y-parents
		    :cpt (ch14-cpt-of y-parents
				      #'(lambda (e) (+ (joint-xy t t e) (joint-xy nil t e))))))
	    (new-x (make-bn-node
		    :variable x :parents x-parents
		    :cpt (ch14-cpt-of x-parents
				      #'(lambda (e)
					  (let ((yv (event-value y e)))
					    (/ (joint-xy t yv e)
					       (+ (joint-xy t yv e) (joint-xy nil yv e)))))))))
	(make-bayes-net
	 :nodes (loop for node in (bayes-net-nodes bn)
		      for v = (bn-node-variable node)
		      unless (eq v x)
			append (if (eq v y) (list new-y new-x) (list node))))))))

(defun ch14-random-cpt (parents)
  (ch14-cpt-of parents #'(lambda (e) (declare (ignore e)) (+ 0.05d0 (random 0.9d0)))))

(defun ch14-random-uvwxy-net ()
  "U -> X, V -> X, V -> Y, W -> Y, X -> Y with random CPTs."
  (bayes-net `((u () ,(+ 0.05d0 (random 0.9d0)))
	       (v () ,(+ 0.05d0 (random 0.9d0)))
	       (w () ,(+ 0.05d0 (random 0.9d0)))
	       (x (u v) ,(ch14-random-cpt '(u v)))
	       (y (x v w) ,(ch14-random-cpt '(x v w))))))

(defun ch14-parameters (bn)
  "The number of independent parameters of a Boolean network."
  (reduce #'+ (bayes-net-nodes bn) :key #'(lambda (node) (length (bn-node-cpt node)))))

(defun ch14-same-joint-p (bn1 bn2 tolerance)
  "Do the two networks give every complete event the same probability?"
  (let ((variables (bn-variables bn1)))
    (every #'(lambda (vals)
	       (let ((event (mapcar #'cons variables vals)))
		 (approximately-equal (ch14-joint-entry bn1 event)
				      (ch14-joint-entry bn2 event) tolerance)))
	   (all-assignments variables))))

;;; The handedness network (a): the gene of the child from those of the parents

(defun ch14-handedness-net (q m)
  "Gf and Gm are left-handed genes with prior Q; the child gets the gene of
  a parent chosen at random, mutated with probability M."
  (bayes-net `((gf () ,q)
	       (gm () ,q)
	       (gc (gf gm) ,(ch14-cpt-of '(gf gm)
					 #'(lambda (e)
					     (+ (* 1/2 (if (event-value 'gf e) (- 1 m) m))
						(* 1/2 (if (event-value 'gm e) (- 1 m) m)))))))))

(defun ch14-handedness-map (q m)
  "P(Gc = l) written out from the prior Q of the parents' genes."
  (+ (* q q (- 1 m)) (* 2 q (- 1 q) 1/2) (* (- 1 q) (- 1 q) m)))

;;; The nuclear power station: T high temperature, G high reading, A alarm,
;;; FG faulty gauge, FA faulty alarm

(defun ch14-nuclear-net (x y)
  "The gauge reads right with probability X when it works and Y when it
  is faulty (more likely at high temperature); the alarm sounds when it
  works and the reading is high."
  (bayes-net `((temp () 1/10)
	       (fg (temp) (((t) . 3/10) ((nil) . 1/20)))
	       (fa () 1/50)
	       (g (temp fg) ,(ch14-cpt-of '(temp fg)
					  #'(lambda (e)
					      (let ((right (if (event-value 'fg e) y x)))
						(if (event-value 'temp e) right (- 1 right))))))
	       (a (g fa) ,(ch14-cpt-of '(g fa)
				       #'(lambda (e)
					   (if (and (event-value 'g e) (not (event-value 'fa e)))
					       1 0)))))))

;;; Sampling a discrete distribution: by the CDF and by an alias table

(defun ch14-alias-table (distribution)
  "Vose's alias table of an alist DISTRIBUTION: a vector of (value
  probability alias) triples, one per value."
  (let* ((k (length distribution))
	 (values (map 'vector #'car distribution))
	 (scaled (map 'vector #'(lambda (pair) (* k (cdr pair))) distribution))
	 (prob (make-array k :initial-element 1))
	 (alias (make-array k :initial-element nil))
	 (small nil) (large nil))
    (dotimes (i k)
      (if (< (aref scaled i) 1) (push i small) (push i large)))
    (loop while (and small large)
	  do (let ((s (pop small)) (l (pop large)))
	       (setf (aref prob s) (aref scaled s)
		     (aref alias s) l)
	       (decf (aref scaled l) (- 1 (aref scaled s)))
	       (if (< (aref scaled l) 1) (push l small) (push l large))))
    (let ((table (make-array k)))
      (dotimes (i k table)
	(setf (aref table i)
	      (list (aref values i) (aref prob i)
		    (and (aref alias i) (aref values (aref alias i)))))))))

(defun ch14-alias-sample (table)
  "Constant time: a uniform column, then its value or its alias."
  (destructuring-bind (value p alias) (aref table (random (length table)))
    (if (or (null alias) (< (random 1.0d0) p)) value alias)))

(defun ch14-frequencies (sampler values n)
  (let ((counts (mapcar #'(lambda (v) (cons v 0)) values)))
    (dotimes (i n)
      (incf (cdr (assoc (funcall sampler) counts))))
    (mapcar #'(lambda (pair) (cons (car pair) (/ (cdr pair) n))) counts)))

;;; Soccer: three teams of quality 0..3 and the outcomes of their matches

(defun ch14-match-cpt ()
  "P(outcome | X, Y): the better team wins more often, draws are 0.4."
  (loop for x from 0 to 3
	nconc (loop for y from 0 to 3
		    collect (let* ((d (- x y))
				   (pw (+ 3/10 (/ d 10)))
				   (pl (- 3/10 (/ d 10))))
			      (cons (list x y)
				    (list (cons 'win pw) (cons 'draw (- 1 pw pl))
					  (cons 'loss pl)))))))

(defun ch14-soccer-net ()
  (let ((prior '((0 . 1/4) (1 . 1/4) (2 . 1/4) (3 . 1/4)))
	(cpt (ch14-match-cpt)))
    (bayes-net `((a () ,prior (0 1 2 3))
		 (b () ,prior (0 1 2 3))
		 (c () ,prior (0 1 2 3))
		 (ab (a b) ,cpt (win draw loss))
		 (ac (a c) ,cpt (win draw loss))
		 (bc (b c) ,cpt (win draw loss))))))

(defun ch14-blanket-distribution (node event bn)
  "The distribution of the variable of NODE (of any number of values) given
  its Markov blanket, from the values in EVENT."
  (let ((variable (bn-node-variable node))
	(children (bn-children (bn-node-variable node) bn)))
    (normalize-distribution
     (mapcar #'(lambda (value)
		 (let ((full (extend-event event variable value)))
		   (cons value
			 (* (bn-probability node value full)
			    (reduce #'* (mapcar #'(lambda (child)
						    (bn-probability
						     child
						     (event-value (bn-node-variable child) full)
						     full))
						children))))))
	     (bn-node-values node)))))

(defun ch14-gibbs-ask (query e bn n &optional (burn-in 0))
  "Gibbs sampling for multivalued variables: cycle through the nonevidence
  variables (each started at its first value), sample each given its
  Markov blanket, and count the values of QUERY after BURN-IN steps."
  (let* ((nonevidence (remove-if #'(lambda (node)
				     (event-assigns? (bn-node-variable node) e))
				 (bayes-net-nodes bn)))
	 (state (append e (mapcar #'(lambda (node)
				      (cons (bn-node-variable node)
					    (first (bn-node-values node))))
				  nonevidence)))
	 (counts (mapcar #'(lambda (v) (cons v 0))
			 (bn-node-values (bn-variable-node query bn)))))
    (dotimes (k n)
      (let ((node (nth (mod k (length nonevidence)) nonevidence)))
	(setf state (extend-event state (bn-node-variable node)
				  (sample-categorical
				   (ch14-blanket-distribution node state bn))))
	(when (>= k burn-in)
	  (incf (cdr (assoc (event-value query state) counts))))))
    (normalize-distribution counts)))

;;;; Helpers for the values of the community answers

(defun ch14-inhibited-net ()
  "Noisy-OR with an inhibitor root I_C for each cause C, of prior q_C, and
  the deterministic E_C = C ^ ~I_C; Fever is the OR of the E_C."
  (bayes-net
   (append
    (mapcar #'(lambda (c) (list (car c) () (cdr c))) *ch14-cause-priors*)
    (mapcar #'(lambda (c) (list (intern (format nil "I-~A" (car c))) () (cdr c)))
	    *ch14-inhibitions*)
    (mapcar #'(lambda (c)
		(let ((i (intern (format nil "I-~A" (car c)))))
		  (list (intern (format nil "E-~A" (car c))) (list (car c) i)
			'(((t t) . 0) ((t nil) . 1) ((nil t) . 0) ((nil nil) . 0)))))
	    *ch14-inhibitions*)
    (let ((es (mapcar #'(lambda (c) (intern (format nil "E-~A" (car c)))) *ch14-inhibitions*)))
      (list (list 'fever es
		  (mapcar #'(lambda (vals) (cons vals (if (some #'identity vals) 1 0)))
			  (all-assignments es))))))))

(defun ch14-answer-soccer-net ()
  "The soccer network with the table of P(win | d) of the community answer,
  P(loss | d) = P(win | -d)."
  (let* ((win '((-3 . 1/20) (-2 . 1/10) (-1 . 1/5) (0 . 7/20) (1 . 1/2) (2 . 7/10) (3 . 17/20)))
	 (prior '((0 . 1/4) (1 . 1/4) (2 . 1/4) (3 . 1/4)))
	 (cpt (loop for a from 0 to 3
		    nconc (loop for b from 0 to 3
				collect (let ((w (cdr (assoc (- a b) win)))
					      (l (cdr (assoc (- b a) win))))
					  (cons (list a b)
						(list (cons 'win w) (cons 'draw (- 1 w l))
						      (cons 'loss l))))))))
    (bayes-net `((a () ,prior (0 1 2 3))
		 (b () ,prior (0 1 2 3))
		 (c () ,prior (0 1 2 3))
		 (ab (a b) ,cpt (win draw loss))
		 (ac (a c) ,cpt (win draw loss))
		 (bc (b c) ,cpt (win draw loss))))))

(defun ch14-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

(deftest exercises-ch14
  "Test the exercises of chapter 14"

  ;; 14-Probabilistic-Reasoning/ex_1
  "ch14-ex01: the coin drawn after two heads and a tail (0.2, 0.6, 0.8)"
  ((ch14-coin-check 1/5 3/5 4/5) *)
  "As in the community answer"
  ((mapcar #'(lambda (c) (ch14-round (ch14-p (enumeration-ask 'coin '((x1 . t) (x2 . t) (x3 . nil))
							   (ch14-coin-net 1/5 3/5 4/5))
					     c)
				    3))
	   '(a b c))
   '(105/1000 474/1000 421/1000))

  ;; 14-Probabilistic-Reasoning/ex_2
  "ch14-ex02: the coin drawn after two heads and a tail (0.3, 0.6, 0.75)"
  ((ch14-coin-check 3/10 3/5 3/4) *)
  "As in the community answer"
  ((mapcar #'(lambda (c) (ch14-round (ch14-p (enumeration-ask 'coin '((x1 . t) (x2 . t) (x3 . nil))
							   (ch14-coin-net 3/10 3/5 3/4))
					     c)
				    3))
	   '(a b c))
   '(181/1000 414/1000 405/1000))

  ;; 14-Probabilistic-Reasoning/ex_3
  "ch14-ex03: P(z | y) on a chain X -> Y -> Z is the CPT entry of Z"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1403)) t))
  ((loop repeat 10
	 always (multiple-value-bind (bn z1 z0) (ch14-random-chain)
		  (and (approximately-equal (ch14-p (enumeration-ask 'z '((y . t)) bn))
					    z1 1e-5)
		       (approximately-equal (ch14-p (enumeration-ask 'z '((y . nil)) bn))
					    z0 1e-5))))
   *)

  ;; 14-Probabilistic-Reasoning/ex_5
  "ch14-ex05: Burglary and Earthquake are independent, but not given Alarm"
  ((ch14-p (enumeration-ask 'burglary '((earthquake . t)) *burglary-net*))
   (approximately-equal * (ch14-p (enumeration-ask 'burglary nil *burglary-net*)) 1e-5))
  ((ch14-p (enumeration-ask 'burglary '((earthquake . nil)) *burglary-net*))
   (approximately-equal * (ch14-p (enumeration-ask 'burglary nil *burglary-net*)) 1e-5))
  ((abs (- (ch14-p (enumeration-ask 'burglary '((alarm . t)) *burglary-net*))
	   (ch14-p (enumeration-ask 'burglary '((alarm . t) (earthquake . t))
				    *burglary-net*))))
   (> * 1e-3))
  "As in the community answer: P(b | a), P(e | a), P(b | a, e) and"
  "P(a, b, e) / P(a)"
  ((list (ch14-round (ch14-p (enumeration-ask 'burglary '((alarm . t)) *burglary-net*)) 4)
	 (ch14-round (ch14-p (enumeration-ask 'earthquake '((alarm . t)) *burglary-net*)) 4)
	 (ch14-round (ch14-p (enumeration-ask 'burglary '((alarm . t) (earthquake . t))
					      *burglary-net*))
		     4)
	 (ch14-round (/ (ch14-joint-entry *burglary-net* '((alarm . t) (burglary . t)
							   (earthquake . t)))
			(ch14-joint-entry *burglary-net* '((alarm . t))))
		     5))
   (approximately-equal * '(0.3736 0.2310 0.0033 0.00076) 1e-6))

  ;; 14-Probabilistic-Reasoning/ex_6
  "ch14-ex06: given its Markov blanket {Alarm}, JohnCalls tells nothing"
  "more about Burglary"
  ((every #'(lambda (j)
	      (approximately-equal
	       (enumeration-ask 'burglary (list '(alarm . t) (cons 'johncalls j))
				*burglary-net*)
	       (enumeration-ask 'burglary '((alarm . t)) *burglary-net*)
	       1e-5))
	  '(t nil))
   *)

  ;; 14-Probabilistic-Reasoning/ex_10
  "ch14-ex10: noisy-OR and its deterministic version agree on every query"
  ((let ((noisy (ch14-noisy-or-net))
	 (deterministic (ch14-deterministic-or-net))
	 (variables '(cold flu malaria fever)))
     (every #'(lambda (query)
		(every #'(lambda (e)
			   (approximately-equal (enumeration-ask query e noisy)
						(enumeration-ask query e deterministic)
						1e-5))
		       (ch14-evidence-combinations (remove query variables))))
	    variables))
   *)
  "As in the community answer: inhibitor roots I_C and deterministic E_C ="
  "C ^ ~I_C give the noisy-OR, e.g., 0.88 for a cold and the flu"
  ((let ((inhibited (ch14-inhibited-net)) (noisy (ch14-noisy-or-net)))
     (every #'(lambda (e)
		(= (ch14-p (enumeration-ask 'fever e inhibited))
		   (ch14-p (enumeration-ask 'fever e noisy))))
	    (ch14-evidence-combinations '(cold flu malaria))))
   t)
  ((ch14-p (enumeration-ask 'fever '((cold . t) (flu . t) (malaria . nil))
			    (ch14-inhibited-net)))
   22/25)

  ;; 14-Probabilistic-Reasoning/ex_14
  "ch14-ex14: the CPT of a telescope sums to 1, and M1 = 1, M2 = 3 rule out"
  "exactly the N of zero likelihood"
  ((every #'(lambda (row) (= (reduce #'+ (cdr row) :key #'cdr) 1))
	  (ch14-telescope-cpt 1/10 1/100))
   *)
  ((let ((posterior (enumeration-ask 'n '((m1 . 1) (m2 . 3))
				     (ch14-telescope-net 1/10 1/100)))
	 (cpt (ch14-telescope-cpt 1/10 1/100)))
     (every #'(lambda (n)
		(let ((likelihood (* (probability-of 1 (cdr (assoc (list n) cpt :test #'equal)))
				     (probability-of 3 (cdr (assoc (list n) cpt :test #'equal))))))
		  (eq (zerop likelihood) (zerop (probability-of n posterior)))))
	    '(1 2 3)))
   *)
  "As in the community answer: the table of P(M1 | N), with e/2 for each"
  "direction of error (e = 0.1, f = 0.05), and the numbers of stars"
  "compatible with M1 = 1 and M2 = 3 when N goes up to 10"
  ((mapcar #'(lambda (row) (mapcar #'cdr (cdr row))) (ch14-telescope-cpt 1/10 1/20))
   (let ((e 1/10) (f 1/20))
     (equal * (list (list (+ f (* e 1/2 (- 1 f))) (* (- 1 e) (- 1 f)) (* e 1/2 (- 1 f)) 0 0)
		    (list f (* e 1/2 (- 1 f)) (* (- 1 e) (- 1 f)) (* e 1/2 (- 1 f)) 0)
		    (list f 0 (* e 1/2 (- 1 f)) (* (- 1 e) (- 1 f)) (* e 1/2 (- 1 f)))))))
  ((flet ((possible (n m) (or (<= (abs (- m n)) 1) (if (<= n 3) (= m 0) (<= m (- n 3))))))
     (loop for n from 0 to 10 when (and (possible n 1) (possible n 3)) collect n))
   '(2 4 6 7 8 9 10))

  ;; 14-Probabilistic-Reasoning/ex_15
  "ch14-ex15: P(N | M1 = 2, M2 = 2) by enumeration and written out"
  ((enumeration-ask 'n '((m1 . 2) (m2 . 2)) (ch14-telescope-net 1/10 1/100))
   (approximately-equal * (ch14-telescope-posterior 1/10 1/100 2 2) 1e-5))
  ((enumeration-ask 'n '((m1 . 1) (m2 . 3)) (ch14-telescope-net 1/5 1/20))
   (approximately-equal * (ch14-telescope-posterior 1/5 1/20 1 3) 1e-5))
  "As in the community answer: <(e/2)^2, (1 - e)^2, (e/2)^2> normalized,"
  "with e = 0.1"
  ((enumeration-ask 'n '((m1 . 2) (m2 . 2)) (ch14-telescope-net 1/10 1/20))
   (and (= (probability-of 2 *) (/ 81/100 (+ 81/100 (* 2 1/400))))
	(equal (mapcar #'(lambda (n) (ch14-round (probability-of n *) 4)) '(1 2 3))
	       '(31/10000 9939/10000 31/10000))))

  ;; 14-Probabilistic-Reasoning/ex_16
  "ch14-ex16: a joint entry of the politics network, and P(J | b, i, m)"
  ((ch14-joint-entry *ch14-politics-net* '((b . t) (m . nil) (i . t) (g . t) (j . t)))
   (= * (* 9/10 (- 1 1/10) 1/2 4/5 9/10)))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (approximately-equal
    * (ch14-p (elimination-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
    1e-5))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (= * (+ (* 9/10 9/10) (* 1/10 0))))
  "As in the community answer: 0.2916 and 0.81"
  ((list (ch14-joint-entry *ch14-politics-net* '((b . t) (m . nil) (i . t) (g . t) (j . t)))
	 (ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*)))
   '(729/2500 81/100))

  ;; 14-Probabilistic-Reasoning/ex_17
  "ch14-ex17: another joint entry of the politics network"
  ((ch14-joint-entry *ch14-politics-net* '((b . t) (m . t) (i . t) (g . nil) (j . t)))
   (= * (* 9/10 1/10 9/10 (- 1 9/10) 0)))
  "As in the community answer: 0 and 0.81, and G independent of B and M"
  "given ~I"
  ((list (ch14-joint-entry *ch14-politics-net* '((b . t) (m . t) (i . t) (g . nil) (j . t)))
	 (ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
	 (loop for b in '(t nil)
	       always (loop for m in '(t nil)
			    always (= 0 (ch14-p (enumeration-ask 'g (list (cons 'b b) '(i . nil)
									  (cons 'm m))
								 *ch14-politics-net*))))))
   '(0 81/100 t))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (approximately-equal
    * (ch14-p (elimination-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
    1e-5))

  ;; 14-Probabilistic-Reasoning/ex_18
  "ch14-ex18: elimination agrees with enumeration, and on chains its work"
  "grows linearly while that of enumeration doubles at each variable"
  ((elimination-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
   (approximately-equal
    * (enumeration-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
    1e-5))
  ((setq ch14-counts (mapcar #'ch14-chain-counts '(4 5 6 7 8 9))))
  ((loop for (a b) on (mapcar #'first ch14-counts)
	 while b always (>= (/ b a) 3/2))
   *)
  ((let ((elimination (mapcar #'second ch14-counts)))
     (loop for (a b c) on elimination
	   while c always (= (- b a) (- c b))))
   *)
  ((let ((last-counts (car (last ch14-counts))))
     (< (second last-counts) (first last-counts)))
   *)
  "As in the community answer: P(B | j, m) = 0.284, the CPT lookups of"
  "enumeration, 3 * 2^(n-1) - 2 on the chains,"
  ((ch14-round (ch14-p (elimination-ask 'burglary '((johncalls . t) (marycalls . t))
					*burglary-net*))
	       3)
   284/1000)
  ((mapcar #'first ch14-counts) '(22 46 94 190 382 766))
  "and 30 lookups by enumeration for P(B | j, m) (the 16 of elimination in"
  "the answer, and its 4n - 4 on the chains, count only the lookups that"
  "build the factors, while here the factor lookups count too)"
  ((ch14-count-calls '(bn-probability)
		     #'(lambda () (enumeration-ask 'burglary '((johncalls . t) (marycalls . t))
						   *burglary-net*)))
   30)

  ;; 14-Probabilistic-Reasoning/ex_19
  "ch14-ex19: 3-SAT as a Bayes net: 2^n P(sat) counts the models"
  ((ch14-sat-check '(x1 x2 x3) '((x1 x2 x3) ((not x1) x2) ((not x2) (not x3))))
   *)
  ((ch14-sat-check '(x1 x2 x3)
		   (mapcar #'(lambda (signs)
			       (mapcar #'(lambda (v s) (if s v (list 'not v)))
				       '(x1 x2 x3) signs))
			   (all-assignments '(x1 x2 x3))))
   *)
  ((ch14-count-models '(x1 x2 x3)
		      (mapcar #'(lambda (signs)
				  (mapcar #'(lambda (v s) (if s v (list 'not v)))
					  '(x1 x2 x3) signs))
			      (all-assignments '(x1 x2 x3))))
   0)
  "As in the community answer: (X1 | X2 | ~X3) ^ (~X1 | X2 | X3) has 12"
  "models over X0..X3"
  ((ch14-p (enumeration-ask 'ch14-sat nil (ch14-sat-net '(x0 x1 x2 x3)
							'((x1 x2 (not x3)) ((not x1) x2 x3)))))
   12/16)

  ;; 14-Probabilistic-Reasoning/ex_21
  "ch14-ex21: the stationary distribution of the Gibbs chain for"
  "P(Rain | sprinkler, wetgrass) gives the answer of enumeration"
  ((setq ch14-q (ch14-gibbs-matrix *sprinkler-net* '((sprinkler . t) (wetgrass . t))
				   '(cloudy rain))))
  ((every #'(lambda (row) (approximately-equal (reduce #'+ row) 1 1e-5)) ch14-q) *)
  ((let ((pi-vector (ch14-stationary ch14-q)))
     ;; the states are (T T) (T NIL) (NIL T) (NIL NIL) for (Cloudy Rain)
     (+ (first pi-vector) (third pi-vector)))
   (approximately-equal
    * (ch14-p (enumeration-ask 'rain '((sprinkler . t) (wetgrass . t)) *sprinkler-net*))
    1e-5))
  "As in the community answer: the matrix, its stationary distribution, and"
  "P(rain | sprinkler, wetgrass) = 0.3204"
  ((approximately-equal ch14-q '((0.6296 0.0926 0.2778 0) (0.4074 0.1164 0 0.4762)
				 (0.2222 0 0.3856 0.3922) (0 0.0238 0.1078 0.8683))
			1e-4)
   t)
  ((ch14-stationary ch14-q)
   (approximately-equal (coerce * 'list) '(0.1424 0.0324 0.1780 0.6472) 1e-4))
  ((ch14-round (ch14-p (enumeration-ask 'rain '((sprinkler . t) (wetgrass . t)) *sprinkler-net*))
	       4)
   3204/10000)

  ;; 14-Probabilistic-Reasoning/ex_4
  "ch14-ex04: reversing X -> Y keeps the joint distribution and does not"
  "reduce the parameters"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1404)) t))
  ((loop repeat 5
	 always (let* ((bn (ch14-random-uvwxy-net))
		       (reversed (ch14-reverse-arc bn 'x 'y)))
		  (and (ch14-same-joint-p bn reversed 1e-9)
		       (>= (ch14-parameters reversed) (ch14-parameters bn))
		       (equal (bn-variables reversed) '(u v w y x))
		       (member 'y (bn-node-parents (bn-variable-node 'x reversed)))
		       (not (member 'x (bn-node-parents (bn-variable-node 'y reversed)))))))
   t)
  "As in the community answer: 15 and 27 parameters"
  ((let ((bn (ch14-random-uvwxy-net)))
     (list (ch14-parameters bn) (ch14-parameters (ch14-reverse-arc bn 'x 'y))))
   '(15 27))

  ;; 14-Probabilistic-Reasoning/ex_7
  "ch14-ex07: the gene of the child in network (a), and the equilibrium"
  "q = 1/2 of that map"
  ((every #'(lambda (q)
	      (= (ch14-p (enumeration-ask 'gc nil (ch14-handedness-net q 1/20)))
		 (ch14-handedness-map q 1/20)))
	  '(1/10 3/10 1/2 9/10))
   t)
  ((ch14-handedness-map 1/2 1/20) 1/2)
  ((ch14-p (enumeration-ask 'gc nil (ch14-handedness-net 1/2 1/20))) 1/2)
  "As in the community answer: 0.14, 0.5 and 0.77 for q = 0.1, 0.5, 0.8"
  ((mapcar #'(lambda (q) (ch14-round (ch14-p (enumeration-ask 'gc nil (ch14-handedness-net q 1/20)))
				     2))
	   '(1/10 1/2 4/5))
   '(14/100 1/2 77/100))

  ;; 14-Probabilistic-Reasoning/ex_11
  "ch14-ex11: samples of a two-node linear Gaussian network have the"
  "analytic covariance"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1411)) t))
  ((setq ch14-gaussian-net
	 ;; X1 ~ N(1, 2^2), X2 ~ N(X1/2 - 1, 1)
	 (hybrid-bayes-net '((x1 :gaussian () () ((() . (() 1 2))))
			     (x2 :gaussian () (x1) ((() . ((0.5d0) -1 1))))))))
  ((setq ch14-samples
	 (loop repeat 20000
	       collect (let ((event nil))
			 (dolist (node ch14-gaussian-net (reverse event))
			   (push (cons (hybrid-bn-node-variable node)
				       (hybrid-bn-sample node event))
				 event))))))
  ((let* ((xs (mapcar #'(lambda (e) (event-value 'x1 e)) ch14-samples))
	  (ys (mapcar #'(lambda (e) (event-value 'x2 e)) ch14-samples))
	  (mx (average xs)) (my (average ys))
	  (cov (lambda (u mu v mv)
		 (/ (reduce #'+ (mapcar #'(lambda (a b) (* (- a mu) (- b mv))) u v))
		    (- (length u) 1)))))
     ;; Var X1 = s1^2, Cov = a s1^2, Var X2 = a^2 s1^2 + s2^2
     (list (funcall cov xs mx xs mx) (funcall cov xs mx ys my)
	   (funcall cov ys my ys my)))
   (and (approximately-equal (first *) 4 0.15)
	(approximately-equal (second *) (* 0.5 4) 0.1)
	(approximately-equal (third *) (+ (* 0.25 4) 1) 0.1)))
  "The analytic covariance of the community answer"
  ((let ((s1 2) (a 1/2) (s2 1))
     (list (list (* s1 s1) (* a s1 s1)) (list (* a s1 s1) (+ (* a a s1 s1) (* s2 s2)))))
   '((4 2) (2 2)))
  "The density of the linear Gaussian node is that of N(a x1 + b, s2^2)"
  ((hybrid-bn-probability (second ch14-gaussian-net) 0.1d0 '((x1 . 0.7d0)))
   (approximately-equal * (let ((z (- 0.1d0 (* 0.5d0 0.7d0) -1)))
			    (/ (exp (/ (* z z) -2)) (sqrt (* 2 pi))))
			1e-9))

  ;; 14-Probabilistic-Reasoning/ex_13
  "ch14-ex13: the nuclear alarm network gives the same P(T | a, not FA,"
  "not FG) by enumeration, by elimination and written out"
  ((setq ch14-nuclear (ch14-nuclear-net 19/20 2/5)))
  ((ch14-p (enumeration-ask 'temp '((a . t) (fa . nil) (fg . nil)) ch14-nuclear))
   (let ((high (* 1/10 (- 1 3/10) 19/20))
	 (normal (* 9/10 (- 1 1/20) (- 1 19/20))))
     (= * (/ high (+ high normal)))))
  ((ch14-p (elimination-ask 'temp '((a . t) (fa . nil) (fg . nil)) ch14-nuclear))
   (approximately-equal
    * (ch14-p (enumeration-ask 'temp '((a . t) (fa . nil) (fg . nil)) ch14-nuclear))
    1e-5))

  ;; 14-Probabilistic-Reasoning/ex_20
  "As in the community answer: y does not appear in the posterior"
  ((list (ch14-p (enumeration-ask 'temp '((a . t) (fa . nil) (fg . nil)) (ch14-nuclear-net 19/20 2/5)))
	 (ch14-p (enumeration-ask 'temp '((a . t) (fa . nil) (fg . nil)) (ch14-nuclear-net 19/20 9/10))))
   (= (first *) (second *)))
  "ch14-ex20: the CDF sampler and an alias-table sampler match the target"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1420)) t))
  ((setq ch14-target '((a . 0.1d0) (b . 0.25d0) (c . 0.05d0) (d . 0.4d0) (e . 0.2d0))))
  ((ch14-frequencies #'(lambda () (sample-categorical ch14-target))
		     '(a b c d e) 40000)
   (approximately-equal * ch14-target 0.015))
  ((let ((table (ch14-alias-table ch14-target)))
     (ch14-frequencies #'(lambda () (ch14-alias-sample table)) '(a b c d e) 40000))
   (approximately-equal * ch14-target 0.015))
  "Each column of the alias table keeps its mass: the probabilities add up"
  ((let ((table (ch14-alias-table ch14-target)))
     (mapcar #'(lambda (v)
		 (/ (loop for (value p alias) across table
			  sum (+ (if (eq value v) p 0)
				 (if (eq alias v) (- 1 p) 0)))
		    (length table)))
	     '(a b c d e)))
   (approximately-equal * (mapcar #'cdr ch14-target) 1e-9))
  "As in the community answer, for <0.1, 0.4, 0.2, 0.3>: the probabilities"
  "0.4, 1, 0.8, 0.4 and the aliases 3, -, 3, 1"
  ((coerce (ch14-alias-table '((0 . 1/10) (1 . 2/5) (2 . 1/5) (3 . 3/10))) 'list)
   '((0 2/5 3) (1 1 nil) (2 4/5 3) (3 2/5 1)))

  ;; 14-Probabilistic-Reasoning/ex_24
  "ch14-ex24: the third match given A beats B and draws with C sums to one,"
  "and multivalued Gibbs sampling approaches it"
  ((setq ch14-soccer (ch14-soccer-net)))
  ((setq ch14-third (enumeration-ask 'bc '((ab . win) (ac . draw)) ch14-soccer))
   (= (reduce #'+ * :key #'cdr) 1))
  ((> (probability-of 'loss ch14-third) (probability-of 'win ch14-third)) t)
  "Each match CPT sums to one"
  ((every #'(lambda (row) (= (reduce #'+ (cdr row) :key #'cdr) 1)) (ch14-match-cpt)) t)
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1424)) t))
  ((ch14-gibbs-ask 'bc '((ab . win) (ac . draw)) ch14-soccer 20000 400)
   (every #'(lambda (o) (approximately-equal (probability-of o *)
					      (probability-of o ch14-third) 0.03))
	  '(win draw loss)))
  "With the table of P(win | d) of the community answer: the third match"
  "and the mean qualities of the teams"
  ((let ((bn (ch14-answer-soccer-net)) (e '((ab . win) (ac . draw))))
     (list (mapcar #'(lambda (o) (ch14-round (probability-of o (enumeration-ask 'bc e bn)) 3))
		   '(win draw loss))
	   (mapcar #'(lambda (team)
		       (ch14-round (loop for (q . p) in (enumeration-ask team e bn) sum (* q p)) 2))
		   '(a b c))))
   '((29/100 251/1000 46/100) (194/100 102/100 161/100)))

  ;; 14-Probabilistic-Reasoning/ex_9
  "ch14-ex9: as in the community answer, the car network has 8 Boolean"
  "variables, so 2^8 - 1 = 255 numbers for the joint, against 20 in the"
  "network"
  ((let ((parents '((IcyWeather) (Gas) (Battery IcyWeather) (StarterMotor IcyWeather)
		    (Radio Battery) (Ignition Battery) (Starts Ignition Gas StarterMotor)
		    (Moves Starts))))
     (list (length parents) (- (expt 2 (length parents)) 1)
	   (loop for p in parents sum (expt 2 (length (rest p))))))
   '(8 255 20))

  )

