;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/test-exercises-ch18.lisp

;;;; Tests of the exercises of chapter 18

;;; Data sets from tables of 0/1 values

(defun ch18-problem (names goal rows)
  "A learning problem with the Boolean attributes NAMES and the Boolean
  GOAL; each of the ROWS lists the attribute values, then the goal value."
  (make-learning-problem
   :attributes (mapcar #'(lambda (a) (list a 0 1)) names)
   :goals (list (list goal 0 1))
   :examples (mapcar #'(lambda (row)
			 (cons (cons goal (car (last row)))
			       (mapcar #'cons names (butlast row))))
		     rows)))

(defun ch18-columns->rows (columns)
  "The rows of a table given as a list of columns."
  (apply #'mapcar #'list columns))

(defun ch18-all-inputs (n)
  "All the lists of N bits."
  (if (= n 0)
      (list nil)
    (loop for rest in (ch18-all-inputs (- n 1))
	  nconc (list (cons 0 rest) (cons 1 rest)))))

(defun ch18-entropy (examples goal)
  "The entropy, in bits, of the goal values of EXAMPLES."
  (let ((n (length examples)))
    (- (loop for v in (attribute-values goal)
	     sum (let ((p (/ (count v examples
				    :key #'(lambda (e) (attribute-value goal e)))
			     n)))
		   (if (zerop p) 0 (* p (log p 2))))))))

(defun ch18-gain (attribute examples goal)
  "The information gain of splitting EXAMPLES on ATTRIBUTE."
  (- (ch18-entropy examples goal)
     (loop for v in (attribute-values attribute)
	   sum (let ((subset (remove-if-not
			      #'(lambda (e) (eql (attribute-value attribute e) v))
			      examples)))
		 (if subset
		     (* (/ (length subset) (length examples))
			(ch18-entropy subset goal))
		   0)))))

(defun ch18-consistent-p (problem h predict)
  "Does the hypothesis H predict the goal of every example of PROBLEM?"
  (= 1 (accuracy h predict (learning-problem-examples problem)
		 (learning-problem-goals problem))))

;;; Decision trees: (attribute (value . subtree) ...) or a goal value

(defun ch18-tree-depth (tree)
  (if (atom tree)
      0
    (+ 1 (reduce #'max (mapcar #'(lambda (branch) (ch18-tree-depth (cdr branch)))
			       (cdr tree))))))

(defun ch18-tree-leaves (tree)
  (if (atom tree)
      1
    (sum (cdr tree) #'(lambda (branch) (ch18-tree-leaves (cdr branch))))))

;;; Neural networks built by hand

(defun ch18-unit (weights g)
  "A unit with the WEIGHTS (bias weight first) on as many inputs."
  (make-unit :parents (iota (- (length weights) 1)) :weights (copy-list weights)
	     :g g))

(defun ch18-step (x) (step-function 0 x))

(defun ch18-layer-output (layer inputs g)
  "The outputs of the units of LAYER (lists of weights, bias weight first,
  for the bias input -1) on INPUTS, computed as a matrix product."
  (mapcar #'(lambda (weights)
	      (funcall g (+ (* -1 (first weights))
			    (loop for w in (rest weights) for x in inputs
				  sum (* w x)))))
	  layer))

(defun ch18-seeded-state (seed)
  #+sbcl (sb-ext:seed-random-state seed)
  #-sbcl (progn seed (make-random-state t)))

(defun ch18-binomial (n k)
  "The binomial coefficient C(N, K)."
  (let ((c 1))
    (loop for i from 1 to k
	  do (setf c (/ (* c (+ (- n k) i)) i)))
    c))

(defun ch18-round-output (attributes goals)
  "The performance element of a network with 0/1 goals."
  #'(lambda (h e) (mapcar #'round (nn-output h e attributes goals))))

;;; Separability of a data set, checked by a hard-margin SVM

(defun ch18-svm-separates-p (problem)
  (let* ((attributes (learning-problem-attributes problem))
	 (goal (first (learning-problem-goals problem)))
	 (examples (learning-problem-examples problem))
	 (xs (mapcar #'(lambda (e) (code-unclassified-example e attributes nil))
		     examples))
	 (ys (mapcar #'(lambda (e) (if (eql (attribute-value goal e) 1) 1 -1))
		     examples))
	 (svm (svm-learning xs ys :c 1000.0)))
    (every #'(lambda (x y) (= (svm-predict svm x) y)) xs ys)))

(defun ch18-perceptron-accuracy (problem)
  (let ((attributes (learning-problem-attributes problem))
	(goals (learning-problem-goals problem)))
    (accuracy (perceptron-learning problem)
	      #'(lambda (h e) (nn-output h e attributes goals))
	      (learning-problem-examples problem) goals)))

;;; The data of the exercises

(defparameter *ch18-ex8*
  (ch18-problem '(a1 a2 a3) 'y
		'((1 0 0 0) (1 0 1 0) (0 1 0 0) (1 1 1 1) (1 1 0 1))))

(defparameter *ch18-ex16*
  (ch18-problem '(a1 a2 a3 a4) 'y
		'((1 0 0 0 1) (1 0 1 1 1) (0 1 0 0 1) (0 1 1 0 0)
		  (1 1 0 1 1) (0 1 0 1 0) (0 0 1 1 1) (0 0 1 0 0))))

(defparameter *ch18-ex27*
  (ch18-problem '(i1 i2 i3 i4 i5 i6) 'tt
		(ch18-columns->rows
		 '((1 1 1 1 1 1 1 0 0 0 0 0 0 0)
		   (0 0 0 1 1 0 0 1 1 0 1 0 1 1)
		   (1 1 1 0 1 0 0 1 1 0 0 0 1 1)
		   (0 1 0 0 1 0 0 1 0 1 1 1 0 1)
		   (0 0 1 1 0 1 1 0 1 1 0 0 1 0)
		   (0 0 0 1 0 1 0 1 1 0 1 1 1 0)
		   (1 1 1 1 1 1 0 1 0 0 0 0 0 0)))))

(defparameter *ch18-xor3*
  (ch18-problem '(a1 a2 a3) 'y
		(mapcar #'(lambda (x) (append x (list (mod (sum x) 2))))
			(ch18-all-inputs 3))))

(defparameter *ch18-parity4*
  (mapcar #'(lambda (x) (cons x (mod (sum x) 2))) (ch18-all-inputs 4))
  "The 16 examples (inputs . parity) of four-input parity.")

(defparameter *ch18-xor-weights*
  '(((0.5 1 1) (1.5 1 1))		; OR and AND of the two inputs
    ((0.5 1 -1)))			; OR and not AND
  "A two-layer threshold network for XOR, as lists of weights per layer.")

(defun ch18-perceptron-epoch (network examples)
  "One epoch of perceptron updates on the (inputs . target) EXAMPLES; true
  if every example was classified correctly."
  (let ((all-correct t))
    (dolist (e examples all-correct)
      (let ((predicted (network-output (car e) network)))
	(unless (equal predicted (list (cdr e)))
	  (setf all-correct nil))
	(perceptron-update network (car e) predicted (list (cdr e)))))))

(defun ch18-circle-problem ()
  "The points of the grid [-3,3]^2 away from the circle of radius 2 around
  (1,0), labelled 1 inside, mapped to the features x, y, x^2, y^2."
  (make-learning-problem
   :attributes '((x) (y) (xx) (yy))
   :goals '((inside 0 1))
   :examples (loop for x from -3 to 3
		   nconc (loop for y from -3 to 3
			       for d = (+ (square (- x 1)) (square y))
			       when (>= (abs (- d 4)) 3/2)
				 collect (list (cons 'inside (if (< d 4) 1 0))
					       (cons 'x x) (cons 'y y)
					       (cons 'xx (* x x)) (cons 'yy (* y y)))))))

(defun ch18-plurality-learner (size examples)
  "The plurality learner: it predicts the most common goal value."
  (declare (ignore size))
  (majority examples '(y 0 1)))

(defparameter *ch18-balanced*
  (loop for i from 0 below 200
	collect (list (cons 'y (if (< i 100) 1 0)) (cons 'id i)))
  "100 positive and 100 negative examples.")

(defun ch18-network-learner (attributes goals)
  "A learner of a network with SIZE hidden units, with a fixed seed for
  each size, so that its result depends only on the examples."
  #'(lambda (size examples)
      (let ((*random-state* (ch18-seeded-state (+ 100 size))))
	(nn-learning (make-learning-problem :examples examples
					    :attributes attributes :goals goals)
		     (make-connected-nn (list (length attributes) size
					      (length goals)))
		     #'backprop-update :limit 100))))

;;; Tree size, the smallest consistent tree, chi-squared pruning, missing
;;; values and the gain ratio (exercises 18.9 and 18.11 to 18.13)

(defun ch18-tree-forks (tree)
  "The number of tests in a decision tree."
  (if (atom tree)
      0
    (+ 1 (sum (cdr tree) #'(lambda (branch) (ch18-tree-forks (cdr branch)))))))

(defun ch18-minimal-forks (examples attributes goal)
  "The least number of tests of a tree consistent with EXAMPLES, by
  exhaustive search over the attribute to test at each node."
  (if (every #'(lambda (e) (eql (attribute-value goal e)
				(attribute-value goal (first examples))))
	     examples)
      0
    (let ((best nil))
      (dolist (a attributes best)
	(let ((parts (mapcar #'(lambda (v)
				 (remove-if-not #'(lambda (e) (eql (attribute-value a e) v))
						examples))
			     (attribute-values a))))
	  (unless (some #'null parts)
	    (let ((rest (remove a attributes)))
	      (let ((size (+ 1 (sum parts #'(lambda (part)
					     (or (ch18-minimal-forks part rest goal)
						 1000))))))
		(when (or (null best) (< size best))
		  (setf best size))))))))))

(defun ch18-chi-squared (attribute examples goal)
  "The deviation of the split of EXAMPLES on ATTRIBUTE from the class
  proportions of EXAMPLES."
  (let ((n (length examples)))
    (loop for v in (attribute-values attribute)
	  sum (let ((part (remove-if-not #'(lambda (e) (eql (attribute-value attribute e) v))
					 examples)))
		(loop for c in (attribute-values goal)
		      sum (let ((expected (/ (* (count c examples :key #'(lambda (e) (attribute-value goal e)))
						(length part))
					     n)))
			    (if (zerop expected)
				0
			      (/ (square (- (count c part :key #'(lambda (e) (attribute-value goal e)))
					    expected))
				 expected))))))))

(defun ch18-chi2-tree (examples attributes goal top-down &optional (critical 3.841))
  "Decision tree learning with chi-squared pruning: TOP-DOWN refuses a split
  that is not significant; otherwise the full tree is grown and a test
  whose branches are all leaves is cut when it is not significant."
  (if (or (null attributes)
	  (every #'(lambda (e) (eql (attribute-value goal e)
				    (attribute-value goal (first examples))))
		 examples))
      (majority examples goal)
    (let ((a (the-biggest #'(lambda (a) (ch18-gain a examples goal)) attributes)))
      (if (and top-down (< (ch18-chi-squared a examples goal) critical))
	  (majority examples goal)
	(let ((tree (cons a (mapcar #'(lambda (v)
					(let ((part (remove-if-not
						     #'(lambda (e) (eql (attribute-value a e) v))
						     examples)))
					  (cons v (if part
						      (ch18-chi2-tree part (remove a attributes)
								      goal top-down critical)
						    (majority examples goal)))))
				    (attribute-values a)))))
	  (if (and (not top-down)
		   (every #'(lambda (branch) (atom (cdr branch))) (cdr tree))
		   (< (ch18-chi-squared a examples goal) critical))
	      (majority examples goal)
	    tree))))))

(defun ch18-classify-with-missing (tree example examples goal)
  "Class weights, as an alist, for an EXAMPLE whose missing attributes are
  absent: at a test on a missing attribute every branch is followed, weighted
  by the fraction of the training EXAMPLES reaching the node that take it."
  (if (atom tree)
      (list (cons tree 1))
    (let* ((a (car tree))
	   (value (attribute-value a example)))
      (if value
	  (ch18-classify-with-missing
	   (cdr (assoc value (cdr tree))) example
	   (remove-if-not #'(lambda (e) (eql (attribute-value a e) value)) examples) goal)
	(let ((weights nil))
	  (dolist (branch (cdr tree) weights)
	    (let ((reaching (remove-if-not #'(lambda (e) (eql (attribute-value a e) (car branch)))
					   examples)))
	      (when reaching
		(dolist (cw (ch18-classify-with-missing (cdr branch) example reaching goal))
		  (let ((entry (assoc (car cw) weights)))
		    (unless entry
		      (push (setf entry (cons (car cw) 0)) weights))
		    (incf (cdr entry) (* (cdr cw) (/ (length reaching) (length examples))))))))))))))

(defun ch18-gain-ratio (attribute examples goal)
  "The information gain of ATTRIBUTE over its intrinsic information."
  (let* ((n (length examples))
	 (intrinsic (- (loop for v in (attribute-values attribute)
			     sum (let ((p (/ (count v examples
						    :key #'(lambda (e) (attribute-value attribute e)))
					     n)))
				   (if (zerop p) 0 (* p (log p 2))))))))
    (if (zerop intrinsic) 0 (/ (ch18-gain attribute examples goal) intrinsic))))

(defparameter *ch18-ex9*
  (ch18-problem '(a1 a2 a3) 'y
		'((1 0 0 1) (0 0 0 0) (1 0 1 0) (0 0 1 1) (1 1 1 0)))
  "Five examples on which the greedy tree is larger than the smallest one.")

(defparameter *ch18-xor2*
  (ch18-problem '(a b) 'y
		(loop repeat 10
		      nconc (loop for x in (ch18-all-inputs 2)
				  collect (append x (list (mod (sum x) 2)))))))

;;;; Helpers for the values of the community answers

(defun ch18-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

(defun ch18-attribute (name problem)
  (find name (learning-problem-attributes problem) :key #'attribute-name))

(defun ch18-perceptron (xs ys &key (epochs 1000) weights (rate 1) strict)
  "The perceptron rule of the community answers, with a hard threshold
  (output 1 when w.x >= 0, or w.x > 0 if STRICT); each of XS starts with the
  bias input 1.  Return the weights and the training accuracy after each
  epoch, stopping after the first epoch with no error."
  (let ((w (or (copy-list weights) (make-list (length (first xs)) :initial-element 0)))
	(history nil))
    (flet ((out (x) (let ((s (loop for wi in w for xi in x sum (* wi xi))))
		      (if (if strict (> s 0) (>= s 0)) 1 0))))
      (loop repeat epochs
	    do (loop for x in xs for y in ys
		     do (let ((err (- y (out x))))
			  (setf w (mapcar #'(lambda (wi xi) (+ wi (* rate err xi))) w x))))
	       (push (/ (loop for x in xs for y in ys count (= (out x) y)) (length xs)) history)
	    until (= (first history) 1)))
    (values w (reverse history))))

(defun ch18-separable-p (xs ys)
  "Does the perceptron rule find weights that separate XS (bias first) by
  YS within 1000 epochs?  For these few small examples it does exactly when
  they are linearly separable."
  (= 1 (car (last (nth-value 1 (ch18-perceptron xs ys :epochs 1000))))))

(defun ch18-examples-to-contradiction (n)
  "The least m such that m random examples of a random function of N
  Boolean inputs, with independent random labels, contain a contradiction
  with probability at least 1/2."
  (let ((size (expt 2 n)) (dist (list (cons 0 1d0))) (m 0))
    (loop while (< (- 1 (reduce #'+ dist :key #'cdr)) 0.5)
	  do (let ((new nil))
	       (loop for (k . p) in dist
		     do (flet ((add (key q)
				 (let ((entry (assoc key new)))
				   (if entry (incf (cdr entry) q) (push (cons key q) new)))))
			  (add (+ k 1) (* p (/ (- size k) size)))
			  (add k (* p (/ k size) 1/2))))
	       (setf dist new)
	       (incf m)))
    m))

(defun ch18-weighted-gain (attribute examples goal)
  "The information gain of ATTRIBUTE when an example without its value
  counts in every branch, weighted by the frequency of the value among the
  examples that have it."
  (let* ((known (remove-if-not #'(lambda (e) (attribute-value attribute e)) examples))
	 (classes (attribute-values goal))
	 (n (length examples)))
    (flet ((info (counts)
	     (let ((total (reduce #'+ counts)))
	       (- (loop for c in counts
			sum (if (zerop c) 0 (* (/ c total) (log (/ c total) 2))))))))
      (- (info (mapcar #'(lambda (c) (count c examples :key #'(lambda (e) (attribute-value goal e))))
		       classes))
	 (loop for v in (attribute-values attribute)
	       sum (let ((counts
			  (mapcar #'(lambda (c)
				      (loop for e in examples
					    when (eql (attribute-value goal e) c)
					      sum (let ((x (attribute-value attribute e)))
						    (if x
							(if (eql x v) 1 0)
						      (/ (count v known :key #'(lambda (k) (attribute-value attribute k)))
							 (length known))))))
				  classes)))
		     (if (zerop (reduce #'+ counts))
			 0
		       (* (/ (reduce #'+ counts) n) (info counts)))))))))

;;; A decision tree with the attributes written by name and the branches
;;; sorted by value, to compare its structure

(defun ch18-tree-structure (tree)
  (if (atom tree)
      tree
    (cons (attribute-name (car tree))
	  (sort (mapcar #'(lambda (branch) (cons (car branch) (ch18-tree-structure (cdr branch))))
			(copy-list (cdr tree)))
		#'< :key #'car))))

(deftest exercises-ch18
  "Test the exercises of chapter 18"

  ;; 18-Learning-From-Examples/ex_8
  "ch18-ex08: the decision tree is consistent and splits first on the best gain"
  ((setq ch18-tree (decision-tree-learning *ch18-ex8*)))
  ((ch18-consistent-p *ch18-ex8* ch18-tree #'dtpredict) t)
  ((attribute-name (car ch18-tree))
   (eq * (attribute-name
	  (the-biggest #'(lambda (a) (ch18-gain a (learning-problem-examples *ch18-ex8*)
						'(y 0 1)))
		       (learning-problem-attributes *ch18-ex8*)))))
  ((loop for a in (learning-problem-attributes *ch18-ex8*)
	 count (= (ch18-gain a (learning-problem-examples *ch18-ex8*) '(y 0 1))
		  (ch18-gain (car ch18-tree) (learning-problem-examples *ch18-ex8*)
			     '(y 0 1))))
   1)

  "As in the community answer: the gains at the root and at the node"
  "A2 = 1, and y = A1 and A2"
  ((let ((examples (learning-problem-examples *ch18-ex8*)))
     (list (mapcar #'(lambda (a) (ch18-round (ch18-gain a examples '(y 0 1)) 3))
		   (learning-problem-attributes *ch18-ex8*))
	   (let ((below (remove-if-not #'(lambda (e) (eql (attribute-value '(a2 0 1) e) 1)) examples)))
	     (mapcar #'(lambda (a) (ch18-round (ch18-gain a below '(y 0 1)) 3)) '((a1 0 1) (a3 0 1))))))
   '((171/1000 420/1000 20/1000) (918/1000 252/1000)))

  "As in the community answer, y = A1 and A2: the tree splits on A2, then"
  "on A1"
  ((ch18-tree-structure ch18-tree) '(a2 (0 . 0) (1 a1 (0 . 0) (1 . 1))))

  ;; 18-Learning-From-Examples/ex_10
  "ch18-ex10: three-input XOR needs a full tree of depth 3 and 8 leaves"
  ((setq ch18-tree (decision-tree-learning *ch18-xor3*)))
  ((ch18-consistent-p *ch18-xor3* ch18-tree #'dtpredict) t)
  ((list (ch18-tree-depth ch18-tree) (ch18-tree-leaves ch18-tree)) '(3 8))

  "As in the community answer: 7 tests in the tree, 5 once the equal"
  "subtrees are merged into a graph"
  ((labels ((forks (tree) (if (atom tree) nil
			    (cons tree (loop for branch in (cdr tree) append (forks (cdr branch)))))))
     (list (length (forks ch18-tree)) (length (remove-duplicates (forks ch18-tree) :test #'equal))))
   '(7 5))

  ;; 18-Learning-From-Examples/ex_14
  "ch18-ex14: leave-one-out of the plurality learner is always wrong"
  ((loop for i from 0 below 200
	 collect (error-rate (ch18-plurality-learner
			      nil (append (subseq *ch18-balanced* 0 i)
					  (subseq *ch18-balanced* (+ i 1))))
			     #'(lambda (h e) (declare (ignore e)) (list h))
			     (list (nth i *ch18-balanced*)) '((y 0 1))))
   (every #'(lambda (err) (= err 1)) *))
  ((cross-validation #'ch18-plurality-learner nil *ch18-balanced* 200
		     #'(lambda (h e) (declare (ignore e)) (list h)) '((y 0 1)))
   (= * 1))

  "As in the community answer: on each training set of 199 examples the"
  "majority is right 100 times, so the training error is 99/199"
  ((error-rate (ch18-plurality-learner nil (rest *ch18-balanced*))
	       #'(lambda (h e) (declare (ignore e)) (list h))
	       (rest *ch18-balanced*) '((y 0 1)))
   (approximately-equal * 99/199 1e-6))

  ;; 18-Learning-From-Examples/ex_16
  "ch18-ex16: the decision list is consistent with the eight examples"
  ((setq ch18-dl (decision-list-learning 4 *ch18-ex16*)))
  ((ch18-consistent-p *ch18-ex16* ch18-dl #'dlpredict) t)
  ((every #'(lambda (test) (<= (length (cdr test)) 4)) ch18-dl) t)

  "As in the community answer: the decision list built with the"
  "tie-breaking rules of the exercise (the smallest consistent test, then"
  "the one covering most examples, then the lower attributes and values)"
  ((let ((rows '((1 0 0 0 1) (1 0 1 1 1) (0 1 0 0 1) (0 1 1 0 0)
		 (1 1 0 1 1) (0 1 0 1 0) (0 0 1 1 1) (0 0 1 0 0)))
	 (rules nil))
     (loop while rows
	   do (block found
		(loop for size from 1 to 4
		      do (let ((best nil))
			   (dolist (attrs (ch06-subsets '(0 1 2 3) size))
			     (dolist (vals (ch08-tuples '(0 1) size))
			       (let ((matched (remove-if-not #'(lambda (r) (every #'(lambda (a v) (= (nth a r) v))
										 attrs vals))
							     rows)))
				 (when (and matched
					    (= 1 (length (remove-duplicates (mapcar #'(lambda (r) (nth 4 r)) matched)))))
				   (let ((key (list (- (length matched)) attrs vals)))
				     (when (or (null best)
					       (let ((k1 key) (k2 (first best)))
						 (or (< (first k1) (first k2))
						     (and (= (first k1) (first k2))
							  (or (string< (prin1-to-string (second k1)) (prin1-to-string (second k2)))
							      (and (equal (second k1) (second k2))
								   (string< (prin1-to-string (third k1))
									    (prin1-to-string (third k2)))))))))
				       (setf best (list key (mapcar #'list attrs vals) matched))))))))
			   (when best
			     (push (list (second best) (nth 4 (first (third best)))) rules)
			     (setf rows (set-difference rows (third best) :test #'eq))
			     (return-from found))))))
     (reverse rules))
   '((((0 1)) 1) (((2 1) (3 0)) 0) (((1 0)) 1) (((3 0)) 1) (((0 0)) 0)))

  ;; 18-Learning-From-Examples/ex_21
  "ch18-ex21: a perceptron on (x, y, x^2, y^2) separates an off-centre circle"
  ((progn (setf *random-state* (ch18-seeded-state 21))
	  (ch18-perceptron-accuracy (ch18-circle-problem)))
   1.0)

  "As in the community answer: a = 1, b = -0.5, r = 1.5 give w = (a^2 +"
  "b^2 - r^2, -2a, -2b, 1, 1), and the expanded ellipse with the x1 x2"
  "weight 0.8, on a grid of points away from the curves"
  ((loop for i from -30 to 30
	 always (loop for j from -30 to 30
		      always (let* ((x1 (/ i 10)) (x2 (/ j 10))
				    (circle (- (+ (square (- x1 1)) (square (+ x2 1/2))) 9/4))
				    (ellipse (- (+ (* 1/2 (square (- x1 1/2))) (* 2 (square (- x2 1/5)))
						   (* 4/5 x1 x2))
						2)))
			       (and (= (+ -1 (* -2 x1) x2 (* x1 x1) (* x2 x2)) circle)
				    (= (+ -1795/1000 (* -1/2 x1) (* -4/5 x2) (* 1/2 x1 x1) (* 2 x2 x2)
					  (* 4/5 x1 x2))
				       ellipse)))))
   t)

  ;; 18-Learning-From-Examples/ex_22
  "ch18-ex22: XOR mapped to (x1, x1 x2) is linearly separable by an SVM"
  ((setq ch18-xs (mapcar #'(lambda (x) (list (first x) (* (first x) (second x))))
			 '((1 1) (1 -1) (-1 1) (-1 -1)))
	 ch18-ys (mapcar #'(lambda (x) (if (/= (first x) (second x)) 1 -1))
			 '((1 1) (1 -1) (-1 1) (-1 -1)))
	 ch18-svm (svm-learning ch18-xs ch18-ys :c 10.0)))
  ((mapcar #'(lambda (x) (svm-predict ch18-svm x)) ch18-xs) (equal * ch18-ys))
  "The margin 1/|w| is the distance of every support vector to the separator."
  ((let* ((w (svm-weights ch18-svm))
	  (norm (sqrt (dot-product w w))))
     (mapcar #'(lambda (x) (- (/ (abs (+ (dot-product w x) (svm-b ch18-svm))) norm)
			      (/ 1 norm)))
	     (support-vectors ch18-svm)))
   (and * (every #'(lambda (d) (< (abs d) 1e-3)) *)))
  "As in the community answer: the separator is x1 x2 = 0, w = (0, -1) and"
  "b = 0, with margin 1, and all four points lie on the margin, so all are"
  "support vectors (which of them get a nonzero alpha depends on the solver:"
  "here two)"
  ((let ((w (svm-weights ch18-svm)))
     (list w (svm-b ch18-svm) (/ 1 (sqrt (dot-product w w)))
	   (mapcar #'(lambda (x) (abs (+ (dot-product w x) (svm-b ch18-svm)))) ch18-xs)))
   (and (approximately-equal (first *) '(0 -1) 1e-3) (< (abs (second *)) 1e-3)
	(approximately-equal (third *) 1 1e-3) (approximately-equal (fourth *) '(1 1 1 1) 1e-3)))

  ;; 18-Learning-From-Examples/ex_23
  "ch18-ex23: a majority of K independent hypotheses errs as the binomial tail"
  ((progn
     (setf *random-state* (ch18-seeded-state 23))
     (loop for (k epsilon) in '((5 0.1) (5 0.2) (11 0.3))
	   always (let* ((tail (loop for j from (ceiling (+ k 1) 2) to k
				     sum (* (ch18-binomial k j) (expt epsilon j)
					    (expt (- 1 epsilon) (- k j)))))
			 (trials 20000)
			 (wrong (loop repeat trials
				      count (> (loop repeat k count (< (random 1.0) epsilon))
					       (/ k 2)))))
		    (< (abs (- (/ wrong trials) tail)) 0.015))))
   t)

  "As in the community answer (for even K a tie is broken by a fair coin)"
  ((loop for k in '(5 10 20)
	 collect (loop for eps in '(1/10 1/5 2/5)
		       collect (ch18-round (+ (loop for i from 0 to k when (> (* 2 i) k)
						    sum (* (ch18-binomial k i) (expt eps i) (expt (- 1 eps) (- k i))))
					      (if (evenp k)
						  (* 1/2 (ch18-binomial k (/ k 2)) (expt eps (/ k 2))
						     (expt (- 1 eps) (/ k 2)))
						0))
					   6)))
   '((856/100000 5792/100000 31744/100000) (891/1000000 19581/1000000 266568/1000000)
     (4/1000000 1579/1000000 186092/1000000)))

  ;; 18-Learning-From-Examples/ex_24
  "ch18-ex24: a two-layer threshold network computes XOR; back-propagation"
  "learns it from one of a few seeds"
  ((setq ch18-xor-net (mapcar #'(lambda (layer)
				  (mapcar #'(lambda (w) (ch18-unit w #'ch18-step)) layer))
			      *ch18-xor-weights*)))
  ((mapcar #'(lambda (x) (first (network-output x ch18-xor-net))) '((0 0) (0 1) (1 0) (1 1)))
   '(0 1 1 0))
  ((loop for seed from 1 to 10
	 thereis (let* ((*random-state* (ch18-seeded-state seed))
			(p *xor-boolean-problem*)
			(a (learning-problem-attributes p))
			(g (learning-problem-goals p))
			(net (nn-learning p (make-connected-nn '(2 4 1)) #'backprop-update
					  :limit 4000)))
		   (every #'(lambda (e)
			      (equal (funcall (ch18-round-output a g) net e)
				     (list (attribute-value (first g) e))))
			  (learning-problem-examples p))))
   t)

  "As in the community answer: the hidden units compute OR and AND"
  ((loop for (a b) in '((0 0) (0 1) (1 0) (1 1))
	 always (equal (ch18-layer-output '((0.5 1 1) (1.5 1 1)) (list a b) #'ch18-step)
		       (list (logior a b) (logand a b))))
   t)

  ;; 18-Learning-From-Examples/ex_25
  "ch18-ex25: a perceptron never classifies all of four-input parity"
  ((let ((net (list (list (ch18-unit (make-list 5 :initial-element 0.1) #'ch18-step)))))
     (loop repeat 200 never (ch18-perceptron-epoch net *ch18-parity4*)))
   t)

  "As in the community answer, with the threshold rule w.x >= 0 and the"
  "weights 0.1: from the second epoch on the weights come back to the same"
  "vector, right on half of the examples"
  ((let ((xs (loop for a in '(0 1)
		   nconc (loop for b in '(0 1)
			       nconc (loop for c in '(0 1)
					   nconc (loop for d in '(0 1) collect (list 1 a b c d)))))))
     (multiple-value-bind (w history)
	 (ch18-perceptron xs (mapcar #'(lambda (x) (mod (sum (rest x)) 2)) xs)
			  :epochs 500 :weights '(0.1d0 0.1d0 0.1d0 0.1d0 0.1d0))
       (list (length history) (remove-duplicates history) w)))
   (and (= (first *) 500) (equal (second *) '(1/2))
	(approximately-equal (third *) '(0.1d0 -0.9d0 0.1d0 0.1d0 0.1d0) 1d-9)))

  ;; 18-Learning-From-Examples/ex_27
  "ch18-ex27: the tree is consistent, and the perceptron is exact iff the"
  "data are linearly separable"
  ((ch18-consistent-p *ch18-ex27* (decision-tree-learning *ch18-ex27*) #'dtpredict) t)
  ((progn (setf *random-state* (ch18-seeded-state 27))
	  (list (= 1 (ch18-perceptron-accuracy *ch18-ex27*))
		(ch18-svm-separates-p *ch18-ex27*)))
   (eq (first *) (second *)))
  ((list (= 1 (ch18-perceptron-accuracy *xor-boolean-problem*))
	 (ch18-svm-separates-p *xor-boolean-problem*))
   '(nil nil))

  "As in the community answer: output 1 when w.x > 0 and zero initial"
  "weights, 3 epochs with rate 1, the last one error-free; and the gains"
  "at the root.  From zero weights the rate only scales the weights, so"
  "rate 0.1 gives the same 3 epochs and a tenth of the weights; the 9"
  "epochs and the other weights of the answer come from rounding errors"
  "that make w.x a tiny nonzero number where it is 0"
  ((let* ((rows (ch18-columns->rows '((1 1 1 1 1 1 1 0 0 0 0 0 0 0) (0 0 0 1 1 0 0 1 1 0 1 0 1 1)
				      (1 1 1 0 1 0 0 1 1 0 0 0 1 1) (0 1 0 0 1 0 0 1 0 1 1 1 0 1)
				      (0 0 1 1 0 1 1 0 1 1 0 0 1 0) (0 0 0 1 0 1 0 1 1 0 1 1 1 0)
				      (1 1 1 1 1 1 0 1 0 0 0 0 0 0))))
	  (xs (mapcar #'(lambda (r) (cons 1 (butlast r))) rows))
	  (ys (mapcar #'(lambda (r) (car (last r))) rows)))
     (list (multiple-value-list (ch18-perceptron xs ys :strict t))
	   (multiple-value-list (ch18-perceptron xs ys :strict t :rate 1/10))))
   (and (equal (first (first *)) '(0 2 0 1 -1 -2 1)) (= (length (second (first *))) 3)
	(equal (first (second *)) '(0 1/5 0 1/10 -1/10 -1/5 1/10))
	(= (length (second (second *))) 3)))
  ((mapcar #'(lambda (a) (ch18-round (ch18-gain a (learning-problem-examples *ch18-ex27*) '(tt 0 1)) 3))
	   (learning-problem-attributes *ch18-ex27*))
   '(408/1000 15/1000 61/1000 15/1000 15/1000 15/1000))

  ;; 18-Learning-From-Examples/ex_29
  "ch18-ex29: two layers of linear units equal one layer with the product matrix"
  ((progn
     (setf *random-state* (ch18-seeded-state 29))
     (setq ch18-linear (make-connected-nn '(3 2 2) nil #'identity)))
   (= (length *) 2))
  ((let* ((w1 (mapcar #'unit-weights (first ch18-linear)))
	  (w2 (mapcar #'unit-weights (second ch18-linear)))
	  ;; out_k = sum_i v_ki (w_i . x - b_i) - c_k: one unit per output
	  (single (list (mapcar #'(lambda (v)
				    (ch18-unit
				     (cons (+ (first v)
					      (loop for vi in (rest v) for w in w1
						    sum (* vi (first w))))
					   (loop for j from 1 to 3
						 collect (loop for vi in (rest v)
							       for w in w1
							       sum (* vi (nth j w)))))
				     #'identity))
				w2))))
     (loop for x in '((0 0 0) (1 0 0) (0 1 0) (0 0 1) (1 -2 3) (0.5 0.25 -1))
	   always (approximately-equal (network-output x ch18-linear)
				       (network-output x single) 1e-4)))
   t)

  "As in the community answer: n = 10 inputs and outputs and h = 2 hidden"
  "units need 2 n h = 40 weights (without biases) against the 100 of the"
  "matrix, of rank at most 2"
  ((list (+ (* 10 2) (* 2 10)) (* 10 10)) '(40 100))

  ;; 18-Learning-From-Examples/ex_30
  "ch18-ex30: the forward pass equals the matrix computation"
  ((progn
     (setf *random-state* (ch18-seeded-state 30))
     (setq ch18-net (make-connected-nn '(3 2 1)))
     (loop for x in '((0 0 0) (1 0 1) (0.5 -1 2))
	   always (approximately-equal
		   (network-output x ch18-net)
		   (ch18-layer-output (mapcar #'unit-weights (second ch18-net))
				      (ch18-layer-output (mapcar #'unit-weights
								 (first ch18-net))
							 x #'sigmoid)
				      #'sigmoid)
		   1e-9)))
   t)

  "As in the community answer: the output 0.5941 for the input (1, 1), and"
  "0.5 for (1, 0)"
  ((flet ((out (x1 x2)
	    (sigmoid (- (sigmoid (+ x1 x2)) (sigmoid (- x1 x2))))))
     (list (out 1 1) (out 1 0)))
   (and (approximately-equal (first *) 0.5941 1e-4) (= (second *) 0.5)))

  ;; 18-Learning-From-Examples/ex_31
  "ch18-ex31: 80 positive and 20 negative labels of one input give output 0.8"
  ((let* ((*random-state* (ch18-seeded-state 31))
	  (p (make-learning-problem
	      :attributes '((x 1)) :goals '((y 1 0))
	      :examples (loop for i from 0 below 100
			      collect (list (cons 'y (if (= (mod i 5) 4) 0 1))
					    (cons 'x 1)))))
	  (net (nn-learning p (make-connected-nn '(1 1)) #'backprop-update :limit 300)))
     (first (network-output '(1) net)))
   (< (abs (- * 0.8)) 0.05))

  "As in the community answer: E(o) = 80 (1 - o)^2 + 20 o^2 has its"
  "minimum at o = 0.8"
  ((the-biggest #'(lambda (o) (- (+ (* 80 (square (- 1 o))) (* 20 o o))))
		(loop for i from 0 to 1000 collect (/ i 1000)))
   4/5)

  ;; 18-Learning-From-Examples/ex_32
  "ch18-ex32: cross-validation picks the hidden-layer size of least error"
  ((let* ((p *restaurant-real12-problem*)
	  (a (learning-problem-attributes p))
	  (g (learning-problem-goals p))
	  (learner (ch18-network-learner a g))
	  (predict (ch18-round-output a g))
	  (examples (learning-problem-examples p))
	  (state (ch18-seeded-state 32))
	  (chosen (third (multiple-value-list
			  (let ((*random-state* (make-random-state state)))
			    (model-selection learner examples 3 predict g
					     :max-size 4 :patience 4)))))
	  (training (nthcdr (round (* 1/4 (length examples)))
			    (let ((*random-state* (make-random-state state)))
			      (shuffle-list examples))))
	  (errors (loop for size from 1 to 4
			collect (cross-validation learner size training 3 predict g))))
     (list chosen errors))
   (destructuring-bind (chosen errors) *
     (and (= chosen (+ 1 (position (reduce #'min errors) errors)))
	  ;; the values of the SBCL generator with these seeds; the book
	  ;; fixes no outcome
	  #+sbcl (= chosen 3)
	  #+sbcl (approximately-equal errors '(2/3 2/3 5/9 2/3) 1e-6))))

  ;; 18-Learning-From-Examples/ex_33
  "ch18-ex33: the perceptron separates every labelling of three points, not XOR"
  ((progn
     (setf *random-state* (ch18-seeded-state 33))
     (loop for labels in (ch18-all-inputs 3)
	   always (= 1 (ch18-perceptron-accuracy
			(ch18-problem '(x1 x2) 'c
				      (mapcar #'(lambda (point label)
						  (append point (list label)))
					      '((0 0) (1 0) (0 1)) labels))))))
   t)
  ((ch18-perceptron-accuracy *xor-boolean-problem*) (< * 1))

  "As in the community answer: 4 non-coplanar points in space are always"
  "separable, while the bipyramid with the apexes positive and the middle"
  "triangle negative is not, nor a point inside the triangle of three"
  "others with a different label"
  ((list (every #'(lambda (labels)
		    (ch18-separable-p '((1 0 0 0) (1 1 0 0) (1 0 1 0) (1 0 0 1)) labels))
		(ch18-all-inputs 4))
	 (ch18-separable-p '((1 0 0 1) (1 0 0 -1) (1 1 0 0) (1 -1 1 0) (1 -1 -1 0)) '(1 1 0 0 0))
	 (ch18-separable-p '((1 0 0) (1 3 0) (1 0 3) (1 1 1)) '(0 0 0 1)))
   '(t nil nil))

  ;; 18-Learning-From-Examples/ex_9
  "ch18-ex09: the greedy tree has more tests than the smallest consistent tree"
  ((setq ch18-tree (decision-tree-learning *ch18-ex9*)))
  ((ch18-consistent-p *ch18-ex9* ch18-tree #'dtpredict) t)
  ((list (ch18-tree-forks ch18-tree)
	 (ch18-minimal-forks (learning-problem-examples *ch18-ex9*)
			     (learning-problem-attributes *ch18-ex9*) '(y 0 1)))
   (> (first *) (second *)))

  "As in the community answer: y = A1 xor A2 with A3 agreeing with y on 6"
  "of the 8 examples: the gains (0, 0, 0.1887), and 3 tests (A1, then A2)"
  "in the smallest tree"
  ((let ((p (ch18-problem '(a1 a2 a3) 'y '((0 1 1 1) (0 1 1 1) (1 0 1 1) (1 0 0 1)
					  (0 0 0 0) (0 0 0 0) (1 1 0 0) (1 1 1 0)))))
     (list (mapcar #'(lambda (a) (ch18-round (ch18-gain a (learning-problem-examples p) '(y 0 1)) 4))
		   (learning-problem-attributes p))
	   (ch18-minimal-forks (learning-problem-examples p) (learning-problem-attributes p) '(y 0 1))))
   '((0 0 1887/10000) 3))
  "and, as in the community answer, the greedy tree splits on A3, then on"
  "A1 in both branches, with 6 leaves at depth 3"
  ((ch18-tree-structure
    (decision-tree-learning (ch18-problem '(a1 a2 a3) 'y '((0 1 1 1) (0 1 1 1) (1 0 1 1) (1 0 0 1)
							   (0 0 0 0) (0 0 0 0) (1 1 0 0) (1 1 1 0)))))
   '(a3 (0 a1 (0 . 0) (1 a2 (0 . 1) (1 . 0))) (1 a1 (0 . 1) (1 a2 (0 . 1) (1 . 0)))))

  ;; 18-Learning-From-Examples/ex_11
  "ch18-ex11: on XOR, chi-squared pruning removes the split top-down only"
  ((mapcar #'(lambda (a) (ch18-gain a (learning-problem-examples *ch18-xor2*) '(y 0 1)))
	   (learning-problem-attributes *ch18-xor2*))
   (every #'zerop *))
  ((ch18-chi2-tree (learning-problem-examples *ch18-xor2*)
		   (learning-problem-attributes *ch18-xor2*) '(y 0 1) t)
   (atom *))
  ((setq ch18-tree (ch18-chi2-tree (learning-problem-examples *ch18-xor2*)
				   (learning-problem-attributes *ch18-xor2*) '(y 0 1) nil)))
  ((ch18-tree-depth ch18-tree) 2)
  ((ch18-consistent-p *ch18-xor2* ch18-tree #'dtpredict) t)

  "As in the community answer: Delta = 0 at the root, Delta = 20 at each"
  "node below it"
  ((let ((examples (learning-problem-examples *ch18-xor2*)))
     (list (ch18-chi-squared '(a 0 1) examples '(y 0 1)) (ch18-chi-squared '(b 0 1) examples '(y 0 1))
	   (loop for v in '(0 1)
		 collect (ch18-chi-squared '(b 0 1)
					   (remove-if-not #'(lambda (e) (eql (attribute-value '(a 0 1) e) v))
							  examples)
					   '(y 0 1)))))
   '(0 0 (20 20)))

  ;; 18-Learning-From-Examples/ex_12
  "ch18-ex12: classification with missing values gives class weights summing to 1"
  ((setq ch18-tree (decision-tree-learning *restaurant-multivalued-problem*)
	 ch18-restaurant (learning-problem-examples *restaurant-multivalued-problem*)))
  ((every #'(lambda (e)
	      (equal (ch18-classify-with-missing ch18-tree e ch18-restaurant '(willwait yes no))
		     (list (cons (first (dtpredict ch18-tree e)) 1))))
	  ch18-restaurant)
   t)
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 12))
	  (every #'(lambda (e)
		     (let* ((missing (sample-without-replacement
				      3 (mapcar #'attribute-name
						(learning-problem-attributes
						 *restaurant-multivalued-problem*))))
			    (damaged (remove-if #'(lambda (pair) (member (car pair) missing))
						e))
			    (weights (ch18-classify-with-missing ch18-tree damaged ch18-restaurant
								 '(willwait yes no))))
		       (and weights (= 1 (sum weights #'cdr)))))
		 ch18-restaurant))
   t)

  "X1 with Patrons missing is Yes with weight 4/12 from the Some branch, as"
  "in the community answer, and here 6/12 more from the Full branch, where"
  "this tree, like the one of Figure 18.6, says Yes for a hungry customer"
  "of a French restaurant (the answer's tree says No); and the gain of"
  "Patrons with and without the value of X1, as in the answer"
  ((let* ((patrons (ch18-attribute 'patrons *restaurant-multivalued-problem*))
	  (x1 (first ch18-restaurant))
	  (damaged (cons (remove 'patrons x1 :key #'car) (rest ch18-restaurant))))
     (list (ch18-classify-with-missing ch18-tree (remove 'patrons x1 :key #'car) ch18-restaurant
				       '(willwait yes no))
	   (ch18-gain patrons ch18-restaurant '(willwait yes no))
	   (ch18-weighted-gain patrons damaged '(willwait yes no))))
   (and (= (cdr (assoc 'yes (first *))) 5/6) (= (cdr (assoc 'no (first *))) 1/6)
	(approximately-equal (second *) 0.5409 1e-4)
	(approximately-equal (third *) 0.3989 1e-4)))

  ;; 18-Learning-From-Examples/ex_13
  "ch18-ex13: a unique identifier wins the root by gain, not by gain ratio"
  ((setq ch18-ids (loop for e in ch18-restaurant for i from 0
			collect (append e (list (cons 'id i))))
	 ch18-id-attributes (cons (cons 'id (loop for i from 0 below (length ch18-restaurant)
						  collect i))
				  (learning-problem-attributes *restaurant-multivalued-problem*))))
  ((attribute-name (car (dtl ch18-ids ch18-id-attributes '(willwait yes no)))) 'id)
  ((attribute-name (the-biggest #'(lambda (a) (ch18-gain-ratio a ch18-ids '(willwait yes no)))
				ch18-id-attributes))
   (not (eq * 'id)))
  "As in the community answer: the ID has gain 1 but ratio 1/log2(12), and"
  "Patrons has the ratio 0.3707"
  ((list (ch18-gain-ratio (first ch18-id-attributes) ch18-ids '(willwait yes no))
	 (ch18-gain-ratio (ch18-attribute 'patrons *restaurant-multivalued-problem*) ch18-ids
			  '(willwait yes no)))
   (and (approximately-equal (first *) (/ 1 (log 12 2)) 1e-6)
	(approximately-equal (second *) 0.3707 1e-4)))

  ;; 18-Learning-From-Examples/ex_15
  "ch18-ex15: as in the community answer, the examples after which a"
  "contradiction has probability 1/2, and the approximation sqrt(2^(n+2)"
  "ln 2)"
  ((mapcar #'ch18-examples-to-contradiction '(4 6 8 10 12 16 20))
   '(8 14 28 54 108 427 1706))
  ((mapcar #'(lambda (n) (ch18-round (sqrt (* (expt 2 (+ n 2)) (log 2d0))) 1)) '(4 6 8 10 12 16 20))
   '(67/10 133/10 266/10 533/10 1066/10 4263/10 17051/10))

  ;; 18-Learning-From-Examples/ex_5
  "ch18-ex5: as in the community answer, A has gain 0, so the tree splits"
  "on B or C and has 6 leaves, against 4 for the tree rooted at A"
  ((let* ((p (ch18-problem '(a b c) 'f
			   (loop repeat 4
				 nconc (loop for (a b c) in (ch18-all-inputs 3)
					     collect (list a b c (if (if (= a 1) (= b 1) (= c 1)) 1 0))))))
	  (tree (decision-tree-learning p)))
     (list (ch18-gain (ch18-attribute 'a p) (learning-problem-examples p) '(f 0 1))
	   (attribute-name (car tree)) (ch18-tree-leaves tree) (ch18-consistent-p p tree #'dtpredict)))
   (and (= (first *) 0) (member (second *) '(b c)) (= (third *) 6) (fourth *)))

  ;; 18-Learning-From-Examples/ex_6
  "ch18-ex6: as in the community answer, with p positive and n negative"
  "examples the absolute error is least, min(p, n), at a leaf value 0 or 1,"
  "and the squared error at p / (p + n), where it is pn / (p + n)"
  ((every #'(lambda (pn)
	      (destructuring-bind (p n) pn
		(let ((grid (loop for i from 0 to 1000 collect (/ i 1000))))
		  (and (= (loop for o in grid minimize (+ (* p (- 1 o)) (* n o))) (min p n))
		       (= (the-biggest #'(lambda (o) (- (+ (* p (square (- 1 o))) (* n o o))))
				       (cons (/ p (+ p n)) grid))
			  (/ p (+ p n)))
		       (= (+ (* p (square (- 1 (/ p (+ p n))))) (* n (square (/ p (+ p n)))))
			  (/ (* p n) (+ p n)))))))
	  '((3 1) (1 4) (2 2) (7 3)))
   t)

  ;; 18-Learning-From-Examples/ex_17
  "ch18-ex17: as in the community answer, the tree of A or B has 3 leaves,"
  "and the decision list of two rules (not A and not B: 0; else 1) agrees"
  ((let ((p (ch18-problem '(a b) 'f '((0 0 0) (0 1 1) (1 0 1) (1 1 1)))))
     (list (ch18-tree-leaves (decision-tree-learning p))
	   (every #'(lambda (row) (= (if (and (= (first row) 0) (= (second row) 0)) 0 1) (third row)))
		  '((0 0 0) (0 1 1) (1 0 1) (1 1 1)))))
   '(3 t))

  ;; 18-Learning-From-Examples/ex_19
  "ch18-ex19: as in the community answer, the median 7 minimizes the"
  "absolute loss, 102, and the mean is 143/7, about 20.43"
  ((let ((ys '(7 6 8 4 7 11 100)))
     (list (the-biggest #'(lambda (c) (- (sum ys #'(lambda (y) (abs (- y c)))))) (iota 121))
	   (sum ys #'(lambda (y) (abs (- y 7)))) (sum ys) (ch18-round (/ (sum ys) 7) 2)))
   '(7 102 143 2043/100))

  ;; 18-Learning-From-Examples/ex_20
  "ch18-ex20: the same with the median 8, as in the community answer"
  ((let ((ys '(4 2 8 4 9 11 100)))
     (list (the-biggest #'(lambda (c) (- (sum ys #'(lambda (y) (abs (- y c)))))) (iota 121))
	   (sum ys #'(lambda (y) (abs (- y 8)))) (sum ys) (ch18-round (/ (sum ys) 7) 2)))
   '(8 110 138 1971/100))

  ;; 18-Learning-From-Examples/ex_26
  "ch18-ex26: as in the community answer, 4, 14 and 104 of the Boolean"
  "functions of 1, 2 and 3 inputs are linearly separable"
  ((mapcar #'(lambda (n)
	       (let ((xs (mapcar #'(lambda (bits) (cons 1 bits)) (ch18-all-inputs n))))
		 (count-if #'(lambda (f) (ch18-separable-p xs f)) (ch18-all-inputs (expt 2 n)))))
	   '(1 2 3))
   '(4 14 104))

  ;; 18-Learning-From-Examples/ex_28
  "ch18-ex28: as in the community answer, d log p / dw_i = (1 - p) x_i and"
  "d log (1 - p) / dw_i = -p x_i for p = g(w.x), checked numerically"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1828))
	  (loop repeat 20
		always (let ((w (loop repeat 4 collect (- (random 2d0) 1)))
			     (x (cons 1d0 (loop repeat 3 collect (- (random 2d0) 1))))
			     (h 1d-6))
			 (flet ((p (w) (/ 1 (+ 1 (exp (- (loop for wi in w for xi in x sum (* wi xi))))))))
			   (loop for i below 4
				 always (let ((plus (copy-list w)) (minus (copy-list w)))
					  (incf (nth i plus) h) (decf (nth i minus) h)
					  (and (approximately-equal
						(/ (- (log (p plus)) (log (p minus))) (* 2 h))
						(* (- 1 (p w)) (nth i x)) 1d-5)
					       (approximately-equal
						(/ (- (log (- 1 (p plus))) (log (- 1 (p minus)))) (* 2 h))
						(- (* (p w) (nth i x))) 1d-5))))))))
   t)
  )
