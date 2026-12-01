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

  ;; 18-Learning-From-Examples/ex_10
  "ch18-ex10: three-input XOR needs a full tree of depth 3 and 8 leaves"
  ((setq ch18-tree (decision-tree-learning *ch18-xor3*)))
  ((ch18-consistent-p *ch18-xor3* ch18-tree #'dtpredict) t)
  ((list (ch18-tree-depth ch18-tree) (ch18-tree-leaves ch18-tree)) '(3 8))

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

  ;; 18-Learning-From-Examples/ex_16
  "ch18-ex16: the decision list is consistent with the eight examples"
  ((setq ch18-dl (decision-list-learning 4 *ch18-ex16*)))
  ((ch18-consistent-p *ch18-ex16* ch18-dl #'dlpredict) t)
  ((every #'(lambda (test) (<= (length (cdr test)) 4)) ch18-dl) t)

  ;; 18-Learning-From-Examples/ex_21
  "ch18-ex21: a perceptron on (x, y, x^2, y^2) separates an off-centre circle"
  ((progn (setf *random-state* (ch18-seeded-state 21))
	  (ch18-perceptron-accuracy (ch18-circle-problem)))
   1.0)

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

  ;; 18-Learning-From-Examples/ex_25
  "ch18-ex25: a perceptron never classifies all of four-input parity"
  ((let ((net (list (list (ch18-unit (make-list 5 :initial-element 0.1) #'ch18-step)))))
     (loop repeat 200 never (ch18-perceptron-epoch net *ch18-parity4*)))
   t)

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
				       (network-output x single) 1e-6)))
   t)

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

  ;; 18-Learning-From-Examples/ex_32
  "ch18-ex32: cross-validation picks the hidden-layer size of least error"
  ((let* ((p *restaurant-boolean-problem*)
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
     (= chosen (+ 1 (position (reduce #'min errors) errors)))))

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
  )
