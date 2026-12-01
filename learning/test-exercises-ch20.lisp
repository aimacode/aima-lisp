;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/test-exercises-ch20.lisp

;;;; Tests of the exercises of chapter 20

(defun ch20-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed)

;;; Bayesian learning over the five candy hypotheses of Section 20.1

(defparameter *ch20-priors* '(1/10 1/5 2/5 1/5 1/10))
(defparameter *ch20-lime-fractions* '(0 1/4 1/2 3/4 1))

(defun ch20-candies (fraction n)
  "N candies drawn from a bag with the lime FRACTION: T for lime."
  (loop repeat n collect (< (random 1.0d0) fraction)))

(defun ch20-likelihoods (data)
  "P(data | h_i) for each hypothesis, exactly."
  (mapcar #'(lambda (f)
	      (let ((p 1))
		(dolist (lime data p)
		  (setf p (* p (if lime f (- 1 f)))))))
	  *ch20-lime-fractions*))

(defun ch20-posterior (data)
  (let* ((joint (mapcar #'* *ch20-priors* (ch20-likelihoods data)))
	 (total (sum joint)))
    (mapcar #'(lambda (p) (/ p total)) joint)))

(defun ch20-bayes-prediction (data)
  "P(next candy is lime | data), averaging over the hypotheses."
  (sum (mapcar #'* (ch20-posterior data) *ch20-lime-fractions*)))

(defun ch20-map-prediction (data)
  (nth (position (reduce #'max (ch20-posterior data)) (ch20-posterior data))
       *ch20-lime-fractions*))

(defun ch20-ml-prediction (data)
  (let ((likelihoods (ch20-likelihoods data)))
    (nth (position (reduce #'max likelihoods) likelihoods) *ch20-lime-fractions*)))

;;; Least squares by the normal equations, for two attributes

(defun ch20-gaussian (sd)
  "A sample of N(0, SD^2), by the Box-Muller transform."
  (* sd (sqrt (* -2 (log (- 1 (random 1.0d0))))) (cos (* 2 pi (random 1.0d0)))))

(defun ch20-determinant (m)
  (destructuring-bind ((a b c) (d e f) (g h i)) m
    (- (+ (* a e i) (* b f g) (* c d h)) (* c e g) (* b d i) (* a f h))))

(defun ch20-normal-equations (rows ys)
  "The weights w minimizing |X w - y|^2, for the ROWS (1 a b) of X, by
  Cramer's rule on X^T X w = X^T y."
  (let* ((xtx (loop for i below 3
		    collect (loop for j below 3
				  collect (loop for r in rows sum (* (nth i r) (nth j r))))))
	 (xty (loop for i below 3 collect (loop for r in rows for y in ys
						 sum (* (nth i r) y))))
	 (d (ch20-determinant xtx)))
    (loop for k below 3
	  collect (/ (ch20-determinant
		      (mapcar #'(lambda (row yi)
				  (loop for j below 3 for x in row
					collect (if (= j k) yi x)))
			      xtx xty))
		     d))))

;;; Naive Bayes posteriors

(defun ch20-nb-posterior (h e class)
  "P(class | e) under the naive Bayes hypothesis H, normalized over the
  classes of H."
  (flet ((joint (c)
	   (* (cdr (assoc c (nb-hypothesis-priors h)))
	      (reduce #'* (mapcar #'(lambda (attribute-model)
				      (cdr (assoc (cdr (assoc (car attribute-model) e))
						  (cdr attribute-model))))
				  (cdr (assoc c (nb-hypothesis-models h))))))))
    (/ (joint class)
       (sum (mapcar #'car (nb-hypothesis-priors h)) #'joint))))

;;; The candy data of Section 20.3.2, and their log likelihood

(defparameter *ch20-candy-data*
  (loop for (x n) in '(((1 1 1) 273) ((1 1 0) 93) ((1 0 1) 104) ((1 0 0) 90)
		       ((0 1 1) 79) ((0 1 0) 100) ((0 0 1) 94) ((0 0 0) 167))
	nconc (make-list n :initial-element x)))

(defun ch20-log-likelihood (weights theta data)
  (sum data #'(lambda (x)
		(log (sum (mapcar #'(lambda (w theta-i) (* w (feature-likelihood theta-i x)))
				  weights theta))))))

;;; Naive Bayes as the weak learner of AdaBoost, through weighted replication

(defun ch20-weighted-naive-bayes (examples weights attributes goal)
  "Naive Bayes trained on as many examples as given, replicated in
  proportion to their WEIGHTS."
  (naive-bayes-learning
   (make-learning-problem :examples (weighted-replicate examples weights (length examples))
			  :attributes attributes :goals (list goal))))

;;;; Helpers for the values of the community answers

(defun ch20-candy-value (n &optional (prior '((0 . 1/10) (1/4 . 1/5) (1/2 . 2/5) (3/4 . 1/5) (1 . 1/10))))
  "The expected utility to Ann of the optimal stopping policy for a bag of
  N candies: unwrapped, a cherry is worth 2 and a lime 1 to her; sold
  unopened, a cherry is worth 1 and a lime 4."
  (let ((memo (make-hash-table :test #'equal)))
    (labels ((v (cherries limes)
	       (let ((key (list cherries limes)))
		 (or (gethash key memo)
		     (setf (gethash key memo)
			   (let ((left (- n cherries limes)))
			     (if (= left 0)
				 0
			       (let* ((post (normalize-distribution
					     (mapcar #'(lambda (h)
							 (cons (car h) (* (cdr h) (expt (car h) limes)
									  (expt (- 1 (car h)) cherries))))
						     prior)))
				      (p-lime (loop for (f . p) in post sum (* f p)))
				      (sell (* left (+ 1 (* 3 p-lime))))
				      (unwrap (+ (if (> p-lime 0) (* p-lime (+ 1 (v cherries (+ limes 1)))) 0)
						 (if (< p-lime 1) (* (- 1 p-lime) (+ 2 (v (+ cherries 1) limes))) 0))))
				 (max sell unwrap)))))))))
      (v 0 0))))

(defun ch20-log-gamma (x)
  "The logarithm of the gamma function, by the Lanczos approximation."
  (if (< x 0.5d0)
      (- (log (/ pi (sin (* pi x)))) (ch20-log-gamma (- 1 x)))
    (let* ((g 7)
	   (c '(0.99999999999980993d0 676.5203681218851d0 -1259.1392167224028d0
		771.32342877765313d0 -176.61502916214059d0 12.507343278686905d0
		-0.13857109526572012d0 9.9843695780195716d-6 1.5056327351493116d-7))
	   (x (- x 1))
	   (a (first c))
	   (tt (+ x g 0.5d0)))
      (loop for ci in (rest c) for i from 1 do (incf a (/ ci (+ x i))))
      (+ (* 0.5d0 (log (* 2 pi))) (* (+ x 0.5d0) (log tt)) (- tt) (log a)))))

(deftest exercises-ch20
  "Test the exercises of chapter 20"

  ;; 20-Learning-Probabilistic-Models/ex_1
  "ch20-ex01: the posterior concentrates on the true bag, and the prediction"
  "of lime approaches its lime fraction"
  ((progn
     (ch20-seed 1)
     (setq ch20-samples (mapcar #'(lambda (f) (ch20-candies f 200)) *ch20-lime-fractions*))
     (loop for data in ch20-samples
	   for i from 0
	   collect (float (nth i (ch20-posterior data)))))
   (every #'(lambda (p) (> p 0.99)) *))
  ((loop for data in ch20-samples
	 for f in *ch20-lime-fractions*
	 collect (abs (- (ch20-bayes-prediction data) f)))
   (every #'(lambda (d) (< d 0.01)) *))
  "With no data the prediction is the prior mean, 1/2."
  ((ch20-bayes-prediction nil) 1/2)

  "As in the community answer: the all-cherry data of h1 give"
  "deterministic curves, after 1, 2, 3, 5, 10 and 20 candies"
  ((loop for n in '(1 2 3 5 10 20)
	 always (let ((data (make-list n :initial-element nil)))
		  (approximately-equal
		   (append (ch20-posterior data) (list (ch20-bayes-prediction data)))
		   (cdr (assoc n '((1 0.2 0.3 0.4 0.1 0.0 0.35)
				   (2 0.3077 0.3462 0.3077 0.0385 0.0 0.2692)
				   (3 0.4211 0.3553 0.2105 0.0132 0.0 0.2039)
				   (5 0.6244 0.2963 0.0780 0.0012 0.0 0.1140)
				   (10 0.8956 0.1009 0.0035 0.0 0.0 0.0270)
				   (20 0.9937 0.0063 0.0 0.0 0.0 0.0016))))
		   1e-4)))
   t)

  ;; 20-Learning-Probabilistic-Models/ex_2
  "ch20-ex02: MAP and ML predictions converge to the Bayesian prediction"
  ((loop for data in ch20-samples
	 always (and (< (abs (- (ch20-map-prediction data) (ch20-bayes-prediction data))) 0.01)
		     (< (abs (- (ch20-ml-prediction data) (ch20-bayes-prediction data))) 0.01)))
   t)
  "After a single lime, ML already predicts lime with certainty."
  ((ch20-ml-prediction '(t)) 1)

  "As in the community answer: on the all-cherry data the ML hypothesis is"
  "h1 from the first candy, while the MAP one is h3, h2 and then h1,"
  "predicting lime with probability 0.5, 0.25, 0, 0"
  ((loop for n from 1 to 4
	 collect (let ((data (make-list n :initial-element nil)))
		   (list (ch20-map-prediction data) (ch20-ml-prediction data))))
   '((1/2 0) (1/4 0) (0 0) (0 0)))

  ;; 20-Learning-Probabilistic-Models/ex_6
  "ch20-ex06: gradient descent reaches the least-squares weights of the"
  "normal equations"
  ((progn
     (ch20-seed 6)
     (setq ch20-points (loop repeat 20 collect (list (random 1.0d0) (random 1.0d0))))
     (setq ch20-ys (mapcar #'(lambda (p) (+ 3 (* 2 (first p)) (- (second p))
					      (ch20-gaussian 0.1d0)))
			   ch20-points))
     (linear-regression-learning
      (make-learning-problem
       :attributes '((a) (b)) :goals '((y))
       :examples (mapcar #'(lambda (p y) (list (cons 'y y) (cons 'a (first p))
					       (cons 'b (second p))))
			 ch20-points ch20-ys))
      :epochs 5000))
   (approximately-equal * (ch20-normal-equations
			   (mapcar #'(lambda (p) (cons 1 p)) ch20-points) ch20-ys)
			1e-3))

  "The closed forms of the community answer for theta_1 and theta_2 give"
  "the least-squares line"
  ((let* ((xs (loop for i from 0 below 20 collect (/ i 19)))
	  (ys (loop for x in xs for k from 0 collect (+ 2 (* 3 x) (/ (- (mod (* 7 k) 11) 5) 100))))
	  (n 20)
	  (theta1 (/ (- (* n (sum (mapcar #'* xs ys))) (* (sum xs) (sum ys)))
		     (- (* n (sum (mapcar #'* xs xs))) (square (sum xs)))))
	  (theta2 (/ (- (sum ys) (* theta1 (sum xs))) n)))
     (flet ((loss (a b) (sum (mapcar #'(lambda (x y) (square (- y a (* b x)))) xs ys))))
       (list (< (loss theta2 theta1) (loss (+ theta2 1/1000) theta1))
	     (< (loss theta2 theta1) (loss theta2 (+ theta1 1/1000)))
	     (< (loss theta2 theta1) (loss (- theta2 1/1000) (- theta1 1/1000))))))
   '(t t t))

  ;; 20-Learning-Probabilistic-Models/ex_10
  "ch20-ex10: naive Bayes on XOR estimates P(y | x1, x2) = 1/2 everywhere"
  ((setq ch20-xor (make-learning-problem
		   :attributes '((x1 0 1) (x2 0 1)) :goals '((y 0 1))
		   :examples '(((y . 0) (x1 . 0) (x2 . 0)) ((y . 1) (x1 . 0) (x2 . 1))
			       ((y . 1) (x1 . 1) (x2 . 0)) ((y . 0) (x1 . 1) (x2 . 1))))
	 ch20-nb (naive-bayes-learning ch20-xor)))
  "Each conditional is the add-one count: (1 + 1) / (2 + 2) = 1/2."
  ((loop for (class . models) in (nb-hypothesis-models ch20-nb)
	 append (loop for (attribute . model) in models
		      append (loop for (value . p) in model
				   collect (- p (/ (+ 1 (count-if
							 #'(lambda (e)
							     (and (eql (cdr (assoc 'y e)) class)
								  (eql (cdr (assoc attribute e)) value)))
							 (learning-problem-examples ch20-xor)))
						   (+ 2 (count class (learning-problem-examples ch20-xor)
							       :key #'(lambda (e) (cdr (assoc 'y e))))))))))
   (every #'zerop *))
  ((mapcar #'(lambda (e) (ch20-nb-posterior ch20-nb e 1)) (learning-problem-examples ch20-xor))
   '(1/2 1/2 1/2 1/2))

  "As in the community answer, the maximum likelihood counts give pi ="
  "alpha_i = beta_i = 1/2, and the learner breaks the tie of every example"
  "with the first class, 0"
  ((let ((e (learning-problem-examples ch20-xor)))
     (flet ((freq (pred class)
	      (/ (count-if #'(lambda (x) (and (eql (cdr (assoc 'y x)) class) (funcall pred x))) e)
		 (count class e :key #'(lambda (x) (cdr (assoc 'y x)))))))
       (list (/ (count 1 e :key #'(lambda (x) (cdr (assoc 'y x)))) (length e))
	     (freq #'(lambda (x) (eql (cdr (assoc 'x1 x)) 1)) 1) (freq #'(lambda (x) (eql (cdr (assoc 'x2 x)) 1)) 1)
	     (freq #'(lambda (x) (eql (cdr (assoc 'x1 x)) 1)) 0) (freq #'(lambda (x) (eql (cdr (assoc 'x2 x)) 1)) 0)
	     (mapcar #'(lambda (x) (first (nb-predict ch20-nb x))) e))))
   '(1/2 1/2 1/2 1/2 1/2 (0 0 0 0)))

  ;; 20-Learning-Probabilistic-Models/ex_11
  "ch20-ex11: EM never decreases the log likelihood, and stays symmetric when"
  "started symmetric"
  ((loop for k from 0 to 6
	 collect (multiple-value-bind (weights theta)
		     (naive-bayes-em *ch20-candy-data* 2 :weights '(0.6 0.4)
				     :theta '((0.6 0.6 0.6) (0.4 0.4 0.4))
				     :max-iterations k)
		   (ch20-log-likelihood weights theta *ch20-candy-data*)))
   (loop for (a b) on * while b always (>= b (- a 1e-6))))
  ((multiple-value-list
    (naive-bayes-em *ch20-candy-data* 2 :weights '(0.5 0.5)
		    :theta '((0.5 0.5 0.5) (0.5 0.5 0.5)) :max-iterations 5))
   (destructuring-bind (weights theta responsibilities) *
     (declare (ignore responsibilities))
     (and (approximately-equal (first weights) (second weights) 1e-9)
	  (approximately-equal (first theta) (second theta) 1e-9)
	  ;; the symmetric fixed point: each theta is the frequency of its feature
	  (approximately-equal (first theta)
			       (loop for f below 3
				     collect (/ (count 1 *ch20-candy-data* :key #'(lambda (x) (nth f x)))
						(length *ch20-candy-data*)))
			       1e-6))))

  "As in the community answer: (c) from identical bags the bags stay"
  "identical and the prior stays where it started, with log likelihood"
  "-2063.16; (b) the first iteration from the start of the chapter, and"
  "-1979.36 at convergence; (a) with flavor and wrapper only, the log"
  "likelihood of the empirical distribution, -1344.5451"
  ((multiple-value-bind (weights theta)
       (naive-bayes-em *ch20-candy-data* 2 :weights '(0.6d0 0.4d0)
		       :theta '((0.3d0 0.3d0 0.3d0) (0.3d0 0.3d0 0.3d0)) :max-iterations 20)
     (list weights theta (ch20-log-likelihood weights theta *ch20-candy-data*)))
   (and (approximately-equal (first *) '(0.6 0.4) 1e-6)
	(approximately-equal (second *) '((0.56 0.545 0.55) (0.56 0.545 0.55)) 1e-6)
	(approximately-equal (third *) -2063.16 0.01)))
  ((multiple-value-bind (weights theta responsibilities)
       (naive-bayes-em *ch20-candy-data* 2 :weights '(0.6d0 0.4d0)
		       :theta '((0.6d0 0.6d0 0.6d0) (0.4d0 0.4d0 0.4d0)) :max-iterations 1)
     (list weights theta
	   (sort (remove-duplicates (mapcar #'(lambda (r) (/ (round (* 10000 (first r))) 10000)) responsibilities))
		 #'<)))
   (and (approximately-equal (first (first *)) 0.6124 1e-4)
	(approximately-equal (second *) '((0.6684 0.6483 0.6558) (0.3887 0.3817 0.3827)) 1e-4)
	(equal (third *) '(3077/10000 1/2 6923/10000 8351/10000))))
  ((multiple-value-bind (weights theta)
       (naive-bayes-em *ch20-candy-data* 2 :weights '(0.6d0 0.4d0)
		       :theta '((0.6d0 0.6d0 0.6d0) (0.4d0 0.4d0 0.4d0)) :max-iterations 1000)
     (ch20-log-likelihood weights theta *ch20-candy-data*))
   (approximately-equal * -1979.36 0.01))
  ((let ((counts (loop for c in '((0 0) (0 1) (1 0) (1 1))
		       collect (count c *ch20-candy-data* :key #'(lambda (x) (subseq x 0 2)) :test #'equal))))
     (loop for k in counts sum (* k (log (/ k 1000d0)))))
   (approximately-equal * -1344.5451 1e-4))

  ;; 20-Learning-Probabilistic-Models/ex_5
  "ch20-ex05: boosted naive Bayes does no worse than naive Bayes alone"
  ((let* ((p *restaurant-multivalued-problem*)
	  (e (learning-problem-examples p))
	  (g (learning-problem-goals p))
	  (single (accuracy (naive-bayes-learning p) #'nb-predict e g))
	  (boosted (progn (ch20-seed 5)
			  (accuracy (adaboost p #'ch20-weighted-naive-bayes #'nb-predict 5)
				    #'boosted-predict e g))))
     (list single boosted))
   (destructuring-bind (single boosted) *
     (and (> single 0.5) (> boosted 0.5) (>= boosted single))))
  "As in the community answer: plain naive Bayes misses x4 and x12; in"
  "leave-one-out it gets 5 of 12 here, against the 6 of the answer, whose"
  "learner also adds one to the counts of the classes"
  ((let* ((p *restaurant-multivalued-problem*)
	  (e (learning-problem-examples p))
	  (g (first (learning-problem-goals p)))
	  (h (naive-bayes-learning p)))
     (list (loop for x in e for i from 1
		 unless (eql (first (nb-predict h x)) (cdr (assoc (attribute-name g) x))) collect i)
	   (loop for x in e
		 count (eql (first (nb-predict (naive-bayes-learning
						(make-learning-problem :examples (remove x e)
								       :attributes (learning-problem-attributes p)
								       :goals (learning-problem-goals p)))
					       x))
			    (cdr (assoc (attribute-name g) x))))))
   '((4 12) 5))
  ((let* ((p *restaurant-multivalued-problem*) (e (learning-problem-examples p)))
     (loop for x in e for i from 1
	   collect (let ((h (naive-bayes-learning (make-learning-problem :examples (remove x e)
									  :attributes (learning-problem-attributes p)
									  :goals (learning-problem-goals p)))))
		     (list i (cdr (assoc 'willwait x)) (nb-hypothesis-priors h)
			   (mapcar #'(lambda (c)
				       (cons (car c)
					     (reduce #'* (mapcar #'(lambda (am) (cdr (assoc (cdr (assoc (car am) x)) (cdr am))))
								 (cdr c)))))
				   (nb-hypothesis-models h))))))
   0)

  ;; 20-Learning-Probabilistic-Models/ex_3
  "ch20-ex3: as in the community answer, Ann sells a bag of up to 16"
  "candies unopened, 2.5 per candy, and a larger one she unwraps until the"
  "first lime, about 2.6 n - 1.63; 50.37 for 20 candies"
  ((list (ch20-candy-value 10) (ch20-candy-value 16)) '(25 40))
  ((every #'(lambda (n) (< (abs (- (ch20-candy-value n) (- (* 2.6d0 n) 1.63d0))) 0.01)) '(17 20 40))
   t)
  ((/ (round (* 100 (ch20-candy-value 20))) 100) 5037/100)

  ;; 20-Learning-Probabilistic-Models/ex_8
  "ch20-ex8: as in the community answer, the mode (a - 1)/(a + b - 2) of"
  "the beta density, and Gamma(2 eps)/Gamma(eps)^2 = eps/2 for a small eps"
  ((every #'(lambda (ab)
	      (destructuring-bind (a b) ab
		(< (abs (- (the-biggest #'(lambda (x) (* (expt x (- a 1)) (expt (- 1 x) (- b 1))))
					(loop for i from 1 below 100000 collect (/ i 100000d0)))
			   (/ (- a 1) (+ a b -2))))
		   1d-4)))
	  '((2 3) (4.5d0 2) (7 7)))
   t)
  ((exp (- (ch20-log-gamma 2d-3) (* 2 (ch20-log-gamma 1d-3))))
   (< (abs (- (/ * 1d-3 1/2) 1)) 0.01))
  )
