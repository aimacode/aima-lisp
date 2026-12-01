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

  ;; 20-Learning-Probabilistic-Models/ex_2
  "ch20-ex02: MAP and ML predictions converge to the Bayesian prediction"
  ((loop for data in ch20-samples
	 always (and (< (abs (- (ch20-map-prediction data) (ch20-bayes-prediction data))) 0.01)
		     (< (abs (- (ch20-ml-prediction data) (ch20-bayes-prediction data))) 0.01)))
   t)
  "After a single lime, ML already predicts lime with certainty."
  ((ch20-ml-prediction '(t)) 1)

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
  )
