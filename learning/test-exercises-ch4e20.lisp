;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/test-exercises-ch4e20.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 20

(defun ch4e20-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) tolerance))

(defun ch4e20-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(defun ch4e20-posterior (examples x &optional (smoothing 0) (classes '(1 -1)))
  "P(Y = (first CLASSES) | X) of the naive Bayes model counted on EXAMPLES
  (lists of the features, then the class), with SMOOTHING added to every
  count of the class and of the features, whose values are CLASSES too."
  (let ((prior (make-counting-distribution nil smoothing))
	(dists (make-hash-table :test #'equal)))
    (dolist (c classes)
      (counting-distribution-smooth-for prior c)
      (dotimes (i (length x))
	(let ((d (make-counting-distribution nil smoothing)))
	  (dolist (f classes) (counting-distribution-smooth-for d f))
	  (setf (gethash (list c i) dists) d))))
    (dolist (e examples)
      (let ((c (car (last e))))
	(counting-distribution-add prior c)
	(loop for f in (butlast e) for i from 0
	      do (counting-distribution-add (gethash (list c i) dists) f))))
    (let ((scores (mapcar #'(lambda (c)
			      (* (counting-probability prior c)
				 (let ((p 1))
				   (loop for f in x for i from 0
					 do (setf p (* p (counting-probability
							  (gethash (list c i) dists) f))))
				   p)))
			  classes)))
      (/ (first scores) (reduce #'+ scores)))))

(defun ch4e20-problem (examples)
  "The learning problem of EXAMPLES, lists of features in 1, -1 and then
  the class, with the features X0, X1, ... and the goal Y."
  (let ((names (loop for i below (- (length (first examples)) 1)
		     collect (intern (format nil "X~D" i)))))
    (make-learning-problem
     :examples (mapcar #'(lambda (e) (ch4e20-example names e)) examples)
     :attributes (mapcar #'(lambda (name) (list name 1 -1)) names)
     :goals '((y 1 -1)))))

(defun ch4e20-example (names e)
  (append (mapcar #'cons names (butlast e)) (list (cons 'y (car (last e))))))

(defun ch4e20-accuracy (train test)
  "The examples of TEST that the naive Bayes learner trained on TRAIN
  classifies right."
  (let* ((problem (ch4e20-problem train))
	 (h (naive-bayes-learning problem))
	 (names (mapcar #'first (learning-problem-attributes problem))))
    (count-if #'(lambda (e)
		  (eql (first (nb-predict h (mapcar #'cons names (butlast e)))) (car (last e))))
	      test)))

(defun ch4e20-hierarchical (p1 p2 q0 q1 r)
  "The hierarchical naive Bayes net: P(X = 1 | Y) is p if Y = 1, else 1 - p."
  (flet ((x (p) (list (cons '(t) p) (cons '(nil) (- 1 p)))))
    (bayes-net `((Z () ,r) (Y1 (Z) (((t) . ,q1) ((nil) . ,q0)))
		 (Y2 (Z) (((t) . ,q1) ((nil) . ,q0)))
		 (X11 (Y1) ,(x p1)) (X21 (Y1) ,(x p2))
		 (X12 (Y2) ,(x p1)) (X22 (Y2) ,(x p2))))))

(defparameter *ch4e20-rows*
  '((X11 0 1 1 0 1 0 1 1 1 0) (X21 0 0 0 1 1 1 0 1 0 0)
    (X12 0 0 0 0 0 0 1 0 0 0) (X22 0 0 0 0 0 1 0 0 0 0)
    (Y1 0 0 0 0 1 1 1 1 1 0) (Y2 0 0 0 1 1 1 1 1 0 0)
    (Z 0 0 0 0 1 1 1 1 0 0)))

(defun ch4e20-samples ()
  "The samples of the table, as events with T for 1."
  (loop for k below 10
	collect (mapcar #'(lambda (row) (cons (first row) (= (nth (+ k 1) row) 1)))
			*ch4e20-rows*)))

(defun ch4e20-likelihood (parameters)
  (let ((bn (apply #'ch4e20-hierarchical parameters)))
    (loop for s in (ch4e20-samples)
	  sum (loop for (v . value) in s
		    sum (log (max (bn-probability (bn-variable-node v bn) value s) 1d-300))))))

(defun ch4e20-nblp-log-likelihood (n lam p1 p2)
  "The log-likelihood of the counts N, an alist ((x1 x2 y) . count), in the
  naive Bayes model with P(Y = 0) = LAM and P(X_i = Y) = P_i."
  (loop for ((x1 x2 y) . c) in n
	sum (* c (+ (log (float (if (= y 0) lam (- 1 lam)) 1d0))
		    (log (float (if (= x1 y) p1 (- 1 p1)) 1d0))
		    (log (float (if (= x2 y) p2 (- 1 p2)) 1d0))))))

(defun ch4e20-classify (lam p x1 x2)
  (flet ((joint (y)
	   (* (if (= y 0) lam (- 1 lam)) (if (= x1 y) p (- 1 p)) (if (= x2 y) p (- 1 p)))))
    (if (>= (joint 0) (joint 1)) 0 1)))

(defparameter *ch4e20-stop*
  (append (make-list 3 :initial-element '(g r w)) (make-list 3 :initial-element '(r g w))
	  (list '(r r b))))

(defun ch4e20-frequency (event &optional (given #'(lambda (d) (declare (ignore d)) t)))
  (let ((chosen (remove-if-not given *ch4e20-stop*)))
    (/ (count-if event chosen) (length chosen))))

(deftest exercises-ch4e20
  "Test the exercises new in the 4th edition, chapter 20"

  ;; 4e20-Learning-Probabilistic-Models/ex_1
  ;; 4e/20/MISC.A
  "ch4e20-ex01: (i), (v) true and (vi) false, as in the authors' answer;"
  "(iii) is false since (i) is true.  But (ii) and (iv) are true as well,"
  "while the authors' answer says false: doubling the features doubles"
  "their log-likelihood ratio and not the log prior odds, so when the prior"
  "and the features disagree the doubled features can turn a wrong"
  "prediction of the prior into a right one, and the posterior of the"
  "original features, nearer to the prior, can be the more extreme"
  ((ch4e20-seed 1))
  ((let ((k 2) (i nil) (ii nil) (iv nil) (v nil) (vi t))
     (flet ((example ()
	      (let ((y (if (< (random 1d0) 0.7d0) 1 -1)))
		(append (loop repeat k collect (if (< (random 1d0) 0.65d0) y (- y))) (list y))))
	    (doubled (e)
	      (append (subseq e 0 k) (subseq e 0 k) (last e))))
       (loop repeat 200
	     do (let* ((train (loop repeat 12 collect (example)))
		       (test (loop repeat 30 collect (example)))
		       (original (ch4e20-accuracy train test))
		       (twice (ch4e20-accuracy (mapcar #'doubled train) (mapcar #'doubled test))))
		  (when (> original twice) (setf i t))
		  (when (> twice original) (setf ii t))
		  (dolist (e train)
		    (let ((p (ch4e20-posterior train (subseq e 0 k) 1))
			  (q (ch4e20-posterior (mapcar #'doubled train)
					       (append (subseq e 0 k) (subseq e 0 k)) 1)))
		      (when (> (abs (- p 1/2)) (+ (abs (- q 1/2)) 1e-9)) (setf iv t))
		      (when (> (abs (- q 1/2)) (+ (abs (- p 1/2)) 1e-9)) (setf v t))
		      (unless (ch4e20-close? p q) (setf vi nil)))))))
     (list i ii iv v vi))
   '(t t t t nil))

  ;; 4e20-Learning-Probabilistic-Models/ex_2
  ;; 4e/20/MISC.F
  "ch4e20-ex02: the estimate of a counting distribution on the examples"
  "with Y = 0 is their frequency"
  ((let* ((f1 '(0 0 1 0 1 1 1 1))
	  (y '(0 0 0 1 1 0 0 1))
	  (dist (make-counting-distribution (loop for f in f1 for c in y when (= c 0) collect f))))
     (list (= (counting-probability dist 1)
	      (/ (loop for f in f1 for c in y count (and (= f 1) (= c 0))) (count 0 y)))
	   (= (+ (counting-probability dist 0) (counting-probability dist 1)) 1)))
   '(t t))

  ;; 4e20-Learning-Probabilistic-Models/ex_3
  ;; 4e/20/NBSP
  "ch4e20-ex03: (a) the free parameters: 1 for the class, (24 - 1) * 2,"
  "(2 - 1) * 2 and (3 - 1) * 2; (b) the maximum-likelihood estimates, as in"
  "the authors' answer; (c) both classes give (H = 3, W = no, E = U) the"
  "likelihood 0"
  ((let* ((examples '((3 yes S spam) (14 no K ham) (15 no K ham)))
	  (prior (make-counting-distribution (mapcar #'fourth examples))))
     (flet ((given (c i)
	      (make-counting-distribution
	       (loop for e in examples when (eq (fourth e) c) collect (nth i e)))))
       (list (+ 1 (* 23 2) (* 1 2) (* 2 2))
	     (counting-probability prior 'spam)
	     (counting-probability (given 'spam 0) 3)
	     (counting-probability (given 'ham 0) 14)
	     (counting-probability (given 'ham 0) 15)
	     (counting-probability (given 'spam 1) 'yes)
	     (counting-probability (given 'spam 2) 'S)
	     (counting-probability (given 'ham 2) 'K)
	     (mapcar #'(lambda (c)
			 (* (counting-probability prior c)
			    (counting-probability (given c 0) 3)
			    (counting-probability (given c 1) 'no)
			    (counting-probability (given c 2) 'U)))
		     '(spam ham)))))
   '(53 1/3 1 1/2 1/2 1 1 1 (0 0)))

  ;; 4e20-Learning-Probabilistic-Models/ex_4
  ;; 4e/20/STOP
  "ch4e20-ex04: (a) the counts are those of the naive Bayes learner; (b) the"
  "posterior of the naive Bayes net, by enumeration, is Bayes' rule on the"
  "counts; (c) the full model gives the frequency among the days with both"
  "lights red, which differs from the naive Bayes posterior: the lights are"
  "not independent given W"
  ((let* ((pw (ch4e20-frequency #'(lambda (d) (eq (third d) 'w))))
	  (s1 (mapcar #'(lambda (w)
			  (ch4e20-frequency #'(lambda (d) (eq (first d) 'r))
					    #'(lambda (d) (eq (third d) w))))
		      '(w b)))
	  (s2 (mapcar #'(lambda (w)
			  (ch4e20-frequency #'(lambda (d) (eq (second d) 'r))
					    #'(lambda (d) (eq (third d) w))))
		      '(w b)))
	  (h (naive-bayes-learning
	      (make-learning-problem
	       :examples (mapcar #'(lambda (d) (mapcar #'cons '(s1 s2 w) d)) *ch4e20-stop*)
	       :attributes '((s1 g r) (s2 g r))
	       :goals '((w w b)))))
	  (bn (bayes-net `((W () ,pw)
			   (S1 (W) (((t) . ,(first s1)) ((nil) . ,(second s1))))
			   (S2 (W) (((t) . ,(first s2)) ((nil) . ,(second s2)))))))
	  (broken (cdr (assoc nil (enumeration-ask 'W '((S1 . t) (S2 . t)) bn))))
	  (bayes (/ (* (- 1 pw) (second s1) (second s2))
		    (+ (* (- 1 pw) (second s1) (second s2)) (* pw (first s1) (first s2)))))
	  (full (ch4e20-frequency #'(lambda (d) (eq (third d) 'b))
				  #'(lambda (d) (equal (subseq d 0 2) '(r r))))))
     (list (nb-predict h '((s1 . g) (s2 . r)))
	   (ch4e20-close? broken bayes)
	   (ch4e20-close? full broken)))
   '((w) t nil))

  ;; 4e20-Learning-Probabilistic-Models/ex_6
  ;; 4e/20/BOWS
  "ch4e20-ex06: (a) the threshold, by bisection, is where the two scores are"
  "equal"
  ((let ((spam '((note . 1/6) (to . 1/8) (self . 1/4) (become . 1/4) (perfect . 1/8)))
	 (ham '((note . 1/8) (to . 1/3) (self . 1/4) (become . 1/12) (perfect . 1/12)))
	 (low 0d0) (high 1d0))
     (flet ((label (prior email)
	      (if (> (* prior (reduce #'* (mapcar #'(lambda (w) (cdr (assoc w spam))) email)))
		     (* (- 1 prior) (reduce #'* (mapcar #'(lambda (w) (cdr (assoc w ham))) email))))
		  'spam 'ham)))
       (loop repeat 60
	     do (let ((middle (/ (+ low high) 2)))
		  (if (eq (label middle '(perfect note)) 'spam)
		      (setf high middle)
		    (setf low middle))))
       (ch4e20-close? (* high 1/8 1/6) (* (- 1 high) 1/12 1/8) 1d-12)))
   t)
  "(b) the word estimates of a counting distribution are the word"
  "frequencies in each class"
  ((let* ((training '(((dear sir i write to you in hope of recovering my gold watch) . spam)
		      ((hey lunch at 12) . ham) ((fine watch it tomorrow night) . ham)))
	  (tokens (mapcar #'(lambda (c)
			      (loop for (text . d) in training when (eq d c) append text))
			  '(spam ham)))
	  (words (mapcar #'make-counting-distribution tokens))
	  (classes (make-counting-distribution (mapcar #'cdr training))))
     (list (every #'(lambda (dist ts)
		      (every #'(lambda (w)
				 (= (counting-probability dist w) (/ (count w ts) (length ts))))
			     ts))
		  words tokens)
	   (counting-probability (second words) 'gauntlet)
	   (+ (counting-probability classes 'ham) (counting-probability classes 'spam))))
   '(t 0 1))

  ;; 4e20-Learning-Probabilistic-Models/ex_8
  ;; 4e/20/HNBM
  "ch4e20-ex08: (a) the counts maximize the likelihood: no move on a grid"
  "around them does better"
  ((let* ((samples (ch4e20-samples))
	  (n (length samples)))
     (flet ((value (v s) (if (cdr (assoc v s)) 1 0)))
       (let* ((p1 (/ (+ (count-if #'(lambda (s) (= (value 'X11 s) (value 'Y1 s))) samples)
			(count-if #'(lambda (s) (= (value 'X12 s) (value 'Y2 s))) samples))
		     (* 2 n)))
	      (p2 (/ (+ (count-if #'(lambda (s) (= (value 'X21 s) (value 'Y1 s))) samples)
			(count-if #'(lambda (s) (= (value 'X22 s) (value 'Y2 s))) samples))
		     (* 2 n)))
	      (r (/ (count-if #'(lambda (s) (= (value 'Z s) 1)) samples) n))
	      (q (mapcar #'(lambda (z)
			     (let ((in (remove-if-not #'(lambda (s) (= (value 'Z s) z)) samples)))
			       (/ (loop for s in in sum (+ (value 'Y1 s) (value 'Y2 s)))
				  (* 2 (length in)))))
			 '(0 1)))
	      (best (mapcar #'(lambda (x) (float x 1d0)) (list p1 p2 (first q) (second q) r)))
	      (top (ch4e20-likelihood best)))
	 (loop for i below 5
	       always (loop for step in '(-0.02d0 0.02d0)
			    always (let ((moved (copy-list best)))
				     (setf (nth i moved) (min (max (+ (nth i moved) step) 1d-6)
							      (- 1 1d-6)))
				     (<= (ch4e20-likelihood moved) (+ top 1e-9))))))))
   t)
  "(b) the posterior of Y2 depends on p1 and p2 through the evidence on X^2"
  ((let ((posteriors (mapcar #'(lambda (ab)
				 (cdr (assoc t (enumeration-ask
						'Y2 '((X12 . t) (X22 . t) (Y1 . t))
						(ch4e20-hierarchical (first ab) (second ab)
								     0.3d0 0.9d0 0.4d0)))))
			     '((0.6d0 0.8d0) (0.6d0 0.9d0) (0.7d0 0.7d0)))))
     (loop for (p . others) on posteriors
	   always (every #'(lambda (o) (> (abs (- p o)) 1d-9)) others)))
   t)

  ;; 4e20-Learning-Probabilistic-Models/ex_11
  ;; 4e/20/NBLP
  "ch4e20-ex11: the counting estimates of M2, where each feature has its"
  "own parameter, maximize its likelihood one parameter at a time; (c) and"
  "its likelihood is at least that of M1, the case p1 = p2, at every p"
  ((ch4e20-seed 11))
  ((loop repeat 20
	 always (let* ((n (loop for k in '((0 0 0) (0 0 1) (0 1 0) (0 1 1)
					   (1 0 0) (1 0 1) (1 1 0) (1 1 1))
				collect (cons k (random 10))))
		       (total (reduce #'+ (mapcar #'cdr n))))
		  (flet ((sum-if (test)
			   (loop for (k . c) in n when (apply test k) sum c)))
		    (let ((lam (/ (sum-if #'(lambda (x1 x2 y) (declare (ignore x1 x2)) (= y 0)))
				  total))
			  (p1 (/ (sum-if #'(lambda (x1 x2 y) (declare (ignore x2)) (= x1 y))) total))
			  (p2 (/ (sum-if #'(lambda (x1 x2 y) (declare (ignore x1)) (= x2 y))) total)))
		      (or (not (and (< 0 lam 1) (< 0 p1 1) (< 0 p2 1)))
			  (let ((top (+ (ch4e20-nblp-log-likelihood n lam p1 p2) 1e-9)))
			    (loop for k from 1 below 200
				  for q = (/ k 200)
				  always (and (<= (ch4e20-nblp-log-likelihood n q p1 p2) top)
					      (<= (ch4e20-nblp-log-likelihood n lam q p2) top)
					      (<= (ch4e20-nblp-log-likelihood n lam p1 q) top)
					      (<= (ch4e20-nblp-log-likelihood n lam q q) top)))))))))
   t)
  "(b) the class of largest joint probability is the sign of the log odds"
  "of naive Bayes, log P(Y = 0 | x1, x2) - log P(Y = 1 | x1, x2)"
  ((loop for (lam p) in '((3/4 5/8) (3/5 3/7))
	 always (loop for (x1 x2) in '((0 0) (0 1) (1 0) (1 1))
		      always (let ((odds (+ (log (float (/ lam (- 1 lam)) 1d0))
					    (loop for x in (list x1 x2)
						  sum (* (if (= x 0) 1 -1)
							 (log (float (/ p (- 1 p)) 1d0)))))))
			       (= (ch4e20-classify lam p x1 x2) (if (>= odds 0) 0 1)))))
   t)
  )
