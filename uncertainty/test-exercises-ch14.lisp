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
			      (ch14-p (elimination-ask 'is-a e boolean)) 1e-12)
	 (approximately-equal (ch14-p posterior 'b)
			      (ch14-p (elimination-ask 'is-b e boolean)) 1e-12)
	 (approximately-equal (ch14-p posterior 'a)
			      (ch14-p (enumeration-ask 'is-a e boolean)) 1e-12)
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

(deftest exercises-ch14
  "Test the exercises of chapter 14"

  ;; 14-Probabilistic-Reasoning/ex_1
  "ch14-ex01: the coin drawn after two heads and a tail (0.2, 0.6, 0.8)"
  ((ch14-coin-check 1/5 3/5 4/5) *)

  ;; 14-Probabilistic-Reasoning/ex_2
  "ch14-ex02: the coin drawn after two heads and a tail (0.3, 0.6, 0.75)"
  ((ch14-coin-check 3/10 3/5 3/4) *)

  ;; 14-Probabilistic-Reasoning/ex_3
  "ch14-ex03: P(z | y) on a chain X -> Y -> Z is the CPT entry of Z"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1403)) t))
  ((loop repeat 10
	 always (multiple-value-bind (bn z1 z0) (ch14-random-chain)
		  (and (approximately-equal (ch14-p (enumeration-ask 'z '((y . t)) bn))
					    z1 1e-12)
		       (approximately-equal (ch14-p (enumeration-ask 'z '((y . nil)) bn))
					    z0 1e-12))))
   *)

  ;; 14-Probabilistic-Reasoning/ex_5
  "ch14-ex05: Burglary and Earthquake are independent, but not given Alarm"
  ((ch14-p (enumeration-ask 'burglary '((earthquake . t)) *burglary-net*))
   (approximately-equal * (ch14-p (enumeration-ask 'burglary nil *burglary-net*)) 1e-12))
  ((ch14-p (enumeration-ask 'burglary '((earthquake . nil)) *burglary-net*))
   (approximately-equal * (ch14-p (enumeration-ask 'burglary nil *burglary-net*)) 1e-12))
  ((abs (- (ch14-p (enumeration-ask 'burglary '((alarm . t)) *burglary-net*))
	   (ch14-p (enumeration-ask 'burglary '((alarm . t) (earthquake . t))
				    *burglary-net*))))
   (> * 1e-3))

  ;; 14-Probabilistic-Reasoning/ex_6
  "ch14-ex06: given its Markov blanket {Alarm}, JohnCalls tells nothing"
  "more about Burglary"
  ((every #'(lambda (j)
	      (approximately-equal
	       (enumeration-ask 'burglary (list '(alarm . t) (cons 'johncalls j))
				*burglary-net*)
	       (enumeration-ask 'burglary '((alarm . t)) *burglary-net*)
	       1e-12))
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
						1e-12))
		       (ch14-evidence-combinations (remove query variables))))
	    variables))
   *)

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

  ;; 14-Probabilistic-Reasoning/ex_15
  "ch14-ex15: P(N | M1 = 2, M2 = 2) by enumeration and written out"
  ((enumeration-ask 'n '((m1 . 2) (m2 . 2)) (ch14-telescope-net 1/10 1/100))
   (approximately-equal * (ch14-telescope-posterior 1/10 1/100 2 2) 1e-12))
  ((enumeration-ask 'n '((m1 . 1) (m2 . 3)) (ch14-telescope-net 1/5 1/20))
   (approximately-equal * (ch14-telescope-posterior 1/5 1/20 1 3) 1e-12))

  ;; 14-Probabilistic-Reasoning/ex_16
  "ch14-ex16: a joint entry of the politics network, and P(J | b, i, m)"
  ((ch14-joint-entry *ch14-politics-net* '((b . t) (m . nil) (i . t) (g . t) (j . t)))
   (= * (* 9/10 (- 1 1/10) 1/2 4/5 9/10)))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (approximately-equal
    * (ch14-p (elimination-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
    1e-12))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (= * (+ (* 9/10 9/10) (* 1/10 0))))

  ;; 14-Probabilistic-Reasoning/ex_17
  "ch14-ex17: another joint entry of the politics network"
  ((ch14-joint-entry *ch14-politics-net* '((b . t) (m . t) (i . t) (g . nil) (j . t)))
   (= * (* 9/10 1/10 9/10 (- 1 9/10) 0)))
  ((ch14-p (enumeration-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
   (approximately-equal
    * (ch14-p (elimination-ask 'j '((b . t) (i . t) (m . t)) *ch14-politics-net*))
    1e-12))

  ;; 14-Probabilistic-Reasoning/ex_18
  "ch14-ex18: elimination agrees with enumeration, and on chains its work"
  "grows linearly while that of enumeration doubles at each variable"
  ((elimination-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
   (approximately-equal
    * (enumeration-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
    1e-12))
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

  ;; 14-Probabilistic-Reasoning/ex_21
  "ch14-ex21: the stationary distribution of the Gibbs chain for"
  "P(Rain | sprinkler, wetgrass) gives the answer of enumeration"
  ((setq ch14-q (ch14-gibbs-matrix *sprinkler-net* '((sprinkler . t) (wetgrass . t))
				   '(cloudy rain))))
  ((every #'(lambda (row) (approximately-equal (reduce #'+ row) 1 1e-9)) ch14-q) *)
  ((let ((pi-vector (ch14-stationary ch14-q)))
     ;; the states are (T T) (T NIL) (NIL T) (NIL NIL) for (Cloudy Rain)
     (+ (first pi-vector) (third pi-vector)))
   (approximately-equal
    * (ch14-p (enumeration-ask 'rain '((sprinkler . t) (wetgrass . t)) *sprinkler-net*))
    1e-6))
  )
