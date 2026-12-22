;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e14.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 14

(defun ch4e14-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) tolerance))

(defun ch4e14-vectors-close? (u v &optional (tolerance 1e-8))
  (every #'(lambda (x y) (ch4e14-close? x y tolerance)) u v))

(defun ch4e14-bern (p v)
  (if v p (- 1 p)))

(defun ch4e14-random-p ()
  (+ 0.1d0 (random 0.8d0)))

(defun ch4e14-boolean-cpt (n)
  "A random CPT with N Boolean parents: a number for a root, else an alist
  from the lists of the parents' values."
  (if (= n 0)
      (ch4e14-random-p)
    (mapcar #'(lambda (row) (cons row (ch4e14-random-p))) (ch4e14-rows n))))

(defun ch4e14-rows (n)
  (if (= n 0)
      (list nil)
    (loop for v in '(t nil)
	  append (mapcar #'(lambda (r) (cons v r)) (ch4e14-rows (- n 1))))))

(defun ch4e14-cpt-value (cpt &rest parents)
  (cdr (assoc parents cpt :test #'equal)))

(defun ch4e14-var (name time)
  (dbn-slice-variable name time))

(defun ch4e14-evidence (name values)
  "The evidence NAME_1 = v1, NAME_2 = v2, ..."
  (loop for v in values for time from 1 collect (cons (ch4e14-var name time) v)))

(defun ch4e14-pt (distribution &optional (value t))
  (cdr (assoc value distribution :test #'equal)))

(defun ch4e14-matrix-power-row (matrix n)
  "The first row of MATRIX^N."
  (let ((row (cons 1 (make-list (- (length matrix) 1) :initial-element 0))))
    (dotimes (i n row)
      (setf row (loop for j below (length matrix)
		      collect (loop for r in row for m in matrix sum (* r (nth j m))))))))

(defun ch4e14-weighted-choices (items weights k)
  "K items drawn with replacement, each with probability proportional to
  its weight."
  (let* ((cumulative (let ((total 0))
		       (coerce (mapcar #'(lambda (w) (incf total w)) weights) 'vector)))
	 (total (aref cumulative (- (length cumulative) 1)))
	 (items (coerce items 'vector)))
    (loop repeat k
	  collect (let ((r (random (float total 1d0)))
			(lo 0) (hi (- (length cumulative) 1)))
		    (loop while (< lo hi)
			  do (let ((mid (floor (+ lo hi) 2)))
			       (if (< r (aref cumulative mid)) (setf hi mid) (setf lo (+ mid 1)))))
		    (aref items lo)))))

(defparameter *ch4e14-pairs* '((t t) (t nil) (nil t) (nil nil))
  "The values of the pair (X, Z), in the order of the beliefs.")

(defun ch4e14-pair-filter (observations prior transition sensor &optional previous)
  "Filtering over the pairs (X, Z), each step a forward step of an HMM
  whose transition (built from the CPTs, and given the previous evidence)
  and sensor are the arguments."
  (let ((belief prior))
    (dolist (e observations)
      (let ((hmm (make-hmm :transition (mapcar #'(lambda (a)
						   (mapcar #'(lambda (b) (funcall transition a b previous))
							   *ch4e14-pairs*))
					       *ch4e14-pairs*)
			   :sensor (list (cons e (mapcar #'(lambda (b) (funcall sensor e b))
							 *ch4e14-pairs*))))))
	(setf belief (hmm-forward hmm belief e)
	      previous e)))
    (mapcar #'cons *ch4e14-pairs* belief)))

(defun ch4e14-policy-net (steps)
  "The net of the figure over slices 1..STEPS, with two policies and two
  states; return it and the CPTs of the actions and of the states."
  (let ((specs (list (list 'Pi nil (+ 0.2d0 (random 0.6d0)))
		     (list (ch4e14-var 'S 1) nil (+ 0.2d0 (random 0.6d0)))))
	(pa (ch4e14-boolean-cpt 2))
	(ps (ch4e14-boolean-cpt 2)))
    (loop for time from 1 to steps
	  do (when (> time 1)
	       (setf specs (append specs (list (list (ch4e14-var 'S time)
						     (list (ch4e14-var 'S (- time 1))
							   (ch4e14-var 'A (- time 1)))
						     ps)))))
	     (setf specs (append specs (list (list (ch4e14-var 'A time)
						   (list 'Pi (ch4e14-var 'S time))
						   pa)))))
    (values (bayes-net specs) pa ps)))

(defun ch4e14-slice (variable)
  "The slice of a variable named X_t, 0 for one without a slice."
  (let* ((name (symbol-name variable))
	 (p (position #\_ name)))
    (if p (parse-integer name :start (+ p 1)) 0)))

(defun ch4e14-root-cpt (node)
  (if (bn-node-parents node) (bn-node-cpt node) (cdr (first (bn-node-cpt node)))))

(defun ch4e14-policy-exact (net a time)
  "P(Pi, S_t | a_1:t) by enumeration, an alist ((p s) . probability)."
  (let ((e (loop for i from 1 to time collect (cons (ch4e14-var 'A i) (nth (- i 1) a))))
	(sub (bayes-net (loop for node in (bayes-net-nodes net)
			      when (<= (ch4e14-slice (bn-node-variable node)) time)
				collect (list (bn-node-variable node) (bn-node-parents node)
					      (ch4e14-root-cpt node)))))
	(st (ch4e14-var 'S time)))
    (loop for (p s) in *ch4e14-pairs*
	  collect (cons (list p s)
			(* (ch4e14-pt (enumeration-ask 'Pi (acons st s e) sub) p)
			   (ch4e14-pt (enumeration-ask st e sub) s))))))

(defun ch4e14-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(deftest exercises-ch4e14
  "Test the exercises new in the 4th edition, chapter 14"

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_1
  ;; 4e/14/OBJT
  "ch4e14-ex01: the distributions at times 0 to 7, by forward steps with no"
  "evidence, are the powers of the transition matrix; the first passages"
  "to B and to C are distributions; A is left at most once and C never"
  "left"
  ((setq ch4e14-chain (make-hmm :transition '((3/5 2/5 0) (0 3/10 7/10) (0 0 1))
				:sensor '((nil 1 1 1)) :prior '(1 0 0))))
  ((let ((beliefs (list '(1 0 0)))
	 (M (hmm-transition ch4e14-chain)))
     (dotimes (n 7)
       (setf beliefs (append beliefs (list (hmm-forward ch4e14-chain (car (last beliefs)) nil)))))
     (list (every #'(lambda (b) (= (reduce #'+ b) 1)) beliefs)
	   (loop for b in beliefs for n from 0
		 always (equal (ch4e14-matrix-power-row M n) b))
	   (every #'(lambda (target)
		      (let* ((absorbing (loop for row in M for i from 0
					      collect (if (= i target)
							  (loop for j below 3 collect (if (= j i) 1 0))
							row)))
			     (reached (loop for n below 30
					    collect (nth target (ch4e14-matrix-power-row absorbing n))))
			     (first (mapcar #'- (rest reached) reached)))
			(and (every #'(lambda (f) (>= f 0)) first)
			     (ch4e14-close? (reduce #'+ first) 1 1e-6))))
		  '(1 2))
	   (loop for (b c) on beliefs while c
		 always (and (>= (first b) (first c)) (<= (third b) (third c))))))
   '(t t t t))

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_2
  ;; 4e/14/STAD
  "ch4e14-ex02: the stationary distribution, as in the authors' answer"
  ((let* ((chain (make-hmm :transition '((0.25d0 0.75d0 0) (0.75d0 0 0.25d0) (0 0.5d0 0.5d0))
			   :sensor '((nil 1 1 1))))
	  (belief '(1 0 0)))
     (dotimes (i 200)
       (setf belief (hmm-forward chain belief nil)))
     (list (ch4e14-vectors-close? belief '(0.4d0 0.4d0 0.2d0))
	   (ch4e14-vectors-close? (hmm-predict chain belief) belief)))
   '(t t))

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_3
  ;; 4e/14/LIKL
  "ch4e14-ex03: the unnormalized forward message gives P(e_1:t), as"
  "enumeration on the unrolled net, and its normalization is the filtering"
  "message"
  ((let ((hmm (make-hmm :transition '((7/10 3/10) (3/10 7/10))
			:sensor '((t 9/10 1/5) (nil 1/10 4/5)) :prior '(1/2 1/2)))
	 (dbn (make-dynamic-bayes-net
	       :prior '((R () 1/2))
	       :transition '((R ((prev R)) (((t) . 7/10) ((nil) . 3/10)))
			     (U (R) (((t) . 9/10) ((nil) . 1/5)))))))
     (every #'(lambda (ev)
		(let* ((net (dbn-unroll dbn (length ev)))
		       (e (ch4e14-evidence 'U ev))
		       (likelihood (loop with l = 1
					 for time from 1 to (length ev)
					 do (setf l (* l (ch4e14-pt (enumeration-ask
								     (ch4e14-var 'U time)
								     (subseq e 0 (- time 1)) net)
								    (nth (- time 1) ev))))
					 finally (return l)))
		       (message (hmm-prior hmm)))
		  (dolist (u ev)
		    (setf message (mapcar #'* (hmm-sensor-vector hmm u) (hmm-predict hmm message))))
		  (and (= (forward-likelihood hmm ev) likelihood)
		       (equal (normalize-vector message) (hmm-filter hmm ev)))))
	    '((t) (t t) (t nil t) (nil nil t t))))
   t)

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_5
  ;; 4e/14/ELPS
  "ch4e14-ex05: filtering over the pair (X, Z) agrees with enumeration on"
  "the unrolled net: (i) X_t depends on X_t-1 and Z_t-1, Z_t on nothing,"
  "E_t on X_t and Z_t; (ii) Z_t depends on E_t-1, X_t on X_t-1 and Z_t, E_t"
  "on X_t and Z_t"
  ((ch4e14-seed 5))
  ((let* ((observations '(t nil nil t))
	  (px (ch4e14-boolean-cpt 2)) (pz (ch4e14-boolean-cpt 0)) (pe (ch4e14-boolean-cpt 2))
	  (first (make-dynamic-bayes-net
		  :prior `((X () 1/2) (Z () ,pz))
		  :transition `((X ((prev X) (prev Z)) ,px) (Z () ,pz) (E (X Z) ,pe))))
	  (qz (ch4e14-boolean-cpt 1)) (qx (ch4e14-boolean-cpt 2)) (qe (ch4e14-boolean-cpt 2))
	  (qz0 (ch4e14-random-p))
	  (second (make-dynamic-bayes-net
		   :prior `((Z () ,qz0) (X (Z) ,(ch4e14-boolean-cpt 1)) (E (X Z) ,qe))
		   :transition `((Z ((prev E)) ,qz) (X ((prev X) Z) ,qx) (E (X Z) ,qe))))
	  (transition-i #'(lambda (a b previous)
			    (declare (ignore previous))
			    (* (ch4e14-bern (apply #'ch4e14-cpt-value px a) (first b))
			       (ch4e14-bern pz (second b)))))
	  (transition-ii #'(lambda (a b previous)
			     (* (ch4e14-bern (ch4e14-cpt-value qz previous) (second b))
				(ch4e14-bern (ch4e14-cpt-value qx (first a) (second b)) (first b))))))
     (every #'(lambda (case)
		(destructuring-bind (dbn transition sensor-cpt e0) case
		  (let* ((steps (length observations))
			 (net (dbn-unroll dbn steps))
			 (given0 (when e0 (list (cons (ch4e14-var 'E 0) (eq e0 :true)))))
			 (e (append (ch4e14-evidence 'E observations) given0))
			 (net0 (dbn-unroll dbn 0))
			 (prior (loop for (a b) in *ch4e14-pairs*
				      collect (* (ch4e14-pt (enumeration-ask
							     (ch4e14-var 'X 0)
							     (acons (ch4e14-var 'Z 0) b given0) net0)
							    a)
						 (ch4e14-pt (enumeration-ask (ch4e14-var 'Z 0) given0 net0)
							    b))))
			 (belief (ch4e14-pair-filter
				  observations prior transition
				  #'(lambda (v b) (ch4e14-bern (apply #'ch4e14-cpt-value sensor-cpt b) v))
				  (when e0 (eq e0 :true)))))
		    (and (every #'(lambda (entry)
				    (destructuring-bind ((a b) . p) entry
				      (ch4e14-close?
				       p (* (ch4e14-pt (enumeration-ask
							(ch4e14-var 'X steps)
							(acons (ch4e14-var 'Z steps) b e) net)
						       a)
					    (ch4e14-pt (enumeration-ask (ch4e14-var 'Z steps) e net)
						       b)))))
				belief)
			 (ch4e14-close? (reduce #'+ belief :key #'cdr) 1)))))
	    (list (list first transition-i pe nil)
		  (list second transition-ii qe :true))))
   t)

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_6
  ;; 4e/14/TRFC
  "ch4e14-ex06: (a) the forward update of the authors' answer, normalized,"
  "agrees with enumeration; (b) the Viterbi update of the authors' answer"
  "gives the most likely sequence"
  ((ch4e14-seed 6))
  ((let* ((px (ch4e14-boolean-cpt 1)) (ps (ch4e14-boolean-cpt 2)) (pg (ch4e14-boolean-cpt 1))
	  (dbn (make-dynamic-bayes-net
		:prior '((X () 1/2))
		:transition `((X ((prev X)) ,px) (S ((prev X) X) ,ps) (G (X) ,pg))))
	  (observations '((t nil) (nil nil) (t t)))	; (S G) at each time
	  (steps (length observations)))
     (flet ((evidence (obs)
	      (loop for (s g) in obs for time from 1
		    append (list (cons (ch4e14-var 'S time) s) (cons (ch4e14-var 'G time) g))))
	    (px (y) (ch4e14-cpt-value px y))
	    (ps (y x) (ch4e14-cpt-value ps y x))
	    (pg (x) (ch4e14-cpt-value pg x)))
       (let ((belief '((t . 1/2) (nil . 1/2)))
	     (forward-ok t))
	 (loop for (s g) in observations for time from 1
	       do (let ((update (mapcar #'(lambda (x)
					    (cons x (loop for y in '(t nil)
							  sum (* (ch4e14-bern (ps y x) s)
								 (ch4e14-bern (pg x) g)
								 (ch4e14-bern (px y) x)
								 (cdr (assoc y belief))))))
					'(t nil))))
		    (setf belief (normalize-distribution update))
		    (unless (ch4e14-close? (ch4e14-pt belief)
					   (ch4e14-pt (enumeration-ask
						       (ch4e14-var 'X time)
						       (evidence (subseq observations 0 time))
						       (dbn-unroll dbn time))))
		      (setf forward-ok nil))))
	 (let ((m '((t . 1/2) (nil . 1/2)))
	       (back nil))
	   (loop for (s g) in observations
		 do (let ((best (mapcar #'(lambda (x)
					    (cons x (if (>= (* (ch4e14-bern (ps t x) s)
							       (ch4e14-bern (px t) x)
							       (cdr (assoc t m)))
							    (* (ch4e14-bern (ps nil x) s)
							       (ch4e14-bern (px nil) x)
							       (cdr (assoc nil m))))
							t nil)))
					'(t nil))))
		      (setf m (mapcar #'(lambda (x)
					  (let ((y (cdr (assoc x best))))
					    (cons x (* (ch4e14-bern (ps y x) s) (ch4e14-bern (pg x) g)
						       (ch4e14-bern (px y) x) (cdr (assoc y m))))))
				      '(t nil)))
		      (push best back)))
	   (let* ((path (list (if (>= (cdr (assoc t m)) (cdr (assoc nil m))) t nil)))
		  (net (dbn-unroll dbn steps))
		  (e (evidence observations))
		  (brute nil) (brute-p -1))
	     ;; BACK is newest first: follow it back from the last but one step
	     (dolist (best (butlast back))
	       (push (cdr (assoc (first path) best)) path))
	     (dolist (xs (ch4e14-rows (+ steps 1)))
	       (let* ((world (append e (loop for x in xs for time from 0
					     collect (cons (ch4e14-var 'X time) x))))
		      (p (reduce #'* (mapcar #'(lambda (node)
						 (bn-probability
						  node (event-value (bn-node-variable node) world) world))
					     (bayes-net-nodes net)))))
		 (when (> p brute-p) (setf brute xs brute-p p))))
	     (list forward-ok (equal path (rest brute))))))))
   '(t t))

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_12
  ;; 4e/14/PFDP
  "ch4e14-ex12: (a) the three sets of the authors' answer make S_4"
  "independent of S_2, S_3 alone not"
  ((ch4e14-seed 12))
  ((multiple-value-setq (ch4e14-policy ch4e14-pa ch4e14-ps) (ch4e14-policy-net 5)))
  ((let ((actions '(A_1 A_2 A_3)))
     (list (mapcar #'(lambda (given) (d-separated? 'S_4 'S_2 given ch4e14-policy))
		   (list (cons 'S_3 actions) '(Pi S_3) (append '(Pi S_3) actions)))
	   (d-separated? 'S_4 'S_2 '(S_3) ch4e14-policy)))
   '((t t t) nil))
  "(b) the recursion of the authors' answer; (c) the adapted particle"
  "filter of the authors' answer comes close to it"
  ((let* ((net ch4e14-policy)
	  (a '(t nil nil t t))
	  (pa #'(lambda (p s) (ch4e14-cpt-value ch4e14-pa p s)))
	  (ps #'(lambda (s a) (ch4e14-cpt-value ch4e14-ps s a)))
	  (message (ch4e14-policy-exact net a 1))
	  (recursion-ok t))
     (loop for time from 2 to 5
	   do (let ((update (loop for (p s) in *ch4e14-pairs*
				  collect (cons (list p s)
						(loop for y in '(t nil)
						      sum (* (cdr (assoc (list p y) message :test #'equal))
							     (ch4e14-bern (funcall pa p s) (nth (- time 1) a))
							     (ch4e14-bern (funcall ps y (nth (- time 2) a))
									  s)))))))
		(setf message (normalize-distribution update))
		(unless (every #'(lambda (entry target)
				   (ch4e14-close? (cdr entry) (cdr target)))
			       message (ch4e14-policy-exact net a time))
		  (setf recursion-ok nil))))
     (let* ((N 20000)
	    (prior-pi (ch4e14-root-cpt (bn-variable-node 'Pi net)))
	    (prior-s (ch4e14-root-cpt (bn-variable-node 'S_1 net)))
	    (particles (loop repeat N collect (list (< (random 1d0) prior-pi)
						    (< (random 1d0) prior-s)))))
       (setf particles (ch4e14-weighted-choices
			particles
			(mapcar #'(lambda (particle) (ch4e14-bern (apply pa particle) (first a)))
				particles)
			N))
       (loop for time from 2 to 5
	     do (setf particles (mapcar #'(lambda (particle)
					    (list (first particle)
						  (< (random 1d0)
						     (funcall ps (second particle) (nth (- time 2) a)))))
					particles))
		(setf particles (ch4e14-weighted-choices
				 particles
				 (mapcar #'(lambda (particle)
					     (ch4e14-bern (apply pa particle) (nth (- time 1) a)))
					 particles)
				 N)))
       (list recursion-ok
	     (< (abs (- (/ (count-if #'first particles) N)
			(+ (cdr (assoc '(t t) message :test #'equal))
			   (cdr (assoc '(t nil) message :test #'equal)))))
		0.02))))
   '(t t))

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_13
  ;; 4e/14/BATT
  "ch4e14-ex13: a linear-Gaussian version of the battery: the state is"
  "(Battery, 1), the battery drains at the rate r, and the meter reads it"
  "with standard deviation 0.1; the filter tracks the level better than the"
  "meter alone, and its variance shrinks"
  ((ch4e14-seed 13))
  ((let* ((r 0.01d0) (drift 0.005d0) (noise 0.1d0)
	  (model (make-kalman-model :transition `((1 ,(- r)) (0 1)) :sensor '((1 0))
				    :transition-noise `((,(* drift drift) 0) (0 0))
				    :sensor-noise `((,(* noise noise)))))
	  (level 1d0) (levels nil) (readings nil))
     (dotimes (i 60)
       (setf level (max (+ level (- r) (sample-gaussian 0 drift)) 0))
       (push level levels)
       (push (+ level (sample-gaussian 0 noise)) readings))
     (setf levels (nreverse levels) readings (nreverse readings))
     (let* ((estimates (kalman-filter model '(0.9d0 1) '((0.05d0 0) (0 0)) readings))
	    (filtered (mapcar #'(lambda (estimate) (first (car estimate))) estimates)))
       (flet ((mean-error (xs) (/ (loop for x in (nthcdr 10 xs) for l in (nthcdr 10 levels)
					sum (abs (- x l)))
				  50)))
	 (list (< (mean-error filtered) (/ (mean-error readings) 2))
	       (< (first (first (cdr (car (last estimates)))))
		  (first (first (cdr (first estimates)))))))))
   '(t t))

  ;; 4e14-Probabilistic-Reasoning-over-Time/ex_16
  ;; 4e/14/DRGT
  "ch4e14-ex16: with the CPTs read from the state diagrams, the two"
  "prediction steps, from the filtered drought, agree with enumeration"
  ((let* ((dbn (make-dynamic-bayes-net
		:prior '((D () 1/2) (R () 1/2))
		:transition '((D ((prev D)) (((t) . 9/10) ((nil) . 1/10)))
			      ;; P(+r_t | d_t, r_t-1)
			      (R (D (prev R)) (((t t) . 1/5) ((t nil) . 1/10) ((nil t) . 2/5)
					       ((nil nil) . 1/5))))))
	  (rains '(t nil nil t))
	  (time (length rains))
	  (e (ch4e14-evidence 'R rains))
	  (pd (enumeration-ask (ch4e14-var 'D time) e (dbn-unroll dbn time)))
	  (net (dbn-unroll dbn (+ time 1)))
	  (p-next (mapcar #'(lambda (d)
			      (cons d (loop for y in '(t nil)
					    sum (* (ch4e14-pt (enumeration-ask
							       (ch4e14-var 'D (+ time 1))
							       (list (cons (ch4e14-var 'D time) y)) net)
							      d)
						   (ch4e14-pt pd y)))))
			  '(t nil)))
	  (r-next (loop for d in '(t nil)
			sum (* (cdr (assoc d p-next))
			       (ch4e14-pt (enumeration-ask (ch4e14-var 'R (+ time 1))
							   (list (cons (ch4e14-var 'D (+ time 1)) d)
								 (cons (ch4e14-var 'R time) (car (last rains))))
							   net))))))
     (list (= (ch4e14-pt p-next) (ch4e14-pt (enumeration-ask (ch4e14-var 'D (+ time 1)) e net)))
	   (= r-next (ch4e14-pt (enumeration-ask (ch4e14-var 'R (+ time 1)) e net)))
	   (= r-next (ch4e14-pt (elimination-ask (ch4e14-var 'R (+ time 1)) e net)))))
   '(t t t))
  )
