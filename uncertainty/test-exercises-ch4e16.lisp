;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e16.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 16

(defun ch4e16-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) tolerance))

(defun ch4e16-pt (distribution &optional (value t))
  (cdr (assoc value distribution :test #'equal)))

(defun ch4e16-cartesian (lists)
  (if (null lists)
      (list nil)
    (loop for x in (first lists)
	  append (mapcar #'(lambda (rest) (cons x rest)) (ch4e16-cartesian (rest lists))))))

(defun ch4e16-meu (dn &optional e)
  (nth-value 1 (decision-network-best-action dn e)))

(defun ch4e16-vpi (dn variable &optional e)
  "VPI of VARIABLE given the evidence E in the decision network DN, by
  VALUE-OF-PERFECT-INFORMATION: the states are the events of the utility
  variables, with their posterior given E as belief, and the likelihood of
  a value of VARIABLE in a state is its probability given E and the state;
  the states that E excludes are left out."
  (let* ((bn (decision-network-bn dn))
	 (utility-variables (decision-network-utility-variables dn))
	 (states (mapcar #'(lambda (vals) (mapcar #'cons utility-variables vals))
			 (ch4e16-cartesian
			  (mapcar #'(lambda (v) (bn-node-values (bn-variable-node v bn)))
				  utility-variables))))
	 (belief (remove-if-not #'(lambda (pair) (plusp (cdr pair)))
		  (mapcar #'(lambda (s)
			     (cons s (let ((p 1) (given e))
				       (dolist (pair s p)
					 (when (zerop p) (return 0))
					 (setf p (* p (ch4e16-pt (enumeration-ask (car pair) given bn)
								 (cdr pair)))
					       given (cons pair given))))))
			 states))))
    (value-of-perfect-information
     (make-evidence-variable
      :name variable
      :values (bn-node-values (bn-variable-node variable bn))
      :likelihood #'(lambda (value s)
		      (ch4e16-pt (enumeration-ask variable (append s e) bn) value)))
     belief
     (decision-network-actions dn)
     (decision-network-utility dn))))

(defun ch4e16-vpi-by-meu (dn variable &optional e)
  "VPI as the expected MEU after observing VARIABLE minus the MEU now."
  (- (loop for (value . p) in (enumeration-ask variable e (decision-network-bn dn))
	   unless (zerop p)
	     sum (* p (ch4e16-meu dn (extend-event e variable value))))
     (ch4e16-meu dn e)))

(defun ch4e16-expected-cost (order p c)
  "The expected cost of digging the sites in ORDER until the treasure is
  found."
  (let ((total 0) (left 1))
    (dolist (j order total)
      (incf total (* left (nth j c)))
      (decf left (nth j p)))))

(defun ch4e16-permutations (list)
  (if (null list)
      (list nil)
    (loop for x in list
	  append (mapcar #'(lambda (p) (cons x p))
			 (ch4e16-permutations (remove x list :count 1))))))

(defun ch4e16-combinations (list k)
  (cond ((= k 0) (list nil))
	((null list) nil)
	(t (append (mapcar #'(lambda (c) (cons (first list) c))
			   (ch4e16-combinations (rest list) (- k 1)))
		   (ch4e16-combinations (rest list) k)))))

(defun ch4e16-monty (n k)
  "By enumeration over the door of the car (my first choice is door 0, and
  Monty opens K goat doors among the others, uniformly), the expected
  utilities of keeping and of switching to a uniformly chosen closed door,
  with car 1000 and goat 10."
  (let ((keep 0) (switch 0))
    (dotimes (car n)
      (let* ((goats (loop for d from 1 below n unless (= d car) collect d))
	     (opened (ch4e16-combinations goats k)))
	(dolist (doors opened)
	  (let ((weight (/ 1 n (length opened)))
		(closed (loop for d from 1 below n unless (member d doors) collect d)))
	    (incf keep (* weight (if (= car 0) 1000 10)))
	    (incf switch (* weight (loop for d in closed
					 sum (/ (if (= d car) 1000 10) (length closed)))))))))
    (values keep switch)))

(defun ch4e16-second-doors (n d)
  "The expected utility of opening D more doors and keeping the best one
  seen."
  (loop for car below n sum (* (/ 1 n) (if (<= car d) 1000 10))))

(defun ch4e16-seed (n)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state n))
  t)

(deftest exercises-ch4e16
  "Test the exercises new in the 4th edition, chapter 16"

  ;; 4e16-Making-Simple-Decisions/ex_5
  ;; 4e/16/188-VALE
  "ch4e16-ex05: (a), (b) the expectimax tree: the chance nodes average the"
  "leaves with P(R); (c)-(e) the posterior by Bayes' rule, and the VPI from"
  "the MEU after each reading; observing R itself is worth at least as much"
  "as smelling"
  ((setq ch4e16-cookie
	 (let ((payoff '(((eat t) . -100) ((eat nil) . 10) ((skip t) . 0) ((skip nil) . 0))))
	   (make-decision-network
	    :bn (bayes-net '((R () 1/10) (S (R) (((t) . 7/10) ((nil) . 1/5)))))
	    :decision 'eat :actions '(eat skip) :utility-variables '(R)
	    :utility #'(lambda (a event)
			 (cdr (assoc (list a (event-value 'R event)) payoff :test #'equal)))))))
  ((let* ((dn ch4e16-cookie)
	  (bn (decision-network-bn dn))
	  (eus (mapcar #'(lambda (a) (decision-network-expected-utility dn a nil))
		       '(eat skip))))
     (list (every #'ch4e16-close? eus (mapcar #'(lambda (a)
				  (loop for r in '(t nil)
					sum (* (ch4e16-pt (enumeration-ask 'R nil bn) r)
					       (funcall (decision-network-utility dn) a
							(list (cons 'R r))))))
			      '(eat skip)))
	   (ch4e16-close? (ch4e16-meu dn) (reduce #'max eus))
	   (every #'(lambda (s)
		      (flet ((ps (r) (bn-probability (bn-variable-node 'S bn) s (list (cons 'R r)))))
			(ch4e16-close? (ch4e16-pt (enumeration-ask 'R (list (cons 'S s)) bn))
			   (/ (* (ps t) 1/10) (+ (* (ps t) 1/10) (* (ps nil) 9/10))))))
		  '(t nil))
	   (let ((value (ch4e16-vpi-by-meu dn 'S)))
	     (and (ch4e16-close? (ch4e16-vpi dn 'S) value) (>= value 0)))
	   (>= (ch4e16-vpi dn 'R) (ch4e16-vpi dn 'S))))
   '(t t t t t))

  ;; 4e16-Making-Simple-Decisions/ex_6
  ;; 4e/16/HUNT
  "ch4e16-ex06: the order of the treasure-hunt algorithm, by P(E_j) / C(E_j),"
  "is optimal"
  ((ch4e16-seed 6))
  ((loop repeat 30
	 always (let* ((n 5)
		       (weights (loop repeat n collect (random 1d0)))
		       (p (mapcar #'(lambda (w) (/ w (reduce #'+ weights))) weights))
		       (c (loop repeat n collect (+ 1 (random 9d0))))
		       (best (reduce #'min (mapcar #'(lambda (order)
						       (ch4e16-expected-cost order p c))
						   (ch4e16-permutations (iota n)))))
		       (ratio (sort (iota n) #'> :key #'(lambda (j) (/ (nth j p) (nth j c))))))
		  (ch4e16-close? (ch4e16-expected-cost ratio p c) best)))
   t)

  ;; 4e16-Making-Simple-Decisions/ex_7
  ;; 4e/16/188-DSEP
  "ch4e16-ex07: the nodes d-separated from the parents of U have VPI 0;"
  "(b) with a constant utility every VPI is 0"
  ((ch4e16-seed 7))
  ((let* ((r #'(lambda () (+ 0.1d0 (random 0.8d0))))
	  (cpt1 #'(lambda () (list (cons '(t) (funcall r)) (cons '(nil) (funcall r)))))
	  (bn (bayes-net `((A () ,(funcall r)) (B (A) ,(funcall cpt1)) (C (A) ,(funcall cpt1))
			   (D () ,(funcall r))
			   (E (A D) ,(mapcar #'(lambda (k) (cons k (funcall r)))
					     '((t t) (t nil) (nil t) (nil nil)))))))
	  (table (mapcar #'(lambda (k) (cons k (- (random 20d0) 10)))
			 (ch4e16-cartesian '((act-t act-f) (t nil) (t nil)))))
	  (dn (make-decision-network
	       :bn bn :decision 'act :actions '(act-t act-f) :utility-variables '(B C)
	       :utility #'(lambda (a event)
			    (cdr (assoc (list a (event-value 'B event) (event-value 'C event))
					table :test #'equal)))))
	  (flat (make-decision-network
		 :bn bn :decision 'act :actions '(act-t act-f) :utility-variables '(B C)
		 :utility #'(lambda (a event) (declare (ignore a event)) 0))))
     (list (every #'(lambda (case)
		      (destructuring-bind (X given) case
			(and (d-separated? X (remove-if #'(lambda (p) (assoc p given)) '(B C))
					   (mapcar #'car given) bn)
			     (ch4e16-close? (ch4e16-vpi dn X given) 0)
			     (ch4e16-close? (ch4e16-vpi-by-meu dn X given) 0))))
		  '((D ()) (E ((A . t))) (A ((B . t) (C)))))
	   (every #'(lambda (X) (ch4e16-close? (ch4e16-vpi flat X) 0)) '(A B C D E))))
   '(t t))

  ;; 4e16-Making-Simple-Decisions/ex_9
  ;; 4e/16/188-MONT
  "ch4e16-ex09: (b) keeping is worth what it was worth without the offer,"
  "and switching more; (c) the value of the information is that of the"
  "best action after it; (d), (e) each door opened adds the same value, so"
  "its total grows linearly in d, and the largest d worth its price d^3 is"
  "the one where the cube passes the value"
  ((let ((n 6) (k 2))
     (multiple-value-bind (keep switch) (ch4e16-monty n k)
       (let* ((no-offer (loop for car below n sum (/ (if (= car 0) 1000 10) n)))
	      (gains (loop for d from 1 below n
			   collect (- (ch4e16-second-doors n d) (ch4e16-second-doors n (- d 1)))))
	      (worth (loop for d below n when (>= (* d (first gains)) (expt d 3)) collect d)))
	 (list (= keep no-offer) (> switch keep)
	       (> (- (max keep switch) no-offer) 0)
	       (= (length (remove-duplicates gains)) 1)
	       (loop for d from (+ (reduce #'max worth) 1) below n
		     always (< (* d (first gains)) (expt d 3)))
	       (= (first gains) (- (ch4e16-second-doors n 1) no-offer))))))
   '(t t t t t t))
  )
