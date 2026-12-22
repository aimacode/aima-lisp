;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch4e12.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 12

;;; Full joint distributions, events as alists ((variable . value) ...)

(defun ch4e12-joint (variables table)
  "A full joint distribution from an alist ((values-list . p) ...)."
  (make-joint-prob-dist :variables variables :table table))

(defun ch4e12-events (variables)
  "Every Boolean event of VARIABLES, true before false, the first variable
  varying slowest."
  (if (null variables)
      (list nil)
    (loop for value in '(t nil)
	  append (mapcar #'(lambda (e) (acons (first variables) value e))
			 (ch4e12-events (rest variables))))))

(defun ch4e12-prob (P event)
  "P(EVENT) for a partial event, by summing out the other variables."
  (let ((variables (joint-prob-dist-variables P)))
    (loop for (vals . p) in (joint-prob-dist-table P)
	  when (every #'(lambda (pair)
			  (equal (nth (position (car pair) variables) vals) (cdr pair)))
		      event)
	    sum p)))

(defun ch4e12-cond (P event given)
  (/ (ch4e12-prob P (append event given)) (ch4e12-prob P given)))

(defun ch4e12-close? (x y &optional (tolerance 1e-9))
  (<= (abs (- x y)) (* tolerance (max 1 (abs x) (abs y)))))

(defun ch4e12-holds? (P lhs rhs)
  "Is (LHS e) = (RHS e) for every complete event e of the Boolean joint P?"
  (every #'(lambda (e) (ch4e12-close? (funcall lhs e) (funcall rhs e)))
	 (ch4e12-events (joint-prob-dist-variables P))))

(defun ch4e12-joint-from-events (variables fn)
  "The joint whose entry for each Boolean event e of VARIABLES is (FN e)."
  (ch4e12-joint variables
		(mapcar #'(lambda (e) (cons (mapcar #'cdr e) (funcall fn e)))
			(ch4e12-events variables))))

(defun ch4e12-random-joint (variables &optional (scopes (list variables)))
  "A joint over Boolean VARIABLES, the normalized product of a random
  positive factor for each scope (one scope with all the variables, i.e., a
  generic joint, by default)."
  (let* ((factors (mapcar #'(lambda (scope)
			      (mapcar #'(lambda (e) (cons (mapcar #'cdr e)
							  (+ 0.1d0 (random 0.9d0))))
				      (ch4e12-events scope)))
			  scopes))
	 (weight #'(lambda (e)
		     (reduce #'* (mapcar #'(lambda (f scope)
					     (cdr (assoc (mapcar #'(lambda (v) (cdr (assoc v e)))
								 scope)
							 f :test #'equal)))
					 factors scopes))))
	 (total (reduce #'+ (mapcar weight (ch4e12-events variables)))))
    (ch4e12-joint-from-events variables
			      #'(lambda (e) (/ (funcall weight e) total)))))

(defun ch4e12-net-joint (net)
  "The full joint of a Bayesian network, the product of its CPTs."
  (let ((variables (bn-variables net)))
    (ch4e12-joint-from-events
     variables
     #'(lambda (e)
	 (reduce #'* (mapcar #'(lambda (node)
				 (bn-probability node (cdr (assoc (bn-node-variable node) e)) e))
			     (bayes-net-nodes net)))))))

(defun ch4e12-random-net-joint (spec)
  "The joint of a Boolean network with the given (variable parents) and
  random CPTs."
  (ch4e12-net-joint
   (bayes-net (mapcar #'(lambda (s)
			  (destructuring-bind (X parents) s
			    (list X parents
				  (if (null parents)
				      (+ 0.1d0 (random 0.8d0))
				    (mapcar #'(lambda (e) (cons (mapcar #'cdr e)
								(+ 0.1d0 (random 0.8d0))))
					    (ch4e12-events parents))))))
		      spec))))

(defun ch4e12-independent-given? (P X Y Z)
  "Are X and Y independent given every value of the variables Z?  By
  INDEPENDENT? on the slices of the joint."
  (every #'(lambda (z)
	     (independent? (list X Y)
			   (ch4e12-joint-from-events
			    (list X Y)
			    #'(lambda (e) (ch4e12-cond P e z)))))
	 (ch4e12-events Z)))

(defun ch4e12-p (P &rest names)
  "The function e -> P(the values of NAMES in e)."
  #'(lambda (e) (ch4e12-prob P (mapcar #'(lambda (n) (assoc n e)) names))))

(defun ch4e12-c (P names given)
  "The function e -> P(NAMES | GIVEN), with the values of e."
  #'(lambda (e) (ch4e12-cond P (mapcar #'(lambda (n) (assoc n e)) names)
			     (mapcar #'(lambda (n) (assoc n e)) given))))

(defun ch4e12-times (&rest fns)
  #'(lambda (e) (reduce #'* (mapcar #'(lambda (f) (funcall f e)) fns))))

(defun ch4e12-dist-value (value distribution)
  (cdr (assoc value distribution :test #'equal)))

;;; The networks of the exercises, with rational CPTs

(defun ch4e12-chain ()
  (bayes-net '((A () 4/5) (B (A) (((t) . 9/10) ((nil) . 3/5)))
	       (C (B) (((t) . 4/5) ((nil) . 4/5))) (D (C) (((t) . 1/4) ((nil) . 1/2))))))

(defun ch4e12-coins ()
  (bayes-net
   (cons '(Coin () ((1 . 1/3) (2 . 1/3) (3 . 1/3)) (1 2 3))
	 (mapcar #'(lambda (flip)
		     (list flip '(Coin)
			   (mapcar #'(lambda (c h) (cons (list c) (list (cons 'heads h)
									(cons 'tails (- 1 h)))))
				   '(1 2 3) '(1/2 1/4 3/4))
			   '(heads tails)))
		 '(Flip1 Flip2 Flip3)))))

(defun ch4e12-fishing ()
  (bayes-net
   '((F () 1/10)
     (W (F) (((t) . 1/5) ((nil) . 1/2)))
     (C (F) (((t) . ((none . 3/10) (some . 2/5) (lots . 3/10)))
	     ((nil) . ((none . 7/10) (some . 1/5) (lots . 1/10))))
      (none some lots))
     (R (F) (((t) . 1/10) ((nil) . 2/5))))))

(defun ch4e12-good-day (net r c w)
  (ch4e12-dist-value t (enumeration-ask 'F (list (cons 'R r) (cons 'C c) (cons 'W w)) net)))

(defun ch4e12-independent-slice? (cells)
  "Are B and C independent in the slice CELLS, an alist ((b c) . p), all
  positive?"
  (and (every #'(lambda (cell) (> (cdr cell) 0)) cells)
       (independent? '(B C) (ch4e12-joint '(B C) cells) 0)))

(deftest exercises-ch4e12
  "Test the exercises new in the 4th edition, chapter 12"

  ;; 4e12-Quantifying-Uncertainty/ex_4
  ;; 4e/12/UXYI
  "ch4e12-ex04: one completion of the table makes X and Y independent; it"
  "sums to 1, and P(x | y) = P(x)"
  ((setq ch4e12-found
	 (loop for k from 0 to 20
	       for a = (/ k 100)
	       for P = (ch4e12-joint '(X Y) `(((t t) . 3/5) ((t nil) . 1/5)
					      ((nil t) . ,a) ((nil nil) . ,(- 1/5 a))))
	       when (independent? '(X Y) P 0) collect P)))
  ((length ch4e12-found) 1)
  ((let ((P (first ch4e12-found)))
     (list (reduce #'+ (joint-prob-dist-table P) :key #'cdr)
	   (= (prob-dist-probability (enumerate-joint-ask 'X '((Y . t)) P) t)
	      (prob-dist-probability (enumerate-joint-ask 'X nil P) t))))
   '(1 t))

  ;; 4e12-Quantifying-Uncertainty/ex_5
  ;; 4e/12/UXYS
  "ch4e12-ex05: the marginals of X and Y from the given entries, as in the"
  "authors' answer, and the entries of the independent joint they make"
  ((let* ((g11 1/4) (g12 1/16) (g21 1/6)
	  (x3 1/6)
	  (ratio (/ g11 g21))
	  (x2 (/ (- 1 x3) (+ ratio 1)))
	  (PX (list (* ratio x2) x2 x3))
	  (PY (list (/ g11 (first PX)) (/ g12 (first PX)))))
     (setq ch4e12-PX PX
	   ch4e12-PY (append PY (list (- 1 (first PY) (second PY)))))
     (list ch4e12-PX ch4e12-PY))
   '((1/2 1/3 1/6) (1/2 1/8 3/8)))
  ((let ((P (ch4e12-joint '(X Y)
			  (loop for x from 1 to 3
				append (loop for y from 1 to 3
					     collect (cons (list x y) (* (nth (- x 1) ch4e12-PX)
									 (nth (- y 1) ch4e12-PY))))))))
     (list (mapcar #'(lambda (k) (joint-prob-dist-probability P k)) '((1 1) (1 2) (2 1) (2 2)))
	   (independent? '(X Y) P 0)
	   (mapcar #'(lambda (k) (joint-prob-dist-probability P k))
		   '((1 3) (2 3) (3 1) (3 2) (3 3)))))
   '((1/4 1/16 1/6 1/24) t (3/16 1/8 1/12 1/48 1/16)))

  ;; 4e12-Quantifying-Uncertainty/ex_6
  ;; 4e/12/UAIB
  "ch4e12-ex06: (a) one completion makes A and B independent, the table"
  "summing to 1"
  ((let ((found (loop for k from 0 to 100
		      for x = (/ k 100)
		      for y = (- 3/5 x)
		      when (and (>= y 0)
				(independent? '(A B) (ch4e12-joint '(A B)
								  `(((0 0) . 1/10) ((0 1) . 3/10)
								    ((1 0) . ,x) ((1 1) . ,y)))
					      0))
			collect (list x y))))
     (list (length found) (+ 1/10 3/10 (first (first found)) (second (first found)))))
   '(1 1))
  "(b) B and C independent given A, the table summing to 1: x fixes the"
  "slice A = 0, and then y (with z = what is left) the slice A = 1"
  ((let* ((known '(((0 0 0) . 1/100) ((0 0 1) . 2/100) ((0 1 0) . 3/100)
		   ((1 0 0) . 1/100) ((1 0 1) . 1/10)))
	  (k (lambda (key) (cdr (assoc key known :test #'equal))))
	  (grid (loop for i from 0 to 100 collect (/ i 100)))
	  (xs (remove-if-not
	       #'(lambda (x)
		   (ch4e12-independent-slice?
		    `(((0 0) . ,(funcall k '(0 0 0))) ((0 1) . ,(funcall k '(0 0 1)))
		      ((1 0) . ,(funcall k '(0 1 0))) ((1 1) . ,x))))
	       grid))
	  (left (- 1 (reduce #'+ known :key #'cdr) (first xs)))
	  (ys (remove-if-not
	       #'(lambda (y)
		   (ch4e12-independent-slice?
		    `(((0 0) . ,(funcall k '(1 0 0))) ((0 1) . ,(funcall k '(1 0 1)))
		      ((1 0) . ,y) ((1 1) . ,(- left y)))))
	       grid))
	  (P (ch4e12-joint '(A B C)
			   (append known `(((0 1 1) . ,(first xs)) ((1 1 0) . ,(first ys))
					   ((1 1 1) . ,(- left (first ys))))))))
     (list (length xs) (length ys)
	   (reduce #'+ (joint-prob-dist-table P) :key #'cdr)
	   (every #'(lambda (a)
		      (independent? '(B C)
				    (ch4e12-joint
				     '(B C)
				     (loop for b in '(0 1)
					   append (loop for c in '(0 1)
							collect (cons (list b c)
								      (joint-prob-dist-probability
								       P (list a b c))))))
				    0))
		  '(0 1))))
   '(1 1 1 t))

  ;; 4e12-Quantifying-Uncertainty/ex_7
  ;; 4e/12/UTAB
  "ch4e12-ex07: (a), (b) the chain rule and the sum over A, by enumeration,"
  "match the joint; (d) with the independences of the chain, the joint is"
  "the product of the CPTs; elimination agrees with enumeration"
  ((let* ((chain (ch4e12-chain))
	  (P (ch4e12-net-joint chain))
	  (event '((A . t) (B . nil) (C . t) (D . t))))
     (list (= (ch4e12-prob P '((A . t) (B . nil)))
	      (* (ch4e12-dist-value t (enumeration-ask 'A nil chain))
		 (ch4e12-dist-value nil (enumeration-ask 'B '((A . t)) chain))))
	   (= (ch4e12-prob P '((B . t))) (ch4e12-dist-value t (enumeration-ask 'B nil chain)))
	   (= (ch4e12-prob P event)
	      (reduce #'* (mapcar #'(lambda (node value) (bn-probability node value event))
				  (bayes-net-nodes chain) '(t nil t t))))
	   (every #'(lambda (e) (equal (enumeration-ask 'C e chain) (elimination-ask 'C e chain)))
		  '(() ((D . t)) ((A . t) (D . nil))))))
   '(t t t t))

  ;; 4e12-Quantifying-Uncertainty/ex_8
  ;; 4e/12/UTFA
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 8)) t))
  ((setq ch4e12-P8 (ch4e12-random-joint '(A B C))))
  "ch4e12-ex08: the identities that hold, as in the authors' answer"
  ((let* ((P ch4e12-P8)
	  (ABC (ch4e12-p P 'A 'B 'C))
	  (identities
	   (list
	    (list 'i (ch4e12-p P 'A 'B) (ch4e12-times (ch4e12-p P 'A) (ch4e12-p P 'B)))
	    (list 'ii (ch4e12-c P '(A) '(B)) (ch4e12-times (ch4e12-p P 'A) (ch4e12-p P 'B)))
	    (list 'iii (ch4e12-p P 'A 'B)
		  #'(lambda (e) (- (* (funcall (ch4e12-p P 'A) e) (funcall (ch4e12-p P 'B) e))
				   (funcall (ch4e12-c P '(A) '(B)) e))))
	    (list 'iv ABC (ch4e12-times (ch4e12-c P '(A) '(B C)) (ch4e12-c P '(B) '(C))
					(ch4e12-p P 'C)))
	    (list 'v ABC (ch4e12-times (ch4e12-c P '(C) '(A B)) (ch4e12-p P 'A) (ch4e12-p P 'B)))
	    (list 'vi ABC (ch4e12-times (ch4e12-c P '(A) '(B)) (ch4e12-c P '(B) '(C))
					(ch4e12-p P 'C)))
	    (list 'vii ABC (ch4e12-times (ch4e12-c P '(A) '(B C)) (ch4e12-c P '(B) '(A C))
					 (ch4e12-c P '(C) '(A B))))
	    (list 'viii ABC (ch4e12-times (ch4e12-c P '(C B) '(A)) (ch4e12-p P 'A)))
	    (list 'ix ABC (ch4e12-times (ch4e12-c P '(C) '(A B)) (ch4e12-p P 'A 'B)))
	    (list 'x (ch4e12-p P 'A 'B)
		  #'(lambda (e)
		      (loop for v in '(t nil)
			    sum (* (ch4e12-cond P (list (assoc 'A e)) (list (assoc 'B e) (cons 'C v)))
				   (ch4e12-cond P (list (assoc 'B e)) (list (cons 'C v)))
				   (ch4e12-prob P (list (cons 'C v))))))))))
     (loop for (key lhs rhs) in identities
	   when (ch4e12-holds? P lhs rhs) collect key))
   '(iv viii ix x))
  "(vii): the product is P(A,B,C)^3 / (P(A,B) P(A,C) P(B,C)); the authors'"
  "answer writes 3 P(A,B,C) in the numerator"
  ((let ((P ch4e12-P8))
     (ch4e12-holds? P (ch4e12-times (ch4e12-c P '(A) '(B C)) (ch4e12-c P '(B) '(A C))
				    (ch4e12-c P '(C) '(A B)))
		    #'(lambda (e)
			(/ (expt (funcall (ch4e12-p P 'A 'B 'C) e) 3)
			   (* (funcall (ch4e12-p P 'A 'B) e) (funcall (ch4e12-p P 'A 'C) e)
			      (funcall (ch4e12-p P 'B 'C) e))))))
   t)
  "(xi) true, as in the authors' answer; (xii) and (xiii) are true as well"
  "(the authors' answer says false): Y independent of (X, Z), or all three"
  "independent, gives X independent of Y given Z"
  ((list (every #'(lambda (scopes)
		    (ch4e12-independent-given? (ch4e12-random-joint '(X Y Z) scopes) 'X 'Y '(Z)))
		'(((X Z) (Y Z)) ((X Z) (Y)) ((X) (Y) (Z))))
	 (ch4e12-independent-given? (ch4e12-random-joint '(X Y Z)) 'X 'Y '(Z)))
   '(t nil))

  ;; 4e12-Quantifying-Uncertainty/ex_9
  ;; 4e/12/UABC
  "ch4e12-ex09: the distributions of (a), (b) and (e) built from factors"
  "satisfy their assumptions, which INDEPENDENT? recognizes, and a generic"
  "joint does not; every conditional of the generic joint sums to 1"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 9)) t))
  ((let* ((a (ch4e12-random-joint '(A B C) '((A) (B C))))
	  (b (ch4e12-random-joint '(A B C) '((A C) (B C))))
	  (generic (ch4e12-random-joint '(A B C))))
     (list (ch4e12-independent-given? a 'A 'B '(C))
	   (independent? '(A C) (ch4e12-joint-from-events
				 '(A C) #'(lambda (e) (ch4e12-prob a e))))
	   (ch4e12-independent-given? b 'A 'B '(C))
	   (ch4e12-independent-given? generic 'A 'B '(C))
	   (ch4e12-independent-given? generic 'A 'B nil)
	   (every #'(lambda (given)
		      (ch4e12-close? 1 (loop for v in '(t nil)
					     sum (ch4e12-cond generic (list (cons 'A v)) given))))
		  (ch4e12-events '(B C)))))
   '(t t t nil nil t))

  ;; 4e12-Quantifying-Uncertainty/ex_10
  ;; 4e/12/UEQV
  "ch4e12-ex10: (b) P(B | A, C) from P(A), P(B | A), P(C | A, B), as in the"
  "authors' answer; (c) with A and B independent, P(C) = sum_a P(a | B)"
  "P(C | a), as in the authors' answer"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 10)) t))
  ((let* ((P (ch4e12-random-joint '(A B C)))
	  (Q (ch4e12-random-net-joint '((A ()) (B ()) (C (A B))))))
     (flet ((term (e v)
	      (* (ch4e12-prob P (list (assoc 'A e)))
		 (ch4e12-cond P (list (cons 'B v)) (list (assoc 'A e)))
		 (ch4e12-cond P (list (assoc 'C e)) (list (assoc 'A e) (cons 'B v))))))
       (list (ch4e12-holds? P (ch4e12-c P '(B) '(A C))
			    #'(lambda (e) (/ (term e (cdr (assoc 'B e)))
					     (+ (term e t) (term e nil)))))
	     (ch4e12-holds? Q (ch4e12-p Q 'C)
			    #'(lambda (e)
				(loop for v in '(t nil)
				      sum (* (ch4e12-cond Q (list (cons 'A v)) (list (assoc 'B e)))
					     (ch4e12-cond Q (list (assoc 'C e))
							  (list (cons 'A v))))))))))
   '(t t))

  ;; 4e12-Quantifying-Uncertainty/ex_11
  ;; 4e/12/USRV
  "ch4e12-ex11: distributions with the independences of a chain, a fork and"
  "a collider: INDEPENDENT? tells which of them hold, and none holds on a"
  "generic joint"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 11)) t))
  ((let ((chain (ch4e12-random-joint '(A B C) '((A B) (B C))))
	 (collider (ch4e12-random-net-joint '((A ()) (C ()) (B (A C)))))
	 (generic (ch4e12-random-joint '(A B C))))
     (list (ch4e12-independent-given? chain 'A 'C '(B))
	   (ch4e12-independent-given? chain 'A 'C nil)
	   (ch4e12-independent-given? collider 'A 'C nil)
	   (ch4e12-independent-given? collider 'A 'C '(B))
	   (ch4e12-independent-given? generic 'A 'C '(B))
	   (ch4e12-independent-given? generic 'A 'C nil)))
   '(t nil t nil nil nil))

  ;; 4e12-Quantifying-Uncertainty/ex_12
  ;; 4e/12/USPT
  "ch4e12-ex12: (i) P(b | D), (ii) P(A), (iii) P(A | D), as in the authors'"
  "answer"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 12)) t))
  ((let ((P (ch4e12-random-joint '(A B C D))))
     (flet ((p (event &optional given) (ch4e12-cond P event given)))
       (flet ((num (e a)
		(loop for b in '(t nil)
		      sum (* (p (list (cons 'A a)) (list (cons 'B b) (assoc 'D e)))
			     (p (list (cons 'B b)) (list (assoc 'D e)))
			     (p (list (assoc 'D e)))))))
	 (list
	  (ch4e12-holds? P #'(lambda (e)
			       (loop for a in '(t nil)
				     sum (* (p (list (cons 'A a)) (list (assoc 'D e)))
					    (p (list (assoc 'B e)) (list (cons 'A a) (assoc 'D e))))))
			 #'(lambda (e) (p (list (assoc 'B e)) (list (assoc 'D e)))))
	  (ch4e12-holds? P #'(lambda (e)
			       (loop for (b c d) in '((t t t) (t t nil) (t nil t) (t nil nil)
						      (nil t t) (nil t nil) (nil nil t)
						      (nil nil nil))
				     sum (* (p (list (assoc 'A e)))
					    (p (list (cons 'B b)) (list (assoc 'A e)))
					    (p (list (cons 'C c)) (list (assoc 'A e) (cons 'B b)))
					    (p (list (cons 'D d))
					       (list (assoc 'A e) (cons 'B b) (cons 'C c))))))
			 #'(lambda (e) (p (list (assoc 'A e)))))
	  (ch4e12-holds? P #'(lambda (e) (/ (num e (cdr (assoc 'A e)))
					    (+ (num e t) (num e nil))))
			 #'(lambda (e) (p (list (assoc 'A e)) (list (assoc 'D e)))))))))
   '(t t t))

  ;; 4e12-Quantifying-Uncertainty/ex_13
  ;; 4e/12/UFPM
  "ch4e12-ex13: (a) Friendly -> Night; (b) Attic -> Fuzzy: the"
  "P(fuzzy | basement) that gives P(fuzzy) = 0.8, by search"
  ((let* ((net (bayes-net '((Friendly () 3/4) (Night (Friendly) (((t) . 1/10) ((nil) . 1))))))
	  (posterior (enumeration-ask 'Friendly '((Night . t)) net)))
     (list (= (ch4e12-dist-value t posterior)
	      (ch4e12-dist-value t (elimination-ask 'Friendly '((Night . t)) net)))
	   (+ (ch4e12-dist-value t posterior) (ch4e12-dist-value nil posterior))))
   '(t 1))
  ((let ((found (loop for k from 0 to 100
		      for net = (bayes-net `((Attic () 1/2)
					     (Fuzzy (Attic) (((t) . 1) ((nil) . ,(/ k 100))))))
		      when (= (ch4e12-dist-value t (enumeration-ask 'Fuzzy nil net)) 4/5)
			collect net)))
     (list (length found)
	   (ch4e12-dist-value t (enumeration-ask 'Fuzzy '((Attic . t)) (first found)))))
   '(1 1))

  ;; 4e12-Quantifying-Uncertainty/ex_14
  ;; 4e/12/UBRV2
  "ch4e12-ex14: as in the authors' answer"
  ((setq ch4e12-x (/ (- 3/4 (* 1 1/2)) 1/2)) 1/2)
  ((ch4e12-dist-value t (enumeration-ask
			 'B nil (bayes-net `((A () 1/2) (B (A) (((t) . 1) ((nil) . ,ch4e12-x)))))))
   3/4)

  ;; 4e12-Quantifying-Uncertainty/ex_15
  ;; 4e/12/UHHT
  "ch4e12-ex15: the posterior of coin 3, as in the authors' answer"
  ((let ((evidence '((Flip1 . heads) (Flip2 . heads) (Flip3 . tails))))
     (list (ch4e12-dist-value 3 (enumeration-ask 'Coin evidence (ch4e12-coins)))
	   (ch4e12-dist-value 3 (elimination-ask 'Coin evidence (ch4e12-coins)))))
   '(9/20 9/20))

  ;; 4e12-Quantifying-Uncertainty/ex_17
  ;; 4e/12/FISH
  "ch4e12-ex17: (i) and (ii) as in the authors' answer, which rounds them to"
  ".005 and .4; (iii) the authors' answer gives .04, taking P(R = true |"
  "F = false) = .9 for .4 (all in units of 1/10000)"
  ((let ((net (ch4e12-fishing)))
     (mapcar #'(lambda (rcw) (round (* 10000 (apply #'ch4e12-good-day net rcw))))
	     '((t none t) (nil lots nil) (t some nil))))
   '(47 4444 816))
  "(b) P(R) and P(R | C, W) as sums over F, as in the authors' answer"
  ((let ((net (ch4e12-fishing))
	 (pf '((t . 1/10) (nil . 9/10)))
	 (pr '((t . 1/10) (nil . 2/5)))
	 (pc '((t . 2/5) (nil . 1/5)))
	 (pw '((t . 4/5) (nil . 1/2))))	; P(W = false | F)
     (flet ((v (alist f) (cdr (assoc f alist))))
       (list (= (ch4e12-dist-value t (enumeration-ask 'R nil net))
		(loop for f in '(t nil) sum (* (v pr f) (v pf f))))
	     (= (ch4e12-dist-value t (enumeration-ask 'R '((C . some) (W . nil)) net))
		(/ (loop for f in '(t nil) sum (* (v pf f) (v pr f) (v pc f) (v pw f)))
		   (loop for f in '(t nil) sum (* (v pf f) (v pc f) (v pw f))))))))
   '(t t))
  )
