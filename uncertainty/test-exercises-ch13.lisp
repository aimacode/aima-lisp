;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch13.lisp

;;;; Tests of the exercises of chapter 13

;;; Sums over the entries of a full joint distribution

(defun ch13-joint-sum (joint pred)
  "The sum of the entries of the full JOINT distribution whose atomic
  event, an alist of (variable . value) pairs, satisfies PRED."
  (let ((vars (joint-prob-dist-variables joint)))
    (loop for entry in (joint-prob-dist-table joint)
	  when (funcall pred (mapcar #'cons vars (car entry)))
	    sum (cdr entry))))

(defun ch13-holds (variable)
  "A predicate on atomic events: is VARIABLE true?"
  #'(lambda (event) (cdr (assoc variable event))))

(defun ch13-and (&rest preds)
  #'(lambda (event) (every #'(lambda (p) (funcall p event)) preds)))

(defun ch13-or (&rest preds)
  #'(lambda (event) (some #'(lambda (p) (funcall p event)) preds)))

(defun ch13-conditional (joint query evidence)
  "P(QUERY | EVIDENCE), both predicates on atomic events, from the entries."
  (/ (ch13-joint-sum joint (ch13-and query evidence))
     (ch13-joint-sum joint evidence)))

(defun ch13-add-variable (joint name fn)
  "JOINT with one more variable NAME, whose value in each atomic event is
  T when (FN event) is true and NIL otherwise.  This lets ENUMERATE-JOINT-ASK
  condition on a disjunction, as evidence NAME = T."
  (let ((vars (joint-prob-dist-variables joint)))
    (make-joint-prob-dist
     :variables (append vars (list name))
     :table (mapcar #'(lambda (entry)
			(cons (append (car entry)
				      (list (if (funcall fn (mapcar #'cons vars
								    (car entry)))
						t nil)))
			      (cdr entry)))
		    (joint-prob-dist-table joint)))))

(defun ch13-joint-p (query-variable evidence joint)
  "P(QUERY-VARIABLE = T | EVIDENCE) by ENUMERATE-JOINT-ASK."
  (prob-dist-probability (enumerate-joint-ask query-variable evidence joint) t))

;;; Two-node networks: a hypothesis and an observation

(defun ch13-two-node-net (prior p-true p-false)
  "The network H -> O with P(h) = PRIOR, P(o | h) = P-TRUE and
  P(o | not h) = P-FALSE."
  (bayes-net `((h () ,prior)
	       (o (h) (((t) . ,p-true) ((nil) . ,p-false))))))

(defun ch13-bayes-rule (prior p-true p-false)
  "P(h | o) by Bayes' rule, written out."
  (/ (* prior p-true)
     (+ (* prior p-true) (* (- 1 prior) p-false))))

(defun ch13-posterior (prior p-true p-false)
  "P(h | o) by ENUMERATION-ASK on the two-node network."
  (probability-of t (enumeration-ask 'h '((o . t))
				     (ch13-two-node-net prior p-true p-false))))

;;; A bag of N coins, one of them fake, and K flips that all come up heads

(defun ch13-flip (i)
  (intern (format nil "CH13-HEADS-~D" i)))

(defun ch13-fake-coin-net (n k)
  (bayes-net (cons `(fake () ,(/ 1 n))
		   (loop for i from 1 to k
			 collect `(,(ch13-flip i) (fake)
				   (((t) . 1) ((nil) . 1/2)))))))

(defun ch13-fake-coin-posterior (n k)
  (probability-of t (enumeration-ask 'fake
				     (loop for i from 1 to k
					   collect (cons (ch13-flip i) t))
				     (ch13-fake-coin-net n k))))

;;; A naive Bayes network with a three-valued cause

(defparameter *ch13-cause-prior* '((flu . 1/5) (cold . 3/10) (healthy . 1/2)))

(defparameter *ch13-effects*
  '((fever (flu . 9/10) (cold . 1/5) (healthy . 1/50))
    (cough (flu . 1/2) (cold . 7/10) (healthy . 1/10))
    (ache (flu . 4/5) (cold . 3/10) (healthy . 1/20))
    (sneeze (flu . 1/5) (cold . 9/10) (healthy . 1/10)))
  "For each effect, P(effect = T | cause) for each value of the cause.")

(defun ch13-naive-bayes-net ()
  (bayes-net
   (cons (list 'cause () *ch13-cause-prior* (mapcar #'car *ch13-cause-prior*))
	 (mapcar #'(lambda (effect)
		     (list (first effect) '(cause)
			   (mapcar #'(lambda (pair) (cons (list (car pair)) (cdr pair)))
				   (rest effect))))
		 *ch13-effects*))))

(defun ch13-naive-bayes-posterior (evidence)
  "The normalized product of the prior of each cause and of the likelihoods
  of the observed effects only, written out."
  (normalize-distribution
   (mapcar #'(lambda (prior)
	       (cons (car prior)
		     (* (cdr prior)
			(reduce #'* (mapcar #'(lambda (obs)
						(let ((p (cdr (assoc (car prior)
								     (rest (assoc (car obs)
										  *ch13-effects*))))))
						  (if (cdr obs) p (- 1 p))))
					    evidence)))))
	   *ch13-cause-prior*)))

;;; Pits in the frontier squares of the wumpus world

(defun ch13-pit-joint (p)
  "The joint distribution of pits in the frontier squares [1,3], [2,2] and
  [3,1], each present with probability P, with a variable OK that is T when
  the pits explain the breezes in [1,2] and [2,1]."
  (let ((table nil))
    (dolist (p13 '(t nil))
      (dolist (p22 '(t nil))
	(dolist (p31 '(t nil))
	  (push (cons (list p13 p22 p31
			    (if (and (or p13 p22) (or p22 p31)) t nil))
		      (* (if p13 p (- 1 p)) (if p22 p (- 1 p)) (if p31 p (- 1 p))))
		table))))
    (make-joint-prob-dist :variables '(p13 p22 p31 ok) :table (nreverse table))))

;;; Joint distributions over three Boolean variables A, B, C

(defun ch13-abc-joint (weight)
  "The joint over A, B, C whose entry for (a b c) is (WEIGHT a b c),
  normalized."
  (let* ((events (all-assignments '(a b c)))
	 (total (reduce #'+ events :key #'(lambda (v) (apply weight v)))))
    (make-joint-prob-dist
     :variables '(a b c)
     :table (mapcar #'(lambda (v) (cons v (/ (apply weight v) total))) events))))

(defun ch13-random-abc-joint ()
  (let ((weights (loop repeat 8 collect (+ 0.05d0 (random 0.95d0)))))
    (ch13-abc-joint #'(lambda (a b c)
			(nth (position (list a b c) (all-assignments '(a b c))
				       :test #'equal)
			     weights)))))

;;; A toy bag-of-words corpus: one Boolean (0/1) attribute per word

(defparameter *ch13-words* '(ball goal team vote law party))

(defun ch13-document (words &optional topic)
  "The example of a document that contains WORDS, of category TOPIC."
  (append (when topic (list (cons 'topic topic)))
	  (mapcar #'(lambda (w) (cons w (if (member w words) 1 0))) *ch13-words*)))

(defparameter *ch13-corpus*
  (make-learning-problem
   :attributes (mapcar #'(lambda (w) (list w 0 1)) *ch13-words*)
   :goals '((topic sport politics))
   :examples (append
	      (mapcar #'(lambda (ws) (ch13-document ws 'sport))
		      '((ball goal) (ball team) (goal team party) (ball goal team)))
	      (mapcar #'(lambda (ws) (ch13-document ws 'politics))
		      '((vote law) (vote party) (ball law party) (vote law party))))))

;;; Pits in the 4x4 wumpus world after visiting [1,1], [1,2] and [2,1],
;;; with breezes in [1,2] and [2,1]

(defun ch13-square (x y)
  (intern (format nil "P~D~D" x y)))

(defparameter *ch13-unknown*
  (loop for x from 1 to 4
	nconc (loop for y from 1 to 4
		    unless (member (list x y) '((1 1) (1 2) (2 1)) :test #'equal)
		      collect (ch13-square x y)))
  "The 13 squares that may hold a pit.")

(defun ch13-pit-placements (squares weight)
  "The placements of pits in SQUARES (lists of T/NIL) of positive (WEIGHT
  placement), with their weights."
  (loop for pits in (all-assignments squares)
	for w = (funcall weight pits)
	when (plusp w) collect (cons pits w)))

(defun ch13-breezes (squares pits)
  "The breezes in [1,2] and [2,1] that the pits imply."
  (flet ((has (s) (nth (position s squares) pits)))
    (list (if (or (has 'p13) (has 'p22)) t nil)
	  (if (or (has 'p22) (has 'p31)) t nil))))

(defun ch13-pits-joint (squares weight)
  "The joint over the pits of SQUARES and the breezes B12, B21."
  (make-joint-prob-dist
   :variables (append squares '(b12 b21))
   :table (mapcar #'(lambda (entry)
		      (cons (append (car entry) (ch13-breezes squares (car entry)))
			    (cdr entry)))
		  (ch13-pit-placements squares weight))))

(defun ch13-count-pits (squares weight target)
  "P(pit in TARGET | both breezes), by summing the weights of the
  placements that explain the breezes, written out."
  (let ((num 0) (den 0))
    (dolist (entry (ch13-pit-placements squares weight) (/ num den))
      (when (every #'identity (ch13-breezes squares (car entry)))
	(incf den (cdr entry))
	(when (nth (position target squares) (car entry))
	  (incf num (cdr entry)))))))

(defun ch13-exactly-3 (pits)
  (if (= (count t pits) 3) 1 0))

(defun ch13-independent (p)
  #'(lambda (pits) (reduce #'* (mapcar #'(lambda (x) (if x p (- 1 p))) pits))))

;;; Ex. 13.31: the probabilistic hybrid wumpus agent

(defun ch13-danger-by-enumeration (observations candidates)
  "An alist (square . P(pit or wumpus)) over the CANDIDATES, from the full
  joint distribution of the pits of the frontier (Section 13.6) asked with
  ENUMERATE-JOINT-ASK, and by counting the squares of the wumpus that agree
  with the stenches.  OBSERVATIONS lists the (square breeze stench)
  perceived."
  (let* ((observed (mapcar #'first observations))
	 (frontier (sort (remove-duplicates
			  (remove-if #'(lambda (sq)
					 (member sq observed :test #'equal))
				     (mapcan #'(lambda (sq)
						 (wumpus-cave-neighbors sq 4))
					     (copy-list observed)))
			  :test #'equal)
			 #'wumpus-square<))
	 (names (mapcar #'(lambda (sq) (wumpus-symbol "P" (first sq)
						      (second sq)))
			frontier))
	 (k (length frontier))
	 (joint
	  (make-joint-prob-dist
	   :variables names
	   :table
	   (loop for code from 0 below (expt 2 k)
		 collect
		 (let* ((values (loop for i from 0 below k
				      collect (logbitp i code)))
			(holes (loop for sq in frontier for v in values
				     when v collect sq))
			(agrees
			 (every #'(lambda (obs)
				    (eq (second obs)
					(not (null (intersection
						    (wumpus-cave-neighbors
						     (first obs) 4)
						    holes :test #'equal)))))
				observations)))
		   (cons values
			 (if agrees
			     (reduce #'* values
				     :key #'(lambda (v) (if v 1/5 4/5))
				     :initial-value 1)
			   0))))))
	 (wumpus (remove-if-not
		  #'(lambda (w)
		      (and (not (equal w '(1 1)))
			   (not (member w observed :test #'equal))
			   (every #'(lambda (obs)
				      (eq (third obs)
					  (not (null (member w
							     (wumpus-cave-neighbors
							      (first obs) 4)
							     :test #'equal)))))
				  observations)))
		  (wumpus-cave-squares 4))))
    (mapcar #'(lambda (sq)
		(let ((p-pit (if (member sq frontier :test #'equal)
				 (prob-dist-probability
				  (enumerate-joint-ask
				   (wumpus-symbol "P" (first sq) (second sq))
				   nil joint)
				  t)
			       1/5))
		      (p-wumpus (if (member sq wumpus :test #'equal)
				    (/ 1 (length wumpus))
				  0)))
		  (cons sq (- 1 (* (- 1 p-pit) (- 1 p-wumpus))))))
	    candidates)))

(defun ch13-wumpus-risks (seeds)
  "Run the probabilistic agent on SEEDS seeded random worlds, for at most
  200 steps each.  Return the number of risks it took, and whether each was
  taken when no unvisited square was provably safe, on a candidate of least
  probability of death by enumeration."
  (let ((risks 0) (ok t))
    (dotimes (seed seeds)
      #+sbcl (setf *random-state* (sb-ext:seed-random-state (+ 200 seed)))
      (let* ((state (make-probabilistic-wumpus-state))
	     (env (make-wumpus-world-with-program
		   (make-one-cnf-wumpus-agent-program state))))
	(loop repeat 200 until (termination? env)
	      do (let ((taken (length (one-cnf-wumpus-state-risks state))))
		   (run-environment-step env)
		   (when (> (length (one-cnf-wumpus-state-risks state)) taken)
		     (incf risks)
		     (destructuring-bind (target candidates)
			 (first (last (one-cnf-wumpus-state-risks state)))
		       (let ((danger (ch13-danger-by-enumeration
				      (one-cnf-wumpus-state-observations state)
				      candidates)))
			 (unless (and (notany
				       #'(lambda (sq)
					   (and (not (member sq (one-cnf-wumpus-state-visited state)
							     :test #'equal))
						(one-cnf-wumpus-safe? state sq)))
				       (wumpus-cave-squares 4))
				      (approximately-equal
				       (cdr (assoc target danger :test #'equal))
				       (reduce #'min danger :key #'cdr)
				       1e-5))
			   (setf ok nil)))))))))
    (list risks ok)))

(deftest exercises-ch13
  "Test the exercises of chapter 13"

  ;; 13-Quantifying-Uncertainity/ex_8
  "ch13-ex08: queries on the dentist joint, with a disjunctive evidence"
  ((ch13-joint-p 'toothache nil *dentist-joint*)
   (approximately-equal * (ch13-joint-sum *dentist-joint* (ch13-holds 'toothache))
			1e-5))
  ((prob-dist-table (enumerate-joint-ask 'cavity nil *dentist-joint*))
   (let ((p (ch13-joint-sum *dentist-joint* (ch13-holds 'cavity))))
     (approximately-equal * (list (cons t p) (cons nil (- 1 p))) 1e-5)))
  ((ch13-joint-p 'toothache '((cavity . t)) *dentist-joint*)
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'toothache)
					    (ch13-holds 'cavity))
			1e-5))
  ((ch13-joint-p 'cavity '((either . t))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
					    (ch13-or (ch13-holds 'toothache)
						     (ch13-holds 'catch)))
			1e-5))

  ;; 13-Quantifying-Uncertainity/ex_9
  "ch13-ex09: more queries on the dentist joint"
  ((ch13-joint-p 'catch nil *dentist-joint*)
   (approximately-equal * (ch13-joint-sum *dentist-joint* (ch13-holds 'catch)) 1e-5))
  ((ch13-joint-p 'cavity '((catch . t)) *dentist-joint*)
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
					    (ch13-holds 'catch))
			1e-5))
  ((ch13-joint-p 'catch '((either . t))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'catch)
					    (ch13-or (ch13-holds 'toothache)
						     (ch13-holds 'catch)))
			1e-5))
  ((ch13-joint-p 'cavity '((either . nil))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal
    * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
			#'(lambda (e) (not (or (cdr (assoc 'toothache e))
					       (cdr (assoc 'catch e))))))
    1e-5))

  ;; 13-Quantifying-Uncertainity/ex_16
  "ch13-ex16: which positive test is more indicative, by enumeration and"
  "by Bayes' rule"
  ((list (ch13-posterior 1/100 95/100 10/100) (ch13-posterior 1/100 90/100 5/100))
   (equal * (list (ch13-bayes-rule 1/100 95/100 10/100)
		  (ch13-bayes-rule 1/100 90/100 5/100))))
  ((> (ch13-posterior 1/100 90/100 5/100) (ch13-posterior 1/100 95/100 10/100))
   (eq * (> (ch13-bayes-rule 1/100 90/100 5/100)
	    (ch13-bayes-rule 1/100 95/100 10/100))))

  ;; 13-Quantifying-Uncertainity/ex_18
  "ch13-ex18: a positive test for a disease of prior 1/10000"
  ((ch13-posterior 1/10000 99/100 1/100)
   (= * (ch13-bayes-rule 1/10000 99/100 1/100)))
  ((< (ch13-posterior 1/10000 99/100 1/100) (ch13-posterior 1/100 99/100 1/100)) *)

  ;; 13-Quantifying-Uncertainity/ex_19
  "ch13-ex19: a positive test for a disease of prior 1/100000"
  ((ch13-posterior 1/100000 99/100 1/100)
   (= * (ch13-bayes-rule 1/100000 99/100 1/100)))

  ;; 13-Quantifying-Uncertainity/ex_22
  "ch13-ex22: the fake coin after K heads, for several N and K"
  ((loop for n in '(2 5 10)
	 always (loop for k in '(1 3 6)
		      always (= (ch13-fake-coin-posterior n k)
				(/ (/ 1 n)
				   (+ (/ 1 n) (* (/ (- n 1) n) (expt 1/2 k)))))))
   *)
  ((< (ch13-fake-coin-posterior 5 1) (ch13-fake-coin-posterior 5 2)
      (ch13-fake-coin-posterior 5 3))
   *)

  ;; 13-Quantifying-Uncertainity/ex_23
  "ch13-ex23: normalizing the unnormalized values of meningitis"
  ((let* ((a (* 7/10 1/50000))          ; P(s | m) P(m)
	  (b (- 1/100 a))               ; P(s, not m) = P(s) - P(s, m)
	  (dist (prob-dist-normalize
		 (create-prob-dist :variable 'meningitis
				   :table (list (cons t a) (cons nil b))))))
     (and (= (+ (prob-dist-probability dist t) (prob-dist-probability dist nil)) 1)
	  (= (/ (prob-dist-probability dist t) (prob-dist-probability dist nil))
	     (/ a b))
	  (= (prob-dist-probability dist t) (/ a 1/100))))
   *)

  ;; 13-Quantifying-Uncertainity/ex_26
  "ch13-ex26: the colour of the taxi, with a 0.1 and a uniform prior"
  ((ch13-posterior 1/10 3/4 1/4) (= * (ch13-bayes-rule 1/10 3/4 1/4)))
  ((< (ch13-posterior 1/10 3/4 1/4) 1/2) *)
  ((ch13-posterior 1/2 3/4 1/4) (= * 3/4))

  ;; 13-Quantifying-Uncertainity/ex_27
  "ch13-ex27: naive Bayes with evidence on any subset of the effects"
  ((every #'(lambda (evidence)
	      (approximately-equal (enumeration-ask 'cause evidence
						    (ch13-naive-bayes-net))
				   (ch13-naive-bayes-posterior evidence)
				   1e-5))
	  '(() ((fever . t)) ((fever . t) (sneeze . nil))
	    ((cough . nil) (ache . t) (sneeze . t))
	    ((fever . nil) (cough . t) (ache . nil) (sneeze . nil))))
   *)

  ;; 13-Quantifying-Uncertainity/ex_30
  "ch13-ex30: pits in [1,3] and [2,2] with a pit prior of 0.01"
  ((setq ch13-pits (ch13-pit-joint 1/100)))
  ((ch13-joint-p 'p13 '((ok . t)) ch13-pits)
   (= * (ch13-conditional ch13-pits (ch13-holds 'p13) (ch13-holds 'ok))))
  ((ch13-joint-p 'p22 '((ok . t)) ch13-pits)
   (= * (ch13-conditional ch13-pits (ch13-holds 'p22) (ch13-holds 'ok))))
  ((ch13-joint-p 'p31 '((ok . t)) ch13-pits)
   (= * (ch13-joint-p 'p13 '((ok . t)) ch13-pits)))
  "A smaller prior makes [1,3] safer and [2,2] more likely the pit than"
  "with the prior 0.2 of the chapter."
  ((< (ch13-joint-p 'p13 '((ok . t)) ch13-pits)
      (ch13-joint-p 'p13 '((ok . t)) (ch13-pit-joint 1/5)))
   *)
  ((> (ch13-joint-p 'p22 '((ok . t)) ch13-pits)
      (ch13-joint-p 'p22 '((ok . t)) (ch13-pit-joint 1/5)))
   *)

  ;; 13-Quantifying-Uncertainity/ex_3
  "ch13-ex03: the true statement holds on random joints, the false ones"
  "have counterexamples"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 1303)) t))
  ((loop repeat 20
	 always (let ((p (ch13-random-abc-joint)))
		  ;; P(a | b, c) P(b | c) = P(b | a, c) P(a | c)
		  (approximately-equal
		   (* (ch13-joint-p 'a '((b . t) (c . t)) p)
		      (ch13-joint-p 'b '((c . t)) p))
		   (* (ch13-joint-p 'b '((a . t) (c . t)) p)
		      (ch13-joint-p 'a '((c . t)) p))
		   1e-9)))
   t)
  "A independent of B, C, with B = C: P(a | b, c) = P(a), not P(b | c) = P(b)"
  ((setq ch13-p2 (ch13-abc-joint #'(lambda (a b c) (declare (ignore a))
				     (if (eq b c) 1 0)))))
  ((= (ch13-joint-p 'a '((b . t) (c . t)) ch13-p2) (ch13-joint-p 'a nil ch13-p2)) t)
  ((/= (ch13-joint-p 'b '((c . t)) ch13-p2) (ch13-joint-p 'b nil ch13-p2)) t)
  "A, B fair coins and C = A xor B: P(a | b) = P(a), not P(a | b, c) = P(a | c)"
  ((setq ch13-p3 (ch13-abc-joint #'(lambda (a b c) (if (eq c (not (eq a b))) 1 0)))))
  ((= (ch13-joint-p 'a '((b . t)) ch13-p3) (ch13-joint-p 'a nil ch13-p3)) t)
  ((/= (ch13-joint-p 'a '((b . t) (c . t)) ch13-p3) (ch13-joint-p 'a '((c . t)) ch13-p3))
   t)

  ;; 13-Quantifying-Uncertainity/ex_28
  "ch13-ex28: naive Bayes text categorization on a toy bag-of-words corpus"
  ((setq ch13-nb (naive-bayes-learning *ch13-corpus*)))
  ((mapcar #'(lambda (words) (first (nb-predict ch13-nb (ch13-document words))))
	   '((ball goal) (team) (vote law) (party)))
   '(sport sport politics politics))

  ;; 13-Quantifying-Uncertainity/ex_29
  "ch13-ex29: exactly 3 pits among the 13 unknown squares makes the pits"
  "dependent, and changes the answers of the independent prior"
  ((setq ch13-exact (ch13-pits-joint *ch13-unknown* #'ch13-exactly-3)))
  ((setq ch13-p13 (ch13-joint-p 'p13 '((b12 . t) (b21 . t)) ch13-exact))
   (= * (ch13-count-pits *ch13-unknown* #'ch13-exactly-3 'p13)))
  ((setq ch13-p22 (ch13-joint-p 'p22 '((b12 . t) (b21 . t)) ch13-exact))
   (= * (ch13-count-pits *ch13-unknown* #'ch13-exactly-3 'p22)))
  ((ch13-joint-p 'p31 '((b12 . t) (b21 . t)) ch13-exact) (= * ch13-p13))
  "The prior is no longer a product: P(p13, p22) /= P(p13) P(p22)"
  ((abs (- (* (ch13-joint-p 'p13 '((p22 . t)) ch13-exact)
	      (ch13-joint-p 'p22 nil ch13-exact))
	   (* (ch13-joint-p 'p13 nil ch13-exact)
	      (ch13-joint-p 'p22 nil ch13-exact))))
   (> * 1e-3))
  ((setq ch13-indep (ch13-pits-joint '(p13 p22 p31) (ch13-independent 1/5))))
  ((ch13-joint-p 'p13 '((b12 . t) (b21 . t)) ch13-indep)
   (and (= * (ch13-count-pits '(p13 p22 p31) (ch13-independent 1/5) 'p13))
	(> (abs (- * ch13-p13)) 1e-3)
	(approximately-equal * 0.31 0.005)))
  ((ch13-joint-p 'p22 '((b12 . t) (b21 . t)) ch13-indep)
   (and (> (abs (- * ch13-p22)) 1e-3)
	(approximately-equal * 0.86 0.005)))

  ;; 13-Quantifying-Uncertainity/ex_31
  "ch13-ex31: with no safe square left, the hybrid agent takes the risk of"
  "least probability of death, as the full joint distribution gives it"
  ((setq ch13-risks (ch13-wumpus-risks 30))
   (and (second *) (> (first *) 10)))
  )
