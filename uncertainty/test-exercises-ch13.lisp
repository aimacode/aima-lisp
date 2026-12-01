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

;;;; Helpers for the values of the community answers

(defparameter *ch13-answer-corpus*
  (make-learning-problem
   :attributes (mapcar #'(lambda (w) (list w 0 1)) *ch13-words*)
   :goals '((topic sport politics))
   :examples (append
	      (mapcar #'(lambda (ws) (ch13-document ws 'sport))
		      '((ball goal team) (goal team) (ball team)))
	      (mapcar #'(lambda (ws) (ch13-document ws 'politics))
		      '((vote party) (party law) (vote law party)))))
  "The corpus of the community answer of exercise 13.28.")

(defun ch13-slot-distribution (payouts)
  "The distribution of the payout of the slot machine whose three reels
  show BAR, BELL, LEMON or CHERRY with equal probability, as an alist
  (payout . probability); PAYOUTS gives the payout of three equal symbols."
  (let ((dist nil))
    (dolist (r1 '(bar bell lemon cherry) (sort dist #'< :key #'car))
      (dolist (r2 '(bar bell lemon cherry))
	(dolist (r3 '(bar bell lemon cherry))
	  (let ((win (cond ((and (eq r1 r2) (eq r2 r3)) (cdr (assoc r1 payouts)))
			   ((and (eq r1 'cherry) (eq r2 'cherry)) 2)
			   ((eq r1 'cherry) 1)
			   (t 0))))
	    (if (assoc win dist)
		(incf (cdr (assoc win dist)) 1/64)
	      (push (cons win 1/64) dist))))))))

(defun ch13-median-plays (dist coins)
  "The first number of plays after which the player who starts with COINS
  coins, paying one per play, has gone broke with probability 1/2 or more,
  and that probability."
  (let ((purse (list (cons coins 1))) (broke 0) (plays 0))
    (loop while (< broke 1/2)
	  do (incf plays)
	     (let ((next nil))
	       (loop for (c . p) in purse
		     do (loop for (w . q) in dist
			      for left = (+ c -1 w)
			      do (if (= left 0)
				     (incf broke (* p q))
				   (let ((entry (assoc left next)))
				     (if entry
					 (incf (cdr entry) (* p q))
				       (push (cons left (* p q)) next))))))
	       (setf purse next)))
    (list plays broke)))

(defun ch13-p-correct (n eps)
  "The probability that at most one of n + 1 bits is wrong."
  (+ (expt (- 1 eps) (+ n 1)) (* (+ n 1) eps (expt (- 1 eps) n))))

(defun ch13-largest-n (eps delta)
  (let ((n 0))
    (loop while (>= (ch13-p-correct (+ n 1) eps) (- 1 delta)) do (incf n))
    n))

(defun ch13-de-finetti-payoffs (p-a-or-b &optional (stake 10))
  "The payoffs to Agent 1, who believes P(a) = 2/5, P(b) = 3/10 and P(a or
  b) = P-A-OR-B, when Agent 2 bets on a, on b and on not (a or b) at the
  odds Agent 1 thinks fair, for (a b) = (T T), (T NIL), (NIL T), (NIL NIL)."
  (loop for (a b) in '((t t) (t nil) (nil t) (nil nil))
	collect (+ (if a (- (* stake 3/5)) (* stake 2/5))
		   (if b (- (* stake 7/10)) (* stake 3/10))
		   (if (or a b) (* stake (- 1 p-a-or-b)) (- (* stake p-a-or-b))))))

(defun ch13-p-win (a b)
  "The probability that the player needing A points wins against B, on a
  fair coin."
  (cond ((= a 0) 1)
	((= b 0) 0)
	(t (/ (+ (ch13-p-win (- a 1) b) (ch13-p-win a (- b 1))) 2))))

(defun ch13-binomial (n k)
  (if (or (= k 0) (= k n)) 1 (+ (ch13-binomial (- n 1) (- k 1)) (ch13-binomial (- n 1) k))))

(defun ch13-xyz-joint (entries)
  "The joint over X, Y, Z with ENTRIES for (T T T), (T T F), ... (F F F)."
  (make-joint-prob-dist :variables '(x y z) :table (mapcar #'cons (all-assignments '(x y z))
							   entries)))

(defun ch13-x-independent-of-y-given-z? (joint)
  (every #'(lambda (yz)
	     (= (ch13-joint-p 'x (list (cons 'y (first yz)) (cons 'z (second yz))) joint)
		(ch13-joint-p 'x (list (cons 'z (second yz))) joint)))
	 '((t t) (t nil) (nil t) (nil nil))))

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
  "As in the community answer: P(cavity) = 0.2, P(toothache | cavity) ="
  "0.6, and the sums 0.192 and 0.224 under the disjunctive evidence"
  ((list (ch13-joint-p 'cavity nil *dentist-joint*)
	 (ch13-joint-p 'toothache '((cavity . t)) *dentist-joint*)
	 (ch13-joint-sum *dentist-joint* (ch13-and (ch13-holds 'cavity)
						   (ch13-or (ch13-holds 'toothache)
							    (ch13-holds 'catch))))
	 (ch13-joint-sum *dentist-joint* (ch13-and #'(lambda (e) (not (cdr (assoc 'cavity e))))
						   (ch13-or (ch13-holds 'toothache)
							    (ch13-holds 'catch)))))
   (approximately-equal * '(0.2 0.6 0.192 0.224) 1e-5))

  ;; 13-Quantifying-Uncertainity/ex_9
  "ch13-ex09: more queries on the dentist joint"
  ((ch13-joint-p 'catch nil *dentist-joint*)
   (approximately-equal * (ch13-joint-sum *dentist-joint* (ch13-holds 'catch)) 1e-5))
  "As in the community answer: P(toothache) = 0.2 and P(cavity | catch) ="
  "0.5294"
  ((list (ch13-joint-p 'toothache nil *dentist-joint*)
	 (/ (round (* 10000 (ch13-joint-p 'cavity '((catch . t)) *dentist-joint*)))
	    10000))
   (approximately-equal * '(0.2 5294/10000) 1e-5))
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
  "As in the community answer: 0.0876 and 0.1538"
  ((list (round (* 10000 (ch13-posterior 1/100 95/100 10/100)))
	 (round (* 10000 (ch13-posterior 1/100 90/100 5/100))))
   '(876 1538))

  ;; 13-Quantifying-Uncertainity/ex_18
  "ch13-ex18: a positive test for a disease of prior 1/10000"
  ((ch13-posterior 1/10000 99/100 1/100)
   (= * (ch13-bayes-rule 1/10000 99/100 1/100)))
  ((< (ch13-posterior 1/10000 99/100 1/100) (ch13-posterior 1/100 99/100 1/100)) *)
  "As in the community answer: 0.0098"
  ((round (* 10000 (ch13-posterior 1/10000 99/100 1/100))) 98)

  ;; 13-Quantifying-Uncertainity/ex_19
  "ch13-ex19: a positive test for a disease of prior 1/100000"
  ((ch13-posterior 1/100000 99/100 1/100)
   (= * (ch13-bayes-rule 1/100000 99/100 1/100)))
  "As in the community answer: 0.00099"
  ((round (* 100000 (ch13-posterior 1/100000 99/100 1/100))) 99)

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
  "As in the community answer: 2^k / (2^k + n - 1), and the procedure errs"
  "with probability 0.014 for n = 10 and k = 6"
  ((loop for n in '(2 5 10)
	 always (loop for k in '(1 3 6)
		      always (= (ch13-fake-coin-posterior n k)
				(/ (expt 2 k) (+ (expt 2 k) n -1)))))
   *)
  ((/ (round (* 1000 (* 9/10 (expt 1/2 6)))) 1000) 14/1000)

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
  "With P(s | not m) = 0.01, as in the community answer: the unnormalized"
  "values 0.000014 and 0.0099998, and 0.0014 after normalizing"
  ((let ((a (* 7/10 1/50000)) (b (* 1/100 (- 1 1/50000))))
     (list a b (round (* 10000 (/ a (+ a b))))))
   '(7/500000 49999/5000000 14))

  ;; 13-Quantifying-Uncertainity/ex_26
  "ch13-ex26: the colour of the taxi, with a 0.1 and a uniform prior"
  ((ch13-posterior 1/10 3/4 1/4) (= * (ch13-bayes-rule 1/10 3/4 1/4)))
  ((< (ch13-posterior 1/10 3/4 1/4) 1/2) *)
  ((ch13-posterior 1/2 3/4 1/4) (= * 3/4))
  "As in the community answer: 0.25"
  ((ch13-posterior 1/10 3/4 1/4) 1/4)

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
  "The network of the community answer, P(cause) = 0.3 and three effects,"
  "with E1 true, E3 false and E2 unobserved: 0.096 and 0.105, and 0.478"
  ((setq ch13-cause-net
	 (bayes-net '((cause () 3/10)
		      (e1 (cause) (((t) . 4/5) ((nil) . 3/10)))
		      (e2 (cause) (((t) . 2/5) ((nil) . 9/10)))
		      (e3 (cause) (((t) . 3/5) ((nil) . 1/2)))))))
  ((list (* 3/10 4/5 (- 1 3/5)) (* 7/10 3/10 (- 1 1/2))
	 (probability-of t (enumeration-ask 'cause '((e1 . t) (e3 . nil))
					    ch13-cause-net)))
   (and (= (first *) 12/125) (= (second *) 21/200)
	(= (third *) (/ 12/125 (+ 12/125 21/200)))
	(= (round (* 1000 (third *))) 478)))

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
  "As in the community answer: 0.0197 and 0.9902"
  ((list (round (* 10000 (ch13-joint-p 'p13 '((ok . t)) ch13-pits)))
	 (round (* 10000 (ch13-joint-p 'p22 '((ok . t)) ch13-pits))))
   '(197 9902))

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
  "As in the community answer: P(a | b, c) = 0.5, P(b | c) = 1, P(b) = 0.5"
  ((list (ch13-joint-p 'a '((b . t) (c . t)) ch13-p2) (ch13-joint-p 'b '((c . t)) ch13-p2)
	 (ch13-joint-p 'b nil ch13-p2))
   '(1/2 1 1/2))
  "As in the community answer: a and b mutually exclusive, P(a) = 0.3,"
  "P(b) = 0.5, c always true, a counterexample to statement 1"
  ((setq ch13-p1 (ch13-abc-joint #'(lambda (a b c)
				     (if c (cond ((and a b) 0) (a 3/10) (b 1/2) (t 1/5)) 0)))))
  ((list (ch13-joint-p 'a '((b . t) (c . t)) ch13-p1) (ch13-joint-p 'b '((a . t) (c . t)) ch13-p1)
	 (ch13-joint-p 'a '((c . t)) ch13-p1) (ch13-joint-p 'b '((c . t)) ch13-p1))
   '(0 0 3/10 1/2))
  "A, B fair coins and C = A xor B: P(a | b) = P(a), not P(a | b, c) = P(a | c)"
  ((setq ch13-p3 (ch13-abc-joint #'(lambda (a b c) (if (eq c (not (eq a b))) 1 0)))))
  ((= (ch13-joint-p 'a '((b . t)) ch13-p3) (ch13-joint-p 'a nil ch13-p3)) t)
  ((/= (ch13-joint-p 'a '((b . t) (c . t)) ch13-p3) (ch13-joint-p 'a '((c . t)) ch13-p3))
   t)
  "As in the community answer: P(a | b) = P(a | c) = 0.5, P(a | b, c) = 0"
  ((list (ch13-joint-p 'a '((b . t)) ch13-p3) (ch13-joint-p 'a '((c . t)) ch13-p3)
	 (ch13-joint-p 'a '((b . t) (c . t)) ch13-p3))
   '(1/2 1/2 0))

  ;; 13-Quantifying-Uncertainity/ex_28
  "ch13-ex28: naive Bayes text categorization on a toy bag-of-words corpus"
  ((setq ch13-nb (naive-bayes-learning *ch13-corpus*)))
  ((mapcar #'(lambda (words) (first (nb-predict ch13-nb (ch13-document words))))
	   '((ball goal) (team) (vote law) (party)))
   '(sport sport politics politics))
  "On the corpus of the community answer: \"ball goal\" is sport, as in the"
  "answer, and \"vote law\" politics"
  ((let ((nb (naive-bayes-learning *ch13-answer-corpus*)))
     (mapcar #'(lambda (words) (first (nb-predict nb (ch13-document words))))
	     '((ball goal) (vote law))))
   '(sport politics))

  ;; 13-Quantifying-Uncertainity/ex_29
  "ch13-ex29: exactly 3 pits among the 13 unknown squares makes the pits"
  "dependent, and changes the answers of the independent prior"
  ((setq ch13-exact (ch13-pits-joint *ch13-unknown* #'ch13-exactly-3)))
  ((setq ch13-p13 (ch13-joint-p 'p13 '((b12 . t) (b21 . t)) ch13-exact))
   (= * (ch13-count-pits *ch13-unknown* #'ch13-exactly-3 'p13)))
  ((setq ch13-p22 (ch13-joint-p 'p22 '((b12 . t) (b21 . t)) ch13-exact))
   (= * (ch13-count-pits *ch13-unknown* #'ch13-exactly-3 'p22)))
  ((ch13-joint-p 'p31 '((b12 . t) (b21 . t)) ch13-exact) (= * ch13-p13))
  "As in the community answer: 21/76 and 66/76 (the 13 squares are the 3 of"
  "the frontier and 10 others), and 13/455 for two given squares against"
  "1/5 for one"
  ((list ch13-p13 ch13-p22) '(21/76 66/76))
  ((list (/ (ch13-binomial 13 1) (ch13-binomial 15 3)) (/ (ch13-binomial 14 2) (ch13-binomial 15 3))
	 (ch13-binomial 15 3))
   '(13/455 1/5 455))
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

  ;; 13-Quantifying-Uncertainity/ex_11
  "ch13-ex11: as in the community answer, the payback 61/64 of the slot"
  "machine, a payout with probability 19/64 (7/64 more than the coin), and"
  "the 640/3 plays of Wald's identity from 10 coins"
  ((setq ch13-slot (ch13-slot-distribution '((bar . 20) (bell . 15) (lemon . 5) (cherry . 3)))))
  ((list (loop for (w . p) in ch13-slot sum (* w p))
	 (loop for (w . p) in ch13-slot when (> w 0) sum p)
	 (loop for (w . p) in ch13-slot when (> w 1) sum p))
   '(61/64 19/64 7/64))
  ((/ 10 (- 1 61/64)) 640/3)

  ;; 13-Quantifying-Uncertainity/ex_13
  "ch13-ex13: as in the community answer, with eps = 0.001 and delta = 0.01"
  "the largest n is 147"
  ((ch13-largest-n 1/1000 1/100) 147)
  ((list (round (* 1000000 (ch13-p-correct 147 1/1000)))
	 (round (* 1000000 (ch13-p-correct 148 1/1000))))
   '(990125 989998))

  ;; 13-Quantifying-Uncertainity/ex_4
  "ch13-ex4: as in the community answer, P(a ^ b) = 0.2, the two tables of"
  "payoffs, and zero expectation"
  ((+ 2/5 3/10 -1/2) 1/5)
  ((list (ch13-de-finetti-payoffs 1/2) (ch13-de-finetti-payoffs 7/10))
   '((-8 2 2 2) (-10 0 0 0)))
  ((list (loop for p in '(1/5 1/5 1/10 1/2) for x in (ch13-de-finetti-payoffs 1/2) sum (* p x))
	 (loop for p in '(0 2/5 3/10 3/10) for x in (ch13-de-finetti-payoffs 7/10) sum (* p x)))
   '(0 0))

  ;; 13-Quantifying-Uncertainity/ex_5
  "ch13-ex5: as in the community answer, the atomic events exclude each"
  "other, cover everything, and their disjunction over the models of a"
  "proposition is equivalent to it"
  ((setq ch13-atoms
	 (mapcar #'(lambda (values)
		     (conjunction (mapcar #'(lambda (s v) (if v s `(not ,s))) '(X1 X2 X3) values)))
		 (all-assignments '(x1 x2 x3)))))
  ((loop for (a . rest) on ch13-atoms
	 always (loop for b in rest always (eq (validity `(and ,a ,b)) 'unsatisfiable)))
   t)
  ((validity (disjunction ch13-atoms)) 'valid)
  ((every #'(lambda (phi)
	      (eq (validity `(<=> ,(disjunction (remove-if-not
						  #'(lambda (a) (eq (validity `(=> ,a ,phi)) 'valid))
						  ch13-atoms))
				   ,phi))
		  'valid))
	  '((=> X1 (or X2 (not X3))) (and (<=> X1 X2) X3) (or X1 X2 X3)))
   t)

  ;; 13-Quantifying-Uncertainity/ex_7
  "ch13-ex7: as in the community answer, the poker hands, the royal flushes"
  "and the fours of a kind"
  ((ch13-binomial 52 5) 2598960)
  ((multiple-value-list (floor 2598960 4)) '(649740 0))
  ((loop for r below 13 sum (loop for kicker below 52 count (/= (floor kicker 4) r)))
   (and (= * 624) (equal (multiple-value-list (floor 2598960 *)) '(4165 0))))

  ;; 13-Quantifying-Uncertainity/ex_10
  "ch13-ex10: as in the community answer, E needing 3 points against 5"
  "wins with probability 99/128"
  ((ch13-p-win 3 5) 99/128)
  ((loop for a from 1 to 6
	 always (loop for b from 1 to 6
		      always (let ((n (+ a b -1)))
			       (= (ch13-p-win a b)
				  (/ (loop for k from a to n sum (ch13-binomial n k)) (expt 2 n))))))
   t)

  ;; 13-Quantifying-Uncertainity/ex_12
  "ch13-ex12: as in the community answer, the payback 63/64, a payout with"
  "probability 19/64 (7/64 a net gain), a mean of 512 plays (Wald) and a"
  "median of 15 plays from 8 coins"
  ((setq ch13-slot (ch13-slot-distribution '((bar . 21) (bell . 16) (lemon . 5) (cherry . 3)))))
  ((list (loop for (w . p) in ch13-slot sum (* w p))
	 (- 1 (cdr (assoc 0 ch13-slot)))
	 (loop for (w . p) in ch13-slot when (> w 1) sum p)
	 (/ 8 (- 1 63/64)))
   '(63/64 19/64 7/64 512))
  ((ch13-median-plays ch13-slot 8)
   (and (= (first *) 15) (< (abs (- (second *) 0.514)) 5e-4)))

  ;; 13-Quantifying-Uncertainity/ex_14
  "ch13-ex14: as in the community answer, with eps = 0.002 and delta = 0.01"
  "the largest n is 73"
  ((ch13-largest-n 1/500 1/100) 73)
  ((list (ch13-p-correct 73 1/500) (ch13-p-correct 74 1/500))
   (approximately-equal * '(0.99018 0.98992) 1e-5))

  ;; 13-Quantifying-Uncertainity/ex_17
  "ch13-ex17: as in the community answer, with x equal to 0.9 or 0.1,"
  "P(H2) = 0.5 but P(H2 | H1) = 0.82"
  ((setq ch13-bias-net (bayes-net '((bias () 1/2)
				    (h1 (bias) (((t) . 9/10) ((nil) . 1/10)))
				    (h2 (bias) (((t) . 9/10) ((nil) . 1/10)))))))
  ((list (probability-of t (enumeration-ask 'h2 nil ch13-bias-net))
	 (probability-of t (enumeration-ask 'h2 '((h1 . t)) ch13-bias-net))
	 (probability-of t (enumeration-ask 'h2 '((h1 . t) (bias . t)) ch13-bias-net))
	 (probability-of t (enumeration-ask 'h2 '((h1 . t) (bias . nil)) ch13-bias-net)))
   '(1/2 41/50 9/10 1/10))

  ;; 13-Quantifying-Uncertainity/ex_25
  "ch13-ex25: as in the community answer, X and Y are independent given Z"
  "iff ag = ce and bh = df (entries a..h for TTT..FFF)"
  ((every #'(lambda (params)
	      (destructuring-bind (pz px1 px2 py1 py2) params
		(let ((entries (loop for (x y z) in (all-assignments '(x y z))
				     collect (* (if z pz (- 1 pz))
						(let ((px (if z px1 px2))) (if x px (- 1 px)))
						(let ((py (if z py1 py2))) (if y py (- 1 py)))))))
		  (destructuring-bind (a b c d e f g h) entries
		    (and (ch13-x-independent-of-y-given-z? (ch13-xyz-joint entries))
			 (= (* a g) (* c e)) (= (* b h) (* d f)))))))
	  '((1/2 1/3 3/4 2/5 1/7) (1/10 9/10 1/2 1/4 3/5) (3/4 1/5 1/5 5/6 1/3)))
   t)
  ((let ((entries '(1/8 1/16 1/8 1/16 1/4 1/8 1/8 1/8)))
     (destructuring-bind (a b c d e f g h) entries
       (list (ch13-x-independent-of-y-given-z? (ch13-xyz-joint entries))
	     (and (= (* a g) (* c e)) (= (* b h) (* d f))))))
   '(nil nil))
  )

