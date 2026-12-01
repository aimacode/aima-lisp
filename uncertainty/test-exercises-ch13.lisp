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

(deftest exercises-ch13
  "Test the exercises of chapter 13"

  ;; 13-Quantifying-Uncertainity/ex_8
  "ch13-ex08: queries on the dentist joint, with a disjunctive evidence"
  ((ch13-joint-p 'toothache nil *dentist-joint*)
   (approximately-equal * (ch13-joint-sum *dentist-joint* (ch13-holds 'toothache))
			1e-9))
  ((prob-dist-table (enumerate-joint-ask 'cavity nil *dentist-joint*))
   (let ((p (ch13-joint-sum *dentist-joint* (ch13-holds 'cavity))))
     (approximately-equal * (list (cons t p) (cons nil (- 1 p))) 1e-9)))
  ((ch13-joint-p 'toothache '((cavity . t)) *dentist-joint*)
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'toothache)
					    (ch13-holds 'cavity))
			1e-9))
  ((ch13-joint-p 'cavity '((either . t))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
					    (ch13-or (ch13-holds 'toothache)
						     (ch13-holds 'catch)))
			1e-9))

  ;; 13-Quantifying-Uncertainity/ex_9
  "ch13-ex09: more queries on the dentist joint"
  ((ch13-joint-p 'catch nil *dentist-joint*)
   (approximately-equal * (ch13-joint-sum *dentist-joint* (ch13-holds 'catch)) 1e-9))
  ((ch13-joint-p 'cavity '((catch . t)) *dentist-joint*)
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
					    (ch13-holds 'catch))
			1e-9))
  ((ch13-joint-p 'catch '((either . t))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal * (ch13-conditional *dentist-joint* (ch13-holds 'catch)
					    (ch13-or (ch13-holds 'toothache)
						     (ch13-holds 'catch)))
			1e-9))
  ((ch13-joint-p 'cavity '((either . nil))
		 (ch13-add-variable *dentist-joint* 'either
				    (ch13-or (ch13-holds 'toothache)
					     (ch13-holds 'catch))))
   (approximately-equal
    * (ch13-conditional *dentist-joint* (ch13-holds 'cavity)
			#'(lambda (e) (not (or (cdr (assoc 'toothache e))
					       (cdr (assoc 'catch e))))))
    1e-9))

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
				   1e-12))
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
  )
