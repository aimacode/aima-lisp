;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/test-exercises-ch07.lisp

;;;; Tests of the exercises of chapter 7

;;; Sentences are in prefix form; models are enumerated with
;;; ALL-TRUTH-INTERPRETATIONS and EVAL-TRUTH (prop.lisp).

(defun ch07-count-models (sentence symbols)
  "The number of interpretations of SYMBOLS in which SENTENCE is true."
  (count-if #'(lambda (i) (eval-truth (logic sentence) i))
	    (all-truth-interpretations symbols)))

(defun ch07-entails-enum (a b symbols)
  "Does A entail B, by enumeration of the interpretations of SYMBOLS?"
  (every #'(lambda (i) (or (not (eval-truth (logic a) i))
			   (eval-truth (logic b) i)))
	 (all-truth-interpretations symbols)))

(defun ch07-entails-tt (a b)
  "Does A entail B, according to VALIDITY?"
  (eq (validity `(=> ,(logic a) ,(logic b))) 'valid))

(defun ch07-dpll-count (sentence symbols)
  "The number of models of SENTENCE over SYMBOLS, counted by calling
  DPLL-SATISFIABLE repeatedly with a clause that blocks each model found.
  A model that leaves k symbols out stands for 2^k models."
  (let ((count 0) (blocks nil) (n (length symbols)))
    (loop
     (let ((m (dpll-satisfiable `(and ,(logic sentence) ,@blocks))))
       (cond ((null m) (return count))
	     ((eq m t) (return (+ count (expt 2 n))))
	     (t (incf count (expt 2 (- n (length m))))
		(push `(or ,@(mapcar #'(lambda (pair)
					 (if (cdr pair)
					     `(not ,(car pair))
					   (car pair)))
				     m))
		      blocks)))))))

(defun ch07-satisfiable-verdicts-agree (s)
  "Are VALIDITY and DPLL-SATISFIABLE (on S and on its negation) consistent?"
  (let ((v (validity s))
	(m (dpll-satisfiable s))
	(mn (dpll-satisfiable `(not ,(logic s)))))
    (case v
      (valid (and m (pl-satisfies-p m s) (null mn)))
      (unsatisfiable (and (null m) mn t))
      (satisfiable (and m (pl-satisfies-p m s) mn t)))))

(defun ch07-random-sentence (symbols depth)
  "A random sentence over SYMBOLS of nesting at most DEPTH."
  (if (or (<= depth 0) (< (random 1.0) 0.3))
      (random-element symbols)
    (flet ((sub () (ch07-random-sentence symbols (- depth 1))))
      (case (random 5)
	(0 `(not ,(sub)))
	(1 `(and ,(sub) ,(sub)))
	(2 `(or ,(sub) ,(sub)))
	(3 `(=> ,(sub) ,(sub)))
	(t `(<=> ,(sub) ,(sub)))))))

(defun ch07-pl-true (s model)
  "Three-valued truth of S in the partial MODEL, an alist (symbol . t/nil):
  T, NIL, or :UNKNOWN when the value cannot be decided by looking at the
  sentence bottom-up.  Linear in the size of S."
  (let ((s (logic s)))
    (cond ((eq s 'true) t)
	  ((eq s 'false) nil)
	  ((atom s) (let ((pair (assoc s model))) (if pair (cdr pair) :unknown)))
	  (t (let ((vals (mapcar #'(lambda (a) (ch07-pl-true a model)) (args s))))
	       (flet ((neg (v) (if (eq v :unknown) :unknown (not v))))
		 (case (op s)
		   (not (neg (first vals)))
		   (and (cond ((member nil vals) nil)
			      ((every #'(lambda (v) (eq v t)) vals) t)
			      (t :unknown)))
		   (or (cond ((member t vals) t)
			     ((every #'null vals) nil)
			     (t :unknown)))
		   (=> (let ((a (first vals)) (b (second vals)))
			 (cond ((or (null a) (eq b t)) t)
			       ((and (eq a t) (null b)) nil)
			       (t :unknown))))
		   (<=> (let ((a (first vals)) (b (second vals)))
			  (if (or (eq a :unknown) (eq b :unknown))
			      :unknown
			    (eq a b)))))))))))

(defun ch07-partial-models (symbols)
  "Every partial model over SYMBOLS: each symbol true, false or absent."
  (if (null symbols)
      (list nil)
    (let ((rest (ch07-partial-models (rest symbols))))
      (append rest
	      (mapcar #'(lambda (m) (acons (first symbols) t m)) rest)
	      (mapcar #'(lambda (m) (acons (first symbols) nil m)) rest)))))

(defun ch07-completions (model symbols)
  "The interpretations (in the form of EVAL-TRUTH) that extend MODEL."
  (let ((fixed (mapcar #'(lambda (p) (cons (car p) (if (cdr p) 'true 'false)))
		       model)))
    (mapcar #'(lambda (i) (append fixed i))
	    (all-truth-interpretations
	     (remove-if #'(lambda (s) (assoc s model)) symbols)))))

(defun ch07-pl-true-sound-p (s symbols)
  "Whenever CH07-PL-TRUE decides S in a partial model, does every
  completion of the model give S that value?"
  (every #'(lambda (m)
	     (let ((v (ch07-pl-true s m)))
	       (or (eq v :unknown)
		   (every #'(lambda (i) (eq (eval-truth (logic s) i) v))
			  (ch07-completions m symbols)))))
	 (ch07-partial-models symbols)))

(defun ch07-symbols (prefix n)
  "The symbols PREFIX1 ... PREFIXn."
  (loop for i from 1 to n collect (intern (format nil "~A~D" prefix i))))

(defun ch07-chain (n)
  "The implication chain (~X1 | X2) ^ ... ^ (~Xn-1 | Xn)."
  (let ((xs (ch07-symbols "X" n)))
    (conjunction (loop for (a b) on xs while b collect `(or (not ,a) ,b)))))

(defun ch07-chain-models-enum (n)
  "The models of the chain, as lists of t/nil, by enumeration."
  (let ((xs (ch07-symbols "X" n)) (models nil))
    (dolist (i (all-truth-interpretations xs) models)
      (when (eval-truth (ch07-chain n) i)
	(push (mapcar #'(lambda (x) (eq (cdr (assoc x i)) 'true)) xs) models)))))

(defun ch07-all-solutions (clauses vars)
  "All the solutions of the clauses, by backtracking over VARS in order,
  false before true, continuing after each solution.  Each solution is the
  list of values of VARS."
  (let ((solutions nil))
    (labels ((value (literal assignment)
	       (let ((pair (assoc (pl-literal-atom literal) assignment)))
		 (cond ((null pair) :unknown)
		       ((pl-negative-literal-p literal) (not (cdr pair)))
		       (t (cdr pair)))))
	     (violated-p (assignment)
	       (some #'(lambda (clause)
			 (every #'(lambda (l) (null (value l assignment))) clause))
		     clauses))
	     (bt (rest assignment)
	       (cond ((violated-p assignment) nil)
		     ((null rest)
		      (push (mapcar #'(lambda (v) (cdr (assoc v assignment))) vars)
			    solutions))
		     (t (dolist (value '(nil t))
			  (bt (rest rest)
				  (acons (first rest) value assignment)))))))
      (bt vars nil))
    solutions))

(defun ch07-same-set-p (a b)
  (and (subsetp a b :test #'equal) (subsetp b a :test #'equal)))

(defun ch07-subsets (list k)
  "All the subsets of LIST with K elements."
  (cond ((= k 0) (list nil))
	((null list) nil)
	(t (append (mapcar #'(lambda (s) (cons (first list) s))
			   (ch07-subsets (rest list) (- k 1)))
		   (ch07-subsets (rest list) k)))))

(defun ch07-exactly (k vars)
  "A CNF sentence true iff exactly K of VARS are true: every n-k+1 of them
  include a true one, and every k+1 of them include a false one."
  (conjunction
   (append (mapcar #'disjunction (ch07-subsets vars (+ (- (length vars) k) 1)))
	   (mapcar #'(lambda (s)
		       (disjunction (mapcar #'(lambda (v) `(not ,v)) s)))
		   (ch07-subsets vars (+ k 1))))))

(defun ch07-binomial (n k)
  (/ (loop for i from 1 to n collect i into l finally (return (apply #'* l)))
     (* (apply #'* (loop for i from 1 to k collect i))
	(apply #'* (loop for i from 1 to (- n k) collect i)))))

(defun ch07-dnf-terms (s)
  "The terms (lists of literals) of a DNF equivalent to S."
  (let ((s (eliminate-implications (logic s))))
    (case (op s)
      (not (let ((p (eliminate-implications (arg1 s))))
	     (if (atomic-clause? p)
		 (list (list s))
	       (ch07-dnf-terms (move-not-inwards p)))))
      (or (mappend #'ch07-dnf-terms (args s)))
      (and (reduce #'(lambda (terms arg)
		       (loop for x in terms
			     nconc (loop for y in (ch07-dnf-terms arg)
					 collect (append x y))))
		   (args s) :initial-value (list nil)))
      (t (list (list s))))))

(defun ch07-dnf (s)
  "A DNF sentence equivalent to S."
  (disjunction (mapcar #'conjunction (ch07-dnf-terms s))))

(defun ch07-dnf-satisfy (terms)
  "A model (alist symbol . t/nil) of the DNF TERMS: that of the first term
  with no complementary literals; or NIL."
  (dolist (term terms nil)
    (unless (or (member 'false term)
		(some #'(lambda (l) (member (pl-negate-literal l) term
					    :test #'equal))
		      term))
      (return (or (mapcar #'(lambda (l) (cons (pl-literal-atom l)
					      (not (pl-negative-literal-p l))))
			  (remove 'true term))
		  t)))))

(defun ch07-random-kcnf (k n m)
  "A random CNF sentence of M clauses, each of K distinct symbols out of N."
  (let ((symbols (ch07-symbols "V" n)))
    (conjunction
     (loop repeat m
	   collect (let ((vars nil))
		     (loop while (< (length vars) k)
			   do (pushnew (random-element symbols) vars))
		     (disjunction (mapcar #'(lambda (v)
					      (if (zerop (random 2)) v `(not ,v)))
					  vars)))))))

(defparameter *ch07-wumpus-kb*
  '(and (or P22 P31) (not (or P13 P22)) (or W13 W22) (not (or W22 W31))
    (or (not W13) (not W22)) (or (not W13) (not W31)) (or (not W22) (not W31)))
  "The KB of [1,3], [2,2], [3,1] after the percepts: breeze in [2,1], none
  in [1,2]; stench in [1,2], none in [2,1]; at most one wumpus.")

(defparameter *ch07-claims-4*
  '((:entails false true) (:entails true false)
    (:entails (and A B) (<=> A B)) (:entails (<=> A B) (or A B))
    (:entails (<=> A B) (or (not A) B))
    (:entails (=> (and A B) C) (or (=> A C) (=> B C)))
    (:equivalent (or C (and (not A) (not B))) (and (=> A C) (=> B C)))
    (:entails (and (or A B) (or (not C) (not D) E)) (or A B))
    (:entails (and (or A B) (or (not C) (not D) E))
     (and (or A B) (or (not D) E)))
    (:satisfiable (and (or A B) (not (=> A B))))
    (:satisfiable (and (<=> A B) (or (not A) B)))
    (:same-count (<=> (<=> A B) C) (<=> A B)))
  "The twelve claims of 7-Logical-Agents/ex_4.")

(defparameter *ch07-claims-5*
  '((:entails false true) (:entails true false)
    (:entails (and A B) (<=> A B)) (:entails (<=> A B) (or A B))
    (:entails (<=> A B) (or (not A) B))
    (:entails (and (or A B) (or (not C) (not D) E))
     (and (or A B C) (=> (and B C D) E)))
    (:entails (and (or A B) (or (not C) (not D) E))
     (and (or A B) (or (not D) E)))
    (:satisfiable (and (or A B) (not (=> A B))))
    (:entails (=> (and A B) C) (or (=> A C) (=> B C)))
    (:equivalent (or C (and (not A) (not B))) (and (=> A C) (=> B C)))
    (:satisfiable (and (<=> A B) (or (not A) B)))
    (:same-count (<=> (<=> A B) C) (<=> A B)))
  "The twelve claims of 7-Logical-Agents/ex_5.")

(defun ch07-claim-verdicts-agree (claim)
  "Do model checking (VALIDITY, DPLL or model counting) and resolution
  give the same verdict on CLAIM?"
  (destructuring-bind (kind a &optional b) claim
    (ecase kind
      (:entails (eq (ch07-entails-tt a b) (pl-resolution a b)))
      (:equivalent (eq (and (ch07-entails-tt a b) (ch07-entails-tt b a))
		       (and (pl-resolution a b) (pl-resolution b a))))
      (:satisfiable (eq (not (null (dpll-satisfiable a)))
			(not (pl-resolution a 'false))))
      (:same-count (= (ch07-count-models a '(A B C))
		      (ch07-dpll-count a '(A B C)))))))

(defparameter *ch07-s1-s6-25*
  '((<=> A (or B E)) (=> E D) (=> (and C F) (not B)) (=> E B) (=> B F)
    (=> B C))
  "S1-S6 of 7-Logical-Agents/ex_25.")

(defparameter *ch07-s1-s6-26*
  '((<=> A (or C E)) (=> E D) (=> (and B F) (not C)) (=> E C) (=> C F)
    (=> C B))
  "S1-S6 of 7-Logical-Agents/ex_26.")

(defun ch07-cnf-and-dpll-agree (sentences)
  "->CNF of the conjunction of SENTENCES is equivalent to it, and the model
  found by DPLL makes every sentence true."
  (let* ((s (conjunction sentences))
	 (m (dpll-satisfiable (->cnf s))))
    (and (eq (validity `(<=> ,s ,(->cnf s))) 'valid)
	 m
	 (every #'(lambda (si) (pl-satisfies-p m si)) sentences))))

(deftest exercises-ch07
  "Test the exercises of chapter 7"

  ;; 7-Logical-Agents/ex_1
  "ch07-ex01: the wumpus KB entails no pit in [2,2] and a wumpus in [1,3]"
  ((ch07-count-models '(and (or (not W13) (not W22)) (or (not W13) (not W31))
			(or (not W22) (not W31)))
		      '(P13 P22 P31 W13 W22 W31))
   32)
  ((ch07-entails-tt *ch07-wumpus-kb* '(not P22)) t)
  ((ch07-entails-tt *ch07-wumpus-kb* 'W13) t)
  ((pl-resolution *ch07-wumpus-kb* '(not P22)) t)
  ((pl-resolution *ch07-wumpus-kb* 'W13) t)
  ((ch07-entails-enum *ch07-wumpus-kb* '(not P22)
		      '(P13 P22 P31 W13 W22 W31))
   t)

  ;; 7-Logical-Agents/ex_2
  "ch07-ex02: truth tables and resolution agree on the unicorn"
  ((setf ch07-unicorn '(and (=> Mythical Immortal)
			(=> (not Mythical) (and (not Immortal) Mammal))
			(=> (or Immortal Mammal) Horned)
			(=> Horned Magical))))
  ((every #'(lambda (q) (eq (ch07-entails-tt ch07-unicorn q)
			    (pl-resolution ch07-unicorn q)))
	  '(Mythical Magical Horned))
   t)

  ;; 7-Logical-Agents/ex_3
  "ch07-ex03: a three-valued PL-TRUE? on partial models is sound"
  ((every #'(lambda (s) (ch07-pl-true-sound-p s '(P Q R)))
	  '((or P Q) (and P (not Q)) (=> P Q) (<=> P (or Q R))
	    (or P (not P)) (and (or P Q) (or (not P) R))))
   t)
  ((ch07-pl-true '(or P Q) '((P . t))) t)
  ((ch07-pl-true '(and P Q) '((Q . nil))) nil)
  "P | ~P is true in every completion of the empty model, undetected:"
  ((ch07-pl-true '(or P (not P)) nil) :unknown)
  ((validity '(or P (not P))) 'valid)

  ;; 7-Logical-Agents/ex_4
  "ch07-ex04: model checking and resolution agree on the twelve claims"
  ((every #'ch07-claim-verdicts-agree *ch07-claims-4*) t)

  ;; 7-Logical-Agents/ex_5
  "ch07-ex05: model checking and resolution agree on the twelve claims"
  ((every #'ch07-claim-verdicts-agree *ch07-claims-5*) t)

  ;; 7-Logical-Agents/ex_6
  "ch07-ex06: entailment, validity of a=>b and unsatisfiability of a ^ ~b"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
	  (loop repeat 60
		always (let ((a (ch07-random-sentence '(A B C) 3))
			     (b (ch07-random-sentence '(A B C) 3)))
			 (let ((e (ch07-entails-enum a b '(A B C))))
			   (and (eq e (ch07-entails-tt a b))
				(eq e (null (dpll-satisfiable
					     `(and ,a (not ,b))))))))))
   t)

  ;; 7-Logical-Agents/ex_7
  "ch07-ex07: (1) holds on random sentences; (2) and (3) have counterexamples"
  ((loop repeat 60
	 always (let ((a (ch07-random-sentence '(A B C) 2))
		      (b (ch07-random-sentence '(A B C) 2))
		      (g (ch07-random-sentence '(A B C) 2))
		      (s '(A B C)))
		  (or (not (or (ch07-entails-enum a g s) (ch07-entails-enum b g s)))
		      (ch07-entails-enum `(and ,a ,b) g s))))
   t)
  ((list (ch07-entails-tt '(and A B) '(and A B))
	 (ch07-entails-tt 'A '(and A B)) (ch07-entails-tt 'B '(and A B)))
   '(t nil nil))
  ((list (ch07-entails-tt '(or A B) '(or A B))
	 (ch07-entails-tt '(or A B) 'A) (ch07-entails-tt '(or A B) 'B))
   '(t nil nil))

  ;; 7-Logical-Agents/ex_8
  "ch07-ex08: (1) and (2) hold on random sentences; (3) has a counterexample"
  ((loop repeat 60
	 always (let ((a (ch07-random-sentence '(A B C) 2))
		      (b (ch07-random-sentence '(A B C) 2))
		      (g (ch07-random-sentence '(A B C) 2))
		      (s '(A B C)))
		  (and (or (not (or (ch07-entails-enum a g s)
				    (ch07-entails-enum b g s)))
			   (ch07-entails-enum `(and ,a ,b) g s))
		       (or (not (ch07-entails-enum a `(and ,b ,g) s))
			   (and (ch07-entails-enum a b s)
				(ch07-entails-enum a g s))))))
   t)
  ((list (ch07-entails-tt '(or A B) '(or A B))
	 (ch07-entails-tt '(or A B) 'A) (ch07-entails-tt '(or A B) 'B))
   '(t nil nil))

  ;; 7-Logical-Agents/ex_9
  "ch07-ex09: model counts by enumeration equal those by DPLL with blocking"
  ((every #'(lambda (s) (= (ch07-count-models s '(A B C D))
			   (ch07-dpll-count s '(A B C D))))
	  '((or B C) (or (not A) (not B) (not C) (not D))
	    (and (=> A B) A (not B) C D)))
   t)

  ;; 7-Logical-Agents/ex_11
  "ch07-ex11: every standard logical equivalence is valid"
  ((every #'(lambda (pair) (eq (validity `(<=> ,(first pair) ,(second pair)))
			       'valid))
	  '(((and A B) (and B A)) ((or A B) (or B A))
	    ((and (and A B) C) (and A (and B C)))
	    ((or (or A B) C) (or A (or B C)))
	    ((not (not A)) A) ((=> A B) (=> (not B) (not A)))
	    ((=> A B) (or (not A) B)) ((<=> A B) (and (=> A B) (=> B A)))
	    ((not (and A B)) (or (not A) (not B)))
	    ((not (or A B)) (and (not A) (not B)))
	    ((and A (or B C)) (or (and A B) (and A C)))
	    ((or A (and B C)) (and (or A B) (or A C)))))
   t)

  ;; 7-Logical-Agents/ex_12
  "ch07-ex12: VALIDITY and DPLL classify each sentence consistently"
  ((every #'ch07-satisfiable-verdicts-agree
	  '((=> Smoke Smoke) (=> Smoke Fire)
	    (=> (=> Smoke Fire) (=> (not Smoke) (not Fire)))
	    (or Smoke Fire (not Fire))
	    (<=> (=> (and Smoke Heat) Fire) (or (=> Smoke Fire) (=> Heat Fire)))
	    (=> (=> Smoke Fire) (=> (and Smoke Heat) Fire))
	    (or Big Dumb (=> Big Dumb))))
   t)

  ;; 7-Logical-Agents/ex_13
  "ch07-ex13: VALIDITY and DPLL classify each sentence consistently"
  ((every #'ch07-satisfiable-verdicts-agree
	  '((=> Smoke Smoke) (=> Smoke Fire)
	    (=> (=> Smoke Fire) (=> (not Smoke) (not Fire)))
	    (or Smoke Fire (not Fire))
	    (<=> (=> (and Smoke Heat) Fire) (or (=> Smoke Fire) (=> Heat Fire)))
	    (or Big Dumb (=> Big Dumb))
	    (or (and Big Dumb) (not Dumb))))
   t)

  ;; 7-Logical-Agents/ex_15
  "ch07-ex15: resolution derives ~A and ~B from the clausal-form sentences"
  ((pl-resolution (conjunction *ch07-s1-s6-25*) '(not A)) t)
  ((pl-resolution (conjunction *ch07-s1-s6-25*) '(not B)) t)
  ((ch07-entails-tt (conjunction *ch07-s1-s6-25*) '(and (not A) (not B))) t)

  ;; 7-Logical-Agents/ex_16
  "ch07-ex16: a clause is equivalent to its implicative form"
  ((loop for m from 1 to 3
	 always (loop for n from 1 to 3
		      always (let ((ps (ch07-symbols "P" m))
				   (qs (ch07-symbols "Q" n)))
			       (eq (validity
				    `(<=> ,(disjunction
					    (append (mapcar #'(lambda (p) `(not ,p)) ps)
						    qs))
					  (=> ,(conjunction ps) ,(disjunction qs))))
				   'valid))))
   t)

  ;; 7-Logical-Agents/ex_17
  "ch07-ex17: the candidates compared with the reading R => (E <=> C)"
  ((setf ch07-reference '(=> R (<=> E C))))
  ((eq (validity `(<=> (=> R (<=> E C)) ,ch07-reference)) 'valid) t)
  "(R ^ E) <=> C differs from it when R is false and C is true:"
  ((list (eval-truth '(<=> (and R E) C) '((R . false) (E . false) (C . true)))
	 (eval-truth ch07-reference '((R . false) (E . false) (C . true))))
   '(nil t))
  "R => ((C => E) | ~E) is valid, while the reference is not:"
  ((list (validity '(=> R (or (=> C E) (not E)))) (validity ch07-reference))
   '(valid satisfiable))

  ;; 7-Logical-Agents/ex_18
  "ch07-ex18: the chain for n=5 has n+1 models, also found by backtracking"
  ((length (ch07-chain-models-enum 5)) 6)
  ((ch07-same-set-p (ch07-chain-models-enum 5)
		    (ch07-all-solutions (pl-sentence->clauses (ch07-chain 5))
					(ch07-symbols "X" 5)))
   t)

  ;; 7-Logical-Agents/ex_19
  "ch07-ex19: the chain for n=4 has n+1 models, also found by backtracking"
  ((length (ch07-chain-models-enum 4)) 5)
  ((ch07-same-set-p (ch07-chain-models-enum 4)
		    (ch07-all-solutions (pl-sentence->clauses (ch07-chain 4))
					(ch07-symbols "X" 4)))
   t)

  ;; 7-Logical-Agents/ex_20
  "ch07-ex20: five 3-literal clauses are satisfiable; all eight signs are not"
  ((setf ch07-eight
	 (loop for sa in '(t nil)
	       nconc (loop for sb in '(t nil)
			   nconc (loop for sc in '(t nil)
				       collect (list (if sa 'A '(not A))
						     (if sb 'B '(not B))
						     (if sc 'C '(not C))))))))
  ((dpll-satisfiable (conjunction (mapcar #'disjunction ch07-eight))) nil)
  ((every #'(lambda (s)
	      (dpll-satisfiable (conjunction (mapcar #'disjunction s))))
	  (ch07-subsets ch07-eight 5))
   t)
  ((every #'(lambda (s)
	      (dpll-satisfiable (conjunction (mapcar #'disjunction s))))
	  (ch07-subsets ch07-eight 7))
   t)
  ((loop repeat 200 always (dpll-satisfiable (ch07-random-kcnf 3 5 5))) t)

  ;; 7-Logical-Agents/ex_21
  "ch07-ex21: resolution derives G from the 2-CNF sentence"
  ((setf ch07-2cnf '(and (or A B) (or (not A) C) (or (not B) D) (or (not C) G)
		     (or (not D) G))))
  ((pl-resolution ch07-2cnf 'G) t)
  ((ch07-entails-tt ch07-2cnf 'G) t)

  ;; 7-Logical-Agents/ex_23
  "ch07-ex23: enumeration, CNF and resolution agree on the party sentence"
  ((setf ch07-party '(=> (or (=> Food Party) (=> Drinks Party))
			 (=> (and Food Drinks) Party))))
  ((ch07-satisfiable-verdicts-agree ch07-party) t)
  ((every #'(lambda (side) (eq (validity `(<=> ,side ,(->cnf side))) 'valid))
	  (args ch07-party))
   t)
  ((eq (pl-resolution 'true ch07-party) (eq (validity ch07-party) 'valid)) t)

  ;; 7-Logical-Agents/ex_24
  "ch07-ex24: a DNF conversion is equivalent, and DNF satisfiability agrees"
  "with DPLL"
  ((every #'(lambda (s) (eq (validity `(<=> ,s ,(ch07-dnf s))) 'valid))
	  (list ch07-party ch07-unicorn '(<=> A (or B E)) '(not (=> A (and B C)))))
   t)
  ((setf ch07-cycle '(and (=> A B) (=> B C) (=> C (not A)))))
  ((setf ch07-dnf-model (ch07-dnf-satisfy (ch07-dnf-terms ch07-cycle))) *)
  ((pl-satisfies-p ch07-dnf-model ch07-cycle) t)
  ((not (null (dpll-satisfiable ch07-cycle))) t)
  ((ch07-dnf-satisfy (ch07-dnf-terms '(and A (not A)))) nil)

  ;; 7-Logical-Agents/ex_25
  "ch07-ex25: ->CNF of S1-S6 is equivalent, and DPLL's model satisfies them"
  ((ch07-cnf-and-dpll-agree *ch07-s1-s6-25*) *)

  ;; 7-Logical-Agents/ex_26
  "ch07-ex26: ->CNF of S1-S6 is equivalent, and DPLL's model satisfies them"
  ((ch07-cnf-and-dpll-agree *ch07-s1-s6-26*) *)

  ;; 7-Logical-Agents/ex_27
  "ch07-ex27: random 4-CNF is satisfiable at least as often as 3-CNF"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 27))
	  (let ((sat3 (loop repeat 20 count (dpll-satisfiable
					     (ch07-random-kcnf 3 8 36))))
		(sat4 (loop repeat 20 count (dpll-satisfiable
					     (ch07-random-kcnf 4 8 36)))))
	    (>= sat4 sat3)))
   t)

  ;; 7-Logical-Agents/ex_28
  "ch07-ex28: k of n has C(n,k) models; DPLL tells safe squares and mines"
  ((loop for n from 1 to 5
	 always (loop for k from 0 to n
		      always (let ((vars (ch07-symbols "Y" n)))
			       (= (ch07-count-models (ch07-exactly k vars) vars)
				  (ch07-binomial n k)))))
   t)
  "A 1x4 board: [1] and [4] probed, showing 1 and 0 neighboring mines."
  ((setf ch07-mines `(and (not X1) (not X4) ,(ch07-exactly 1 '(X2))
			  ,(ch07-exactly 0 '(X3)))))
  ((dpll-satisfiable `(and ,ch07-mines X3)) nil)
  ((dpll-satisfiable `(and ,ch07-mines (not X2))) nil)

  ;; 7-Logical-Agents/ex_30
  "ch07-ex30: forward chaining proves Q, and KB ^ ~Q is unsatisfiable"
  ((setf ch07-horn '("P => Q" "L ^ M => P" "B ^ L => M" "A ^ P => L"
		     "A ^ B => L" "A" "B")))
  ((pl-fc-entails ch07-horn "Q") t)
  ((dpll-satisfiable `(and ,@(mapcar #'logic ch07-horn) (not Q))) nil)

  ;; 7-Logical-Agents/ex_33
  "ch07-ex33: resolution proves that ~S and a at t give ~S at t+1"
  ((setf ch07-axioms '(and (<=> S1 (or (and S0 A0) (and (not S0) B0)))
			   (<=> A0 (not B0)))))
  ((pl-resolution `(and ,ch07-axioms (not S0) A0) '(not S1)) t)
  ((ch07-entails-tt `(and ,ch07-axioms (not S0) A0) '(not S1)) t)
  )
