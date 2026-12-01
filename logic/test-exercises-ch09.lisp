;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/test-exercises-ch09.lisp

;;;; Tests of the exercises of chapter 9

;;;; Depth-bounded backward chaining on a HORN-KB

;;; BACK-CHAIN-EACH (horn.lisp) is depth-first and unbounded, so it loops on
;;; recursive clauses.  CH09-BC is the same algorithm on goals that carry
;;; the depth left to them: a goal with no depth left is not expanded, and
;;; ON-CUTOFF is called instead.

(defun ch09-bc (kb goals bindings fn on-cutoff)
  "Solve GOALS, a list of (goal . depth), calling FN on each answer."
  (cond ((eq bindings +fail+) nil)
	((null goals) (funcall fn bindings))
	(t (destructuring-bind (goal . depth) (first goals)
	     (if (<= depth 0)
		 (funcall on-cutoff)
	       (dolist (clause (gethash (op goal) (horn-kb-table kb)))
		 (let ((c (rename-variables clause)))
		   (ch09-bc kb
			    (append (mapcar #'(lambda (g) (cons g (- depth 1)))
					    (conjuncts (arg1 c)))
				    (rest goals))
			    (unify goal (arg2 c) bindings)
			    fn on-cutoff))))))))

(defun ch09-bc-answers (kb query pattern depth)
  "All the answers to QUERY found within DEPTH, as instances of PATTERN,
  and whether some branch was cut off."
  (let ((answers nil) (cutoff nil))
    (ch09-bc kb (list (cons query depth)) +no-bindings+
	     #'(lambda (b) (push (subst-bindings b pattern) answers))
	     #'(lambda () (setf cutoff t)))
    (values (nreverse answers) cutoff)))

(defun ch09-bc-prove (kb query depth)
  "The bindings of the first proof of QUERY within DEPTH, or NIL."
  (catch 'ch09-proved
    (ch09-bc kb (list (cons query depth)) +no-bindings+
	     #'(lambda (b) (throw 'ch09-proved b))
	     #'(lambda () nil))
    nil))

(defun ch09-id-prove (kb query max-depth)
  "Iterative deepening on CH09-BC-PROVE: the bindings and the depth of the
  first proof, or NIL."
  (loop for d from 1 to max-depth
	do (let ((b (ch09-bc-prove kb query d)))
	     (when b (return (values b d))))))

(defun ch09-bc-depth-first (kb query bound)
  "Plain depth-first backward chaining that gives up as soon as a branch
  is deeper than BOUND: :PROVED, :CUTOFF, or :FAILED."
  (catch 'ch09-dfs
    (ch09-bc kb (list (cons query bound)) +no-bindings+
	     #'(lambda (b) (declare (ignore b)) (throw 'ch09-dfs :proved))
	     #'(lambda () (throw 'ch09-dfs :cutoff)))
    :failed))

(defun ch09-horn-kb (sentences)
  (let ((kb (make-horn-kb)))
    (dolist (s sentences kb) (tell kb s))))

(defun ch09-fol-definite-kb (sentences)
  (let ((kb (make-fol-definite-kb)))
    (dolist (s sentences kb) (tell kb s))))

;;;; Resolution and forward chaining helpers

(defun ch09-refutes (premises negated-conclusion &key (max-clauses 2000))
  "Does FOL-RESOLUTION refute PREMISES plus NEGATED-CONCLUSION?  The first
  clause of the negated conclusion is the set of support (FOL-RESOLUTION
  takes it as a negated query), the others join the premises."
  (let* ((clauses (fol-sentence->clauses negated-conclusion))
	 (query (conjunction (mapcar #'pl-negate-literal (first clauses)))))
    (fol-resolution (append premises (mapcar #'disjunction (rest clauses)))
		    query :max-clauses max-clauses)))

(defun ch09-fc-match (facts premises bindings fn)
  (if (null premises)
      (funcall fn bindings)
    (dolist (fact facts)
      (let ((b (unify (first premises) (rename-variables fact) bindings)))
	(unless (eq b +fail+)
	  (ch09-fc-match facts (rest premises) b fn))))))

(defun ch09-bounded-fc (facts rules query max-iterations)
  "Forward chaining in iterations: stop with the bindings when a fact
  unifies with QUERY, else add every fact inferred from the facts of the
  previous iteration.  Facts may contain variables.  Return :BOUND after
  MAX-ITERATIONS iterations."
  (dotimes (j max-iterations :bound)
    (dolist (fact facts)
      (let ((b (unify query (rename-variables fact))))
	(unless (eq b +fail+) (return-from ch09-bounded-fc b))))
    (let ((new nil))
      (dolist (rule rules)
	(let ((r (rename-variables rule)))
	  (ch09-fc-match
	   facts (conjuncts (arg1 r)) +no-bindings+
	   #'(lambda (theta)
	       (let ((q (subst-bindings theta (arg2 r))))
		 (unless (or (some #'(lambda (f) (renaming? q f)) facts)
			     (some #'(lambda (f) (renaming? q f)) new))
		   (push q new)))))))
      (setf facts (append facts (nreverse new))))))

;;;; Lists as Cons/Nil terms

(defun ch09-list->term (list)
  (if (null list)
      '|Nil|
    (list 'Cons (first list) (ch09-list->term (rest list)))))

(defun ch09-term->list (term)
  (if (eq term '|Nil|) nil (cons (arg1 term) (ch09-term->list (arg2 term)))))

;;;; Knowledge bases

(defparameter *ch09-horse-kb*
  '((=> (Horse $x) (Mammal $x)) (=> (Cow $x) (Mammal $x))
    (=> (Pig $x) (Mammal $x))
    (=> (and (Offspring $x $y) (Horse $y)) (Horse $x))
    (Horse Bluebeard) (Parent Bluebeard Charlie)
    (=> (Offspring $x $y) (Parent $y $x))
    (=> (Parent $x $y) (Offspring $y $x))
    (=> (Mammal $x) (Parent (G $x) $x)))
  "The horse sentences as definite clauses; G is the Skolem function of
  the parent of a mammal.")

(defun ch09-leq-kb (a b)
  "The eight axioms of the <= exercises, with the facts A <= 3 (or 4) and
  B <= 9 given as (LEQ 0 A) and (LEQ B 9)."
  (ch09-horn-kb
   `((Leq 0 ,a) (Leq ,b 9) (Leq $x $x) (Leq $x (Plus $x 0))
     (Leq (Plus $x 0) $x) (Leq (Plus $x $y) (Plus $y $x))
     (=> (and (Leq $w $y) (Leq $x $z)) (Leq (Plus $w $x) (Plus $y $z)))
     (=> (and (Leq $x $y) (Leq $y $z)) (Leq $x $z)))))

(defparameter *ch09-sort-kb*
  '((Select $x (Cons $x $t) $t)
    (=> (Select $x $t $r) (Select $x (Cons $h $t) (Cons $h $r)))
    (Perm |Nil| |Nil|)
    (=> (and (Select $h $l $r) (Perm $r $t)) (Perm $l (Cons $h $t)))
    (Sorted |Nil|) (Sorted (Cons $x |Nil|))
    (=> (and (Leq $x $y) (Sorted (Cons $y $t)))
	(Sorted (Cons $x (Cons $y $t))))
    (=> (and (Perm $l $s) (Sorted $s)) (Sort $l $s)))
  "Sorting by permutation, as definite clauses.")

(defparameter *ch09-search-kb*
  '((Successor A B) (Successor A C) (Successor B D) (Successor C E)
    (Successor D F) (Goal E)
    (=> (Goal $x) (Solve $x (Cons $x |Nil|)))
    (=> (and (Successor $x $y) (Solve $y $p)) (Solve $x (Cons $x $p))))
  "A small state graph and the Solve predicate.")

(defparameter *ch09-crime*
  '("American(x) ^ Weapon(y) ^ Sells(x,y,z) ^ Hostile(z) => Criminal(x)"
    "Owns(Nono,M1)" "Missile(M1)"
    "Missile(x) ^ Owns(Nono,x) => Sells(West,x,Nono)"
    "Missile(x) => Weapon(x)" "Enemy(x,America) => Hostile(x)"
    "American(West)" "Enemy(Nono,America)"))

(defun ch09-unifies-soundly-p (pair)
  "When UNIFY returns a substitution, does it make the two sides equal?"
  (let ((b (unify (first pair) (second pair))))
    (or (eq b +fail+)
	(equal (subst-bindings b (first pair)) (subst-bindings b (second pair))))))

;;;; The subsumption lattice of a literal (exercise 9.6)

(defvar *ch09-fresh* 0)

(defun ch09-fresh-variable ()
  (intern (format nil "$V~D" (incf *ch09-fresh*))))

(defun ch09-generalizations (term)
  "Every term obtained from TERM by replacing some subterms with new
  variables (TERM itself included)."
  (cons (ch09-fresh-variable)
	(if (consp term)
	    (mapcar #'(lambda (args) (cons (first term) args))
		    (ch09-cross (mapcar #'ch09-generalizations (rest term))))
	  (list term))))

(defun ch09-cross (lists)
  "The cartesian product of LISTS, as a list of lists."
  (if (null lists)
      (list nil)
    (loop for x in (first lists)
	  nconc (mapcar #'(lambda (rest) (cons x rest))
			(ch09-cross (rest lists))))))

(defun ch09-lattice (literal)
  "The nodes of the subsumption lattice of LITERAL."
  (mapcar #'(lambda (args) (cons (first literal) args))
	  (ch09-cross (mapcar #'ch09-generalizations (rest literal)))))

(defun ch09-subsumes-p (a b)
  "Does literal A subsume literal B?"
  (fol-subsumes? (list a) (list b)))

(deftest exercises-ch09
  "Test the exercises of chapter 9"

  ;; 9-Inference-In-First-Order-Logic/ex_4
  "ch09-ex04: unifiers make both sides equal; the occurs check fails one"
  ((setf ch09-pairs-4 '(((P A B B) (P $x $y $z))
			((Q $y (G A B)) (Q (G $x $x) $y))
			((Older (Father $y) $y) (Older (Father $x) John))
			((Knows (Father $y) $y) (Knows $x $x)))))
  ((every #'ch09-unifies-soundly-p ch09-pairs-4) t)
  ((not (eq (unify '(P A B B) '(P $x $y $z)) +fail+)) t)
  ((unify '(Knows (Father $y) $y) '(Knows $x $x)) +fail+)

  ;; 9-Inference-In-First-Order-Logic/ex_5
  "ch09-ex05: unifiers make both sides equal; the occurs check fails one"
  ((setf ch09-pairs-5 '(((P A A B) (P $x $y $z))
			((Q $y (G A B)) (Q (G $x $x) $y))
			((Older (Father $y) $y) (Older (Father $x) Jerry))
			((Knows (Father $y) $y) (Knows $x $x)))))
  ((every #'ch09-unifies-soundly-p ch09-pairs-5) t)
  ((not (eq (unify '(P A A B) '(P $x $y $z)) +fail+)) t)
  ((unify '(Knows (Father $y) $y) '(Knows $x $x)) +fail+)

  ;; 9-Inference-In-First-Order-Logic/ex_7
  "ch09-ex07: forward chaining derives Mammal(Bluebeard) and Horse(Charlie)"
  ((setf ch09-horses (ch09-fol-definite-kb *ch09-horse-kb*)))
  ((fol-fc-ask ch09-horses '(Mammal Bluebeard)) *)
  ((fol-fc-ask ch09-horses '(Horse Charlie)) *)

  ;; 9-Inference-In-First-Order-Logic/ex_8
  "ch09-ex08: P(x,F(x)) does not unify with P(q,q), so resolution cannot"
  "derive P(q,q) from the Skolemized premise"
  ((unify '(P $x (F $x)) '(P $q $q)) +fail+)
  ((setf ch09-premise '(forall ($x) (exists ($y) (P $x $y)))))
  ((let ((clauses (fol-sentence->clauses ch09-premise)))
     (and (= (length clauses) 1)
	  (let ((literal (first (first clauses))))
	    (and (consp (third literal))
		 (member (second literal) (args (third literal)))))))
   *)
  ((fol-resolution (list ch09-premise) '(P $q $q)) nil)

  ;; 9-Inference-In-First-Order-Logic/ex_9
  "ch09-ex09: forward chaining derives P(B) and not Q(A); depth-first"
  "backward chaining on P(B) goes past any depth bound"
  ((setf ch09-ex9 '("P(F(x)) => P(x)" "Q(x) => P(F(x))" "P(A)" "Q(B)")))
  ((fol-fc-ask (ch09-fol-definite-kb ch09-ex9) "P(B)") *)
  ((fol-fc-ask (ch09-fol-definite-kb ch09-ex9) "Q(A)") +fail+)
  ((ch09-bc-depth-first (ch09-horn-kb ch09-ex9) (logic "P(B)") 10) :cutoff)
  ((ch09-bc-depth-first (ch09-horn-kb ch09-ex9) (logic "P(B)") 50) :cutoff)
  "With backtracking at the bound instead, the proof is found:"
  ((ch09-id-prove (ch09-horn-kb ch09-ex9) (logic "P(B)") 6) *)

  ;; 9-Inference-In-First-Order-Logic/ex_11
  "ch09-ex11: depth-bounded backward chaining proves 7 <= 3+9"
  ((ch09-id-prove (ch09-leq-kb 3 7) '(Leq 7 (Plus 3 9)) 5) *)

  ;; 9-Inference-In-First-Order-Logic/ex_12
  "ch09-ex12: depth-bounded backward chaining proves 5 <= 4+9"
  ((ch09-id-prove (ch09-leq-kb 4 5) '(Leq 5 (Plus 4 9)) 5) *)

  ;; 9-Inference-In-First-Order-Logic/ex_13
  "ch09-ex13: with no siblings, the man's father is the speaker"
  ((fol-resolution '("Father(HisFather,Man)" "Father(MyFather,Me)"
		     "Son(HisFather,MyFather)" "~Son(x,y) | Child(x,y)"
		     "~Father(p,Me) | ~Child(x,p) | Equal(x,Me)")
		   "Father(Me,Man)" :equality t)
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_16
  "ch09-ex16: bounded backward chaining enumerates horses, each entailed"
  ((setf ch09-horse-answers
	 (remove-duplicates
	  (ch09-bc-answers (ch09-horn-kb *ch09-horse-kb*) '(Horse $h) '$h 4)
	  :test #'equal)))
  ((subsetp '(Bluebeard Charlie) ch09-horse-answers) t)
  ((every #'(lambda (h) (fol-fc-ask ch09-horses (list 'Horse h)))
	  ch09-horse-answers)
   *)
  ((nth-value 1 (ch09-bc-answers (ch09-horn-kb *ch09-horse-kb*)
				 '(Horse $h) '$h 4))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_17
  "ch09-ex17: backward chaining proves Criminal(West), as forward chaining"
  ((ask-patterns (ch09-horn-kb *ch09-crime*) "Criminal(x)" "x")
   (equal (remove-duplicates *) '(West)))
  ((ask-patterns (ch09-fol-definite-kb *ch09-crime*) "Criminal(x)" "x")
   '(West))

  ;; 9-Inference-In-First-Order-Logic/ex_18
  "ch09-ex18: the member predicate on Cons/Nil lists"
  ((setf ch09-member (ch09-horn-kb '((P $x (Cons $x $y))
				     (=> (P $x $z) (P $x (Cons $y $z)))))))
  ((ask-patterns ch09-member (list 'P '$a (ch09-list->term '(2 1 3))) '$a)
   '(2 1 3))
  ((ask-patterns ch09-member (list 'P 2 (ch09-list->term '(1 $a 3))) '$a)
   '(2))

  ;; 9-Inference-In-First-Order-Logic/ex_19
  "ch09-ex19: the member predicate on Cons/Nil lists"
  ((ask-patterns ch09-member (list 'P '$a (ch09-list->term '(1 2 3))) '$a)
   '(1 2 3))
  ((ask-patterns ch09-member (list 'P 2 (ch09-list->term '(1 $a 3))) '$a)
   '(2))

  ;; 9-Inference-In-First-Order-Logic/ex_20
  "ch09-ex20: sorting by definite clauses agrees with SORT"
  ((setf ch09-sorter
	 (let ((kb (ch09-horn-kb *ch09-sort-kb*)))
	   (loop for i from 1 to 5
		 do (loop for j from i to 5 do (tell kb (list 'Leq i j))))
	   kb)))
  ((every #'(lambda (l)
	      (equal (ch09-term->list
		      (ask-pattern ch09-sorter
				   (list 'Sort (ch09-list->term l) '$s) '$s))
		     (sort (copy-list l) #'<)))
	  '((3 1 2) (5 4 3 2) (1 2 3) (2 5 1 4) (4)))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_21
  "ch09-ex21: demodulation rewrites x+0 to x (the derivative part is not"
  "tested)"
  ((demodulate '(= (Plus $x 0) $x) '(P (Plus (Plus A 0) 0))) '(P A))

  ;; 9-Inference-In-First-Order-Logic/ex_22
  "ch09-ex22: Solve returns a path of successors that ends in a goal"
  ((setf ch09-path (ch09-term->list
		    (ask-pattern (ch09-horn-kb *ch09-search-kb*)
				 '(Solve A $p) '$p))))
  ((and (eq (first ch09-path) 'A)
	(member (list 'Goal (car (last ch09-path))) *ch09-search-kb*
		:test #'equal)
	(loop for (x y) on ch09-path while y
	      always (member (list 'Successor x y) *ch09-search-kb*
			     :test #'equal)))
   *)

  ;; 9-Inference-In-First-Order-Logic/ex_23
  "ch09-ex23: bounded forward chaining answers Ancestor(Mother(y),John) with"
  "y/John, and never answers the query that cannot be derived"
  ((setf ch09-anc-facts '((Ancestor (Mother $x) $x))
	 ch09-anc-rules '((=> (and (Ancestor $x $y) (Ancestor $y $z))
			      (Ancestor $x $z)))))
  ((subst-bindings (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
				    '(Ancestor (Mother $y) John) 5)
		   '$y)
   'John)
  ((subst-bindings (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
				    '(Ancestor (Mother (Mother $y)) John) 5)
		   '$y)
   'John)
  ((ch09-bounded-fc ch09-anc-facts ch09-anc-rules
		    '(Ancestor (Mother John) (Mother (Mother John))) 5)
   :bound)

  ;; 9-Inference-In-First-Order-Logic/ex_24
  "ch09-ex24: the barber sentence is refuted by resolution"
  ((ch09-refutes nil '(exists ($p) (forall ($q) (<=> (S $p $q)
						     (not (S $q $q))))))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_26
  "ch09-ex26: two clauses with two resolvents that are not variants"
  ((setf ch09-resolvents (fol-resolvents '((P $x) (Q $x))
					 '((not (P A)) (not (Q B))))))
  ((length ch09-resolvents) 2)
  ((string= (fol-canonical-key (first ch09-resolvents))
	    (fol-canonical-key (second ch09-resolvents)))
   nil)

  ;; 9-Inference-In-First-Order-Logic/ex_27
  "ch09-ex27: the head of a horse is the head of an animal"
  ((ch09-refutes '((forall ($x) (=> (Horse $x) (Animal $x))))
		 '(not (forall ($h) (=> (exists ($y) (and (Horse $y)
							  (HeadOf $h $y)))
					(exists ($z) (and (Animal $z)
							  (HeadOf $h $z)))))))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_28
  "ch09-ex28: the head of a sheep is the head of an animal"
  ((ch09-refutes '((forall ($x) (=> (Sheep $x) (Animal $x))))
		 '(not (forall ($h) (=> (exists ($y) (and (Sheep $y)
							  (HeadOf $h $y)))
					(exists ($z) (and (Animal $z)
							  (HeadOf $h $z)))))))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_29
  "ch09-ex29: resolution proves (A) from (B), not (B) from (A)"
  ((ch09-refutes '((exists ($y) (forall ($x) (Geq $x $y))))
		 '(not (forall ($x) (exists ($y) (Geq $x $y)))))
   t)
  ((ch09-refutes '((forall ($x) (exists ($y) (Geq $x $y))))
		 '(not (exists ($y) (forall ($x) (Geq $x $y)))))
   nil)

  ;; 9-Inference-In-First-Order-Logic/ex_6
  "ch09-ex06: the subsumption lattice of Employs(Mother(John), Father(Richard))"
  ((setq ch09-base '(Employs (Mother John) (Father Richard))
	 ch09-lattice (ch09-lattice ch09-base)))
  ((length ch09-lattice) 9)
  ((every #'(lambda (node) (and (unify node ch09-base)
				(ch09-subsumes-p node ch09-base)))
	  ch09-lattice)
   t)
  ((loop for parent in ch09-lattice
	 always (loop for child in ch09-lattice
		      always (or (eq parent child)
				 (not (ch09-subsumes-p parent child))
				 (ch09-subsumes-p child parent)
				 (unify parent child))))
   t)
  "The top of the lattice subsumes every node and has only variables:"
  ((remove-if-not #'(lambda (n) (every #'(lambda (m) (ch09-subsumes-p n m))
				      ch09-lattice))
		  ch09-lattice)
   (and (= (length *) 1)
	(every #'variable? (rest (first *)))))
  )
