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

;;;; Helpers for the values of the community answers

(defun ch09-values (bindings variables)
  "The values of VARIABLES under BINDINGS."
  (mapcar #'(lambda (v) (subst-bindings bindings v)) variables))

(defun ch09-shape (clause)
  "CLAUSE with every variable written V and every Skolem constant SK, its
  literals sorted: the form in which the community answer prints it."
  (labels ((rename (x)
	     (cond ((variable? x) 'v)
		   ((and (symbolp x) (> (length (symbol-name x)) 2)
			 (string= "SK" (symbol-name x) :end2 2))
		    'sk)
		   ((consp x) (cons (rename (car x)) (rename (cdr x))))
		   (t x))))
    (sort (mapcar #'rename clause) #'string< :key #'prin1-to-string)))

(defun ch09-head-clauses (kind)
  "The shapes of the clauses of the premise and of the negated conclusion
  of the head exercises, for KIND (Horse or Sheep)."
  (mapcar #'ch09-shape
	  (append (fol-sentence->clauses `(forall ($x) (=> (,kind $x) (Animal $x))))
		  (fol-sentence->clauses
		   `(not (forall ($h) (=> (exists ($x) (and (,kind $x) (HeadOf $h $x)))
					  (exists ($y) (and (Animal $y)
							    (HeadOf $h $y))))))))))

;;; Backward chaining as in aima-python (FOL-BC-OR and FOL-BC-AND), which
;;; records the goals of each call of FOL-BC-AND with bindings and goals, up
;;; to the first answer.

(defun ch09-flat-conjuncts (sentence)
  "The conjuncts of SENTENCE, nested conjunctions flattened, in order."
  (if (eq (op sentence) 'and)
      (mapcan #'(lambda (s) (copy-list (ch09-flat-conjuncts s))) (args sentence))
    (list sentence)))

(defun ch09-traced-bc (clauses query)
  "The list of the goal lists of the calls, after substitution, with the
  variables of the rules written _."
  (let ((log nil)
	(query-variables (remove-if-not #'variable? (args query))))
    (labels ((render (goals b)
	       (mapcar #'(lambda (g)
			   (subst-if '_ #'(lambda (x) (and (variable? x) (not (member x query-variables))))
				     (subst-bindings b g)))
		       goals))
	     (bc-or (goal b fn)
	       (dolist (clause clauses)
		 (let* ((c (rename-variables clause))
			(rule-p (eq (op c) '=>)))
		   (bc-and (if rule-p (ch09-flat-conjuncts (arg1 c)) nil)
			   (unify (if rule-p (arg2 c) c) goal b)
			   fn))))
	     (bc-and (goals b fn)
	       (cond ((eq b +fail+) nil)
		     ((null goals) (funcall fn b))
		     (t (push (render goals b) log)
			(bc-or (subst-bindings b (first goals)) b
			       #'(lambda (b1) (bc-and (rest goals) b1 fn)))))))
      (catch 'ch09-answer
	(bc-or query +no-bindings+ #'(lambda (b) (throw 'ch09-answer b))))
      (reverse log))))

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
  "As in the community answer"
  ((ch09-values (unify '(P A B B) '(P $x $y $z)) '($x $y $z)) '(A B B))
  ((ch09-values (unify '(Older (Father $y) $y) '(Older (Father $x) John))
		'($x $y))
   '(John John))
  ((unify '(Knows (Father $y) $y) '(Knows $x $x)) +fail+)

  ;; 9-Inference-In-First-Order-Logic/ex_5
  "ch09-ex05: unifiers make both sides equal; the occurs check fails one"
  ((setf ch09-pairs-5 '(((P A A B) (P $x $y $z))
			((Q $y (G A B)) (Q (G $x $x) $y))
			((Older (Father $y) $y) (Older (Father $x) Jerry))
			((Knows (Father $y) $y) (Knows $x $x)))))
  ((every #'ch09-unifies-soundly-p ch09-pairs-5) t)
  ((not (eq (unify '(P A A B) '(P $x $y $z)) +fail+)) t)
  "As in the community answer: the most general unifiers"
  ((ch09-values (unify '(P A A B) '(P $x $y $z)) '($x $y $z)) '(A A B))
  ((ch09-values (unify '(Older (Father $y) $y) '(Older (Father $x) Jerry))
		'($x $y))
   '(Jerry Jerry))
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
  "As in the community answer: forward chaining stops with these facts"
  ((let ((kb (ch09-fol-definite-kb ch09-ex9)))
     (fol-fc-ask kb "P(B)")
     (fol-fc-ask kb "Q(A)")
     (fol-definite-kb-facts kb))
   (null (set-exclusive-or * '((P A) (Q B) (P (F B)) (P B)) :test #'equal)))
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
  "As in the community answer: the three forward-chaining steps"
  ((mapcar #'(lambda (step)
	       (destructuring-bind (rule premises) step
		 (subst-bindings (unify (arg1 rule) (cons 'and premises))
				 (arg2 rule))))
	   '(((=> (and (Leq $w $y) (Leq $x $z)) (Leq (Plus $w $x) (Plus $y $z)))
	      ((Leq 0 4) (Leq 5 9)))
	     ((=> (and (Leq $x $y) (Leq $y $z)) (Leq $x $z))
	      ((Leq 5 (Plus 5 0)) (Leq (Plus 5 0) (Plus 0 5))))
	     ((=> (and (Leq $x $y) (Leq $y $z)) (Leq $x $z))
	      ((Leq 5 (Plus 0 5)) (Leq (Plus 0 5) (Plus 4 9))))))
   '((Leq (Plus 0 5) (Plus 4 9)) (Leq 5 (Plus 0 5)) (Leq 5 (Plus 4 9))))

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
  "As in the community answer: forward chaining finds exactly these two"
  ((ask-patterns (ch09-fol-definite-kb *ch09-horse-kb*) '(Horse $h) '$h)
   (null (set-exclusive-or * '(Bluebeard Charlie))))

  ;; 9-Inference-In-First-Order-Logic/ex_17
  "ch09-ex17: backward chaining proves Criminal(West), as forward chaining"
  ((ask-patterns (ch09-horn-kb *ch09-crime*) "Criminal(x)" "x")
   (equal (remove-duplicates *) '(West)))
  ((ask-patterns (ch09-fol-definite-kb *ch09-crime*) "Criminal(x)" "x")
   '(West))
  "As in the community answer: the nonempty goal lists of the calls, in"
  "order"
  ((ch09-traced-bc (mapcar #'logic *ch09-crime*) (logic "Criminal(x)"))
   (let ((x (second (logic "Criminal(x)"))))
     (equal * `(((American ,x) (Weapon _) (Sells ,x _ _) (Hostile _))
		((Weapon _) (Sells West _ _) (Hostile _)) ((Missile _))
		((Sells West M1 _) (Hostile _)) ((Missile M1) (Owns Nono M1)) ((Owns Nono M1))
		((Hostile Nono)) ((Enemy Nono America))))))

  ;; 9-Inference-In-First-Order-Logic/ex_18
  "ch09-ex18: the member predicate on Cons/Nil lists"
  ((setf ch09-member (ch09-horn-kb '((P $x (Cons $x $y))
				     (=> (P $x $z) (P $x (Cons $y $z)))))))
  ((ask-patterns ch09-member (list 'P '$a (ch09-list->term '(2 1 3))) '$a)
   '(2 1 3))
  "As in the community answer (above and below): the solutions in order,"
  "and none for the empty list"
  ((ask-patterns ch09-member (list 'P '$a (ch09-list->term nil)) '$a) nil)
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
  "ch09-ex21: symbolic differentiation, and demodulation rewrites x+0 to x"
  ((demodulate '(= (Plus $x 0) $x) '(P (Plus (Plus A 0) 0))) '(P A))
  "As in the community answer: the derivatives, and on several functions"
  "the derivative agrees with a central difference"
  ((mapcar #'(lambda (f) (d f 'x))
	   '((- (* x x) x) (+ (^ x 3) (* 2 x)) (^ x x) (log (* x x))))
   '((- (* 2 x) 1) (+ (* 3 (^ x 2)) 2) (+ (* x (^ x (- x 1))) (* (^ x x) (log x)))
     (/ (* 2 x) (^ x 2))))
  ((loop for f in '((- (* x x) x) (+ (^ x 3) (* 2 x)) (/ (+ x 1) (* x x)) (log (* x x)) (^ x x)
		    (- x (- x)) (/ (* x 2) (- (* x 2))) (/ (^ x 2) x))
	 always (loop for point in '(0.7d0 1.3d0 2.5d0)
		      always (let ((h 1d-6))
			       (< (abs (- (expr-value (d f 'x) (list (cons 'x point)))
					  (/ (- (expr-value f (list (cons 'x (+ point h))))
						(expr-value f (list (cons 'x (- point h)))))
					     (* 2 h))))
				  1d-4))))
   t)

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
  "On the graph of the community answer the path is S, A, C, G"
  ((ch09-term->list
    (ask-pattern (ch09-horn-kb '((Successor S A) (Successor S B) (Successor A C)
				 (Successor B C) (Successor C G) (Successor A D)
				 (Goal G)
				 (=> (Goal $x) (Solve $x (Cons $x |Nil|)))
				 (=> (and (Successor $x $y) (Solve $y $p))
				     (Solve $x (Cons $x $p)))))
		 '(Solve S $p) '$p))
   '(S A C G))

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
  "As in the community answer: (1) at once, (2) and (3) after one"
  "iteration, (3) with y unbound (the bound here counts the check of the"
  "initial facts as an iteration)"
  ((ch09-bounded-fc ch09-anc-facts ch09-anc-rules '(Ancestor (Mother $y) John) 1)
   (not (eq * :bound)))
  ((list (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
			  '(Ancestor (Mother (Mother $y)) John) 1)
	 (subst-bindings (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
					  '(Ancestor (Mother (Mother $y)) John) 2)
			 '$y))
   '(:bound John))
  ((list (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
			  '(Ancestor (Mother (Mother (Mother $y))) (Mother $y)) 1)
	 (variable? (subst-bindings
		     (ch09-bounded-fc ch09-anc-facts ch09-anc-rules
				      '(Ancestor (Mother (Mother (Mother $y)))
					(Mother $y))
				      2)
		     '$y)))
   '(:bound t))

  ;; 9-Inference-In-First-Order-Logic/ex_24
  "ch09-ex24: the barber sentence is refuted by resolution"
  ((ch09-refutes nil '(exists ($p) (forall ($q) (<=> (S $p $q)
						     (not (S $q $q))))))
   t)
  "As in the community answer: S(P, q) | S(q, q) and ~S(P, q) | ~S(q, q),"
  "with P the Skolem constant"
  ((mapcar #'ch09-shape
	   (fol-sentence->clauses '(exists ($p) (forall ($q) (<=> (S $p $q)
								 (not (S $q $q)))))))
   (null (set-exclusive-or * '(((S sk v) (S v v)) ((not (S sk v)) (not (S v v))))
			   :test #'equal)))

  ;; 9-Inference-In-First-Order-Logic/ex_26
  "ch09-ex26: two clauses with two resolvents that are not variants"
  ((setf ch09-resolvents (fol-resolvents '((P $x) (Q $x))
					 '((not (P A)) (not (Q B))))))
  ((length ch09-resolvents) 2)
  ((string= (fol-canonical-key (first ch09-resolvents))
	    (fol-canonical-key (second ch09-resolvents)))
   nil)
  "As in the community answer"
  ((mapcar #'fol-canonical-key
	   (fol-resolvents '((P $x) (Q $x)) '((not (P A)) (not (P B)))))
   (null (set-exclusive-or * (list (fol-canonical-key '((Q A) (not (P B))))
				   (fol-canonical-key '((Q B) (not (P A)))))
			   :test #'string=)))

  ;; 9-Inference-In-First-Order-Logic/ex_27
  "ch09-ex27: the head of a horse is the head of an animal"
  ((ch09-refutes '((forall ($x) (=> (Horse $x) (Animal $x))))
		 '(not (forall ($h) (=> (exists ($y) (and (Horse $y)
							  (HeadOf $h $y)))
					(exists ($z) (and (Animal $z)
							  (HeadOf $h $z)))))))
   t)

  ;; 9-Inference-In-First-Order-Logic/ex_28
  "As in the community answer: one clause for the premise, three for the"
  "negated conclusion"
  ((ch09-head-clauses 'Horse)
   (null (set-exclusive-or * '(((Animal v) (not (Horse v)))
			       ((not (Animal v)) (not (HeadOf sk v)))
			       ((HeadOf sk sk)) ((Horse sk)))
			   :test #'equal)))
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
  "As in the community answer: one step with {x/X, y/Y} in (f), the occurs"
  "check in (g)"
  ((ch09-values (unify '(Geq $x Y) '(Geq X $y)) '($x $y)) '(X Y))
  ((unify '(Geq $x (F $x)) '(Geq (G $y) $y)) +fail+)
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
  "As in the community answer: the lattice of Employs(IBM, y) has four"
  "nodes, and the query Employs(x, Father(x)) unifies only with the second"
  "sentence"
  ((every #'(lambda (node) (not (eq (unify node '(Employs IBM $y)) +fail+)))
	  '((Employs $x $y) (Employs IBM $y) (Employs $x $x) (Employs IBM IBM)))
   t)
  ((unify '(Employs $x (Father $x)) ch09-base) +fail+)
  ((ch09-values (unify '(Employs $x (Father $x)) '(Employs IBM $y)) '($x $y))
   '(IBM (Father IBM)))

  ;; 9-Inference-In-First-Order-Logic/ex_10
  "ch09-ex10: as in the community answer, one definite clause and 9 ground"
  "facts encode any 3-SAT problem (1 for true, 0 for false; Neg and"
  "Either are the Not and Or of the answer, which here are connectives)"
  ((setq ch09-sat-facts
	 (append '((Neg 1 0) (Neg 0 1))
		 (loop for a in '(1 0)
		       append (loop for b in '(1 0)
				    append (loop for c in '(1 0)
						 unless (= 0 a b c)
						 collect (list 'Either a b c)))))))
  ((length ch09-sat-facts) 9)
  ((flet ((sat-clause (clauses)
	    (flet ((lit (l) (intern (format nil "$~A~D" (if (> l 0) "X" "N") (abs l)))))
	      `(=> (and ,@(loop for i from 1 to 3 collect (list 'Neg (lit i) (lit (- i))))
			,@(mapcar #'(lambda (c) (cons 'Either (mapcar #'lit c))) clauses))
		   Satisfiable))))
     (list (not (null (ask (ch09-horn-kb (append ch09-sat-facts
						  (list (sat-clause '((1 2 -3) (-1 2 3)
								      (-2 -3 1) (-1 -2 -3))))))
			   'Satisfiable)))
	   (not (null (ask (ch09-horn-kb
			    (append ch09-sat-facts
				    (list (sat-clause
					   (loop for sa in '(1 -1)
						 append (loop for sb in '(1 -1)
							      append (loop for sc in '(1 -1)
									   collect (list sa (* 2 sb) (* 3 sc)))))))))
			   'Satisfiable)))))
   '(t nil))
  )

