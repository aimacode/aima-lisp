;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/test-exercises-ch19.lisp

;;;; Tests of the exercises of chapter 19

;;; Resolution with clauses written as infix strings

(defun ch19-clause (string)
  "The single clause of the infix sentence STRING."
  (first (fol-sentence->clauses string)))

(defun ch19-resolvent-p (c1 c2 c)
  "Is the clause C, up to variable renaming, a resolvent of C1 and C2?"
  (member (fol-canonical-key (ch19-clause c))
	  (mapcar #'fol-canonical-key
		  (fol-resolvents (ch19-clause c1) (ch19-clause c2)))
	  :test #'string=))

;;; The literals FOIL may add, up to renaming of the new variables

(defun ch19-canonical-args (args old)
  "ARGS with the new variables (those not in OLD) renamed N1, N2, ... in
  order of appearance."
  (let ((names nil))
    (mapcar #'(lambda (x)
		(if (member x old)
		    x
		  (or (cdr (assoc x names))
		      (let ((name (intern (format nil "N~D" (+ 1 (length names))))))
			(push (cons x name) names)
			name))))
	    args)))

(defun ch19-distinct-literals (arity old)
  "The number of literals of a predicate of ARITY on the variables OLD and
  new ones, with at least one old variable, up to renaming of the new ones."
  (let ((symbols (append old (loop for i from 1 to arity
				   collect (intern (format nil "NEW~D" i)))))
	(patterns nil))
    (dolist (args (cartesian-product (make-list arity :initial-element symbols))
		  (length patterns))
      (when (intersection args old)
	(pushnew (ch19-canonical-args args old) patterns :test #'equal)))))

;;; The family tree: Parent facts from the Mother and Father facts, and the
;;; Ancestor relation as their transitive closure

(defun ch19-parent-facts ()
  (loop for fact in *family-facts*
	when (member (first fact) '(mother father))
	  collect (list 'parent (second fact) (third fact))))

(defun ch19-people ()
  (remove-duplicates (loop for fact in *family-facts* append (rest fact))))

(defun ch19-ancestor-pairs ()
  (let ((pairs (mapcar #'rest (ch19-parent-facts))))
    (loop for new = (remove-duplicates
		     (append pairs
			     (loop for (x y) in pairs
				   append (loop for (y2 z) in pairs
						when (eq y y2) collect (list x z))))
		     :test #'equal)
	  until (= (length new) (length pairs))
	  do (setf pairs new))
    pairs))

(defun ch19-covered-p (clauses bindings background)
  (some #'(lambda (clause) (clause-covers? clause bindings background)) clauses))

;;;; Helpers for the values of the community answers

(defun ch19-bell-count (n r)
  "The literals of arity R on N old variables and new ones, with at least
  one old variable, up to renaming: sum over k < r of C(r, k) n^(r-k) B_k,
  with B_k the Bell numbers."
  (loop for k from 0 below r
	sum (* (ch18-binomial r k) (expt n (- r k)) (nth k '(1 1 2 5)))))

;;; The family of exercise 19.8 in the community answer, and FOIL as in
;;; aima-python: the candidate literals in a fixed order (the predicates by
;;; name, the variables of the clause in order of appearance, then the new
;;; ones, the first new argument always the first new variable), the first
;;; literal of highest gain, and the positive examples covered by a clause
;;; told to the background as facts of the target.

(defparameter *ch19-parents*
  '((Elizabeth Anne) (Elizabeth Andrew) (Philip Anne) (Philip Andrew) (Anne Peter) (Anne Zara)
    (Mark Peter) (Mark Zara) (Andrew Beatrice) (Andrew Eugenie) (Sarah Beatrice) (Sarah Eugenie)))

(defun ch19-answer-examples ()
  "The people, the positive (ancestor) and the negative pairs, as bindings."
  (let* ((people (sort (remove-duplicates (apply #'append *ch19-parents*)) #'string< :key #'symbol-name))
	 (pairs (mapcar #'rest (ch19-closure (mapcar #'(lambda (p) (cons 'parent p)) *ch19-parents*)))))
    (values people
	    (loop for a in people
		  nconc (loop for b in people
			      when (member (list a b) pairs :test #'equal)
				collect (list (cons '?x a) (cons '?y b))))
	    (loop for a in people
		  nconc (loop for b in people
			      unless (member (list a b) pairs :test #'equal)
				collect (list (cons '?x a) (cons '?y b)))))))

(defun ch19-closure (parent-facts)
  "The (ancestor a b) facts of the transitive closure of PARENT-FACTS."
  (let ((pairs (mapcar #'rest parent-facts)))
    (loop for new = (remove-duplicates
		     (append pairs (loop for (x y) in pairs
					 append (loop for (y2 z) in pairs when (eq y y2) collect (list x z))))
		     :test #'equal)
	  until (= (length new) (length pairs))
	  do (setf pairs new))
    (mapcar #'(lambda (p) (cons 'ancestor p)) pairs)))

(defvar *ch19-new-variables* 0)

(defun ch19-answer-literals (clause background)
  (let ((old nil))
    (dolist (l clause)
      (dolist (x (rest l)) (when (and (foil-variable? x) (not (member x old))) (setf old (append old (list x))))))
    (let ((literals nil))
      (dolist (pa (sort (background-predicates background) #'string< :key #'(lambda (pa) (symbol-name (car pa)))))
	(let ((new (loop repeat (- (cdr pa) 1) collect (intern (format nil "?N~D" (incf *ch19-new-variables*))))))
	  (dolist (args (ch19-product (append old new) (cdr pa)))
	    (let ((used (remove-if-not #'(lambda (v) (member v new)) args)))
	      (when (and (< (length used) (cdr pa))
			 (equal (remove-duplicates used :from-end t)
				(subseq new 0 (length (remove-duplicates used))))
			 (not (member (cons (car pa) args) (rest clause) :test #'equal)))
		(push (cons (car pa) args) literals))))))
      (nreverse literals))))

(defun ch19-product (items n)
  "The lists of N ITEMS, in the order of itertools.product."
  (if (= n 0) (list nil)
    (loop for x in items nconc (mapcar #'(lambda (rest) (cons x rest)) (ch19-product items (- n 1))))))

(defun ch19-answer-gain (literal positive negative background)
  "The gain of aima-python: -1 when no example is extended, and the
  probability of the positives inside the logarithm plus 1e-12."
  (let* ((p0 (length positive)) (n0 (length negative))
	 (p1 (length (extend-examples positive literal background)))
	 (n1 (length (extend-examples negative literal background)))
	 (covered (count-if #'(lambda (e) (extend-example e literal background)) positive)))
    (if (or (zerop (+ p0 n0)) (zerop (+ p1 n1)))
	-1
      (* covered (- (log (+ (/ p1 (float (+ p1 n1) 1d0)) 1d-12) 2) (log (/ p0 (float (+ p0 n0) 1d0)) 2))))))

(defun ch19-answer-foil (positive negative target background)
  "The clauses FOIL learns, as in aima-python."
  (let ((clauses nil))
    (loop while positive
	  do (let ((clause (list target)) (pos positive) (neg negative))
	       (loop while neg
		     do (let* ((candidates (ch19-answer-literals clause background))
			       (best (first candidates))
			       (best-gain (ch19-answer-gain best pos neg background)))
			  (dolist (l (rest candidates))
			    (let ((g (ch19-answer-gain l pos neg background)))
			      (when (> g best-gain) (setf best l best-gain g))))
			  (setf clause (append clause (list best))
				pos (extend-examples pos best background)
				neg (extend-examples neg best background))))
	       (let ((covered (remove-if-not #'(lambda (e) (some #'(lambda (x) (subsetp e x :test #'equal)) pos))
					     positive)))
		 (when (null covered) (return))
		 (dolist (e covered) (push (foil-substitute target e) background))
		 (setf positive (set-difference positive covered :test #'equal))
		 (push clause clauses))))
    (reverse clauses)))

(defun ch19-rename-new (body)
  "BODY with the variables other than ?x and ?y renamed ?z, ?w, ?u in order."
  (let ((names nil))
    (mapcar #'(lambda (l)
		(cons (first l)
		      (mapcar #'(lambda (v)
				  (if (member v '(?x ?y)) v
				    (or (cdr (assoc v names))
					(cdar (push (cons v (nth (length names) '(?z ?w ?u))) names)))))
			      (rest l))))
	    body)))

(deftest exercises-ch19
  "Test the exercises of chapter 19"

  ;; 19-Knowledge-In-Learning/ex_1
  "ch19-ex01: resolution derives that Fernando speaks Portuguese"
  ((setq ch19-brazil
	 '("Nationality(x,n) ^ Nationality(y,n) ^ Language(x,l) => Language(y,l)"
	   "Nationality(Fernando,Brazil)" "Nationality(Jose,Brazil)"
	   "Language(Jose,Portuguese)")))
  ((->minimal-cnf (logic (first ch19-brazil)))
   (and (= (length *) 1) (= (length (first *)) 4)))
  ((fol-resolution ch19-brazil "Language(Fernando,Portuguese)") t)
  ((fol-resolution ch19-brazil "Language(Fernando,Spanish)" :max-clauses 500) nil)

  "As in the community answer: with S the Skolem constant of the negated"
  "conclusion, S speaks Portuguese, and the refutation takes four binary"
  "resolution steps"
  ((setq ch19-skolem
	 '("Nationality(x,n) ^ Nationality(y,n) ^ Language(x,l) => Language(y,l)"
	   "Nationality(Fernando,Brazil)" "Language(Fernando,Portuguese)"
	   "Nationality(S,Brazil)")))
  ((list (fol-resolution ch19-skolem "Language(S,Portuguese)")
	 (fol-resolution ch19-skolem "Language(S,Spanish)" :max-clauses 500))
   '(t nil))
  ((list (ch19-resolvent-p "~Language(S,Portuguese)"
			   "~Nationality(x,n) | ~Nationality(y,n) | ~Language(x,l) | Language(y,l)"
			   "~Nationality(x,n) | ~Nationality(S,n) | ~Language(x,Portuguese)")
	 (ch19-resolvent-p "~Nationality(x,n) | ~Nationality(S,n) | ~Language(x,Portuguese)"
			   "Nationality(S,Brazil)" "~Nationality(x,Brazil) | ~Language(x,Portuguese)")
	 (ch19-resolvent-p "~Nationality(x,Brazil) | ~Language(x,Portuguese)"
			   "Nationality(Fernando,Brazil)" "~Language(Fernando,Portuguese)")
	 (member nil (fol-resolvents (ch19-clause "~Language(Fernando,Portuguese)")
				     (ch19-clause "Language(Fernando,Portuguese)"))))
   (every #'identity *))

  ;; 19-Knowledge-In-Learning/ex_5
  "ch19-ex05: chosen clauses C1 and C2 have the resolvent C"
  ((ch19-resolvent-p "Q(A,B)" "~Q(A,B) | P(A,B)" "P(A,B)") *)
  ((ch19-resolvent-p "~P(x,y) | Q(x,y)" "~Q(u,v) | P(u,F(v))" "~P(x,y) | P(x,F(y))") *)

  "As in the community answer: no C2 gives P(A, B) with C1 = P(x, y) =>"
  "Q(x, y), and one example of each other kind"
  ((every #'(lambda (c2)
	      (notany #'(lambda (r) (string= (fol-canonical-key r)
					     (fol-canonical-key (ch19-clause "P(A,B)"))))
		      (fol-resolvents (ch19-clause "~P(x,y) | Q(x,y)") (ch19-clause c2))))
	  '("P(A,B)" "~Q(A,B)" "~Q(u,v) | P(u,v)" "Q(A,B) | P(A,B)" "P(u,v) | ~Q(u,v)"))
   t)
  ((every #'(lambda (case) (apply #'ch19-resolvent-p case))
	  '(("~Q(x,y) | P(x,y)" "Q(A,B)" "P(A,B)") ("~Q(z) | P(A,B)" "Q(w)" "P(A,B)")
	    ("P(A,B) | Q(z)" "~Q(w)" "P(A,B)") ("~Q(z) | P(A,B)" "Q(w) | P(A,B)" "P(A,B)")
	    ("~P(x,y) | Q(x,y)" "~Q(u,v) | P(u,F(v))" "~P(x,y) | P(x,F(y))")
	    ("~P(x,y) | Q(x,F(y))" "~Q(u,v) | P(u,v)" "~P(x,y) | P(x,F(y))")
	    ("~P(x,y) | ~Q(z) | P(x,F(y))" "Q(w)" "~P(x,y) | P(x,F(y))")))
   t)

  ;; 19-Knowledge-In-Learning/ex_7
  "ch19-ex07: FOIL tries every binary literal on five variables, up to renaming"
  ((length (new-literals '((target ?a ?b ?c ?d ?e)) '((p x y))))
   (= * (ch19-distinct-literals 2 '(?a ?b ?c ?d ?e))))

  "As in the community answer: the sum over k < r of C(r, k) n^(r-k) B_k,"
  "35 binary and 230 ternary literals on 5 variables"
  ((list (ch19-bell-count 5 2) (ch19-bell-count 5 3)
	 (ch19-distinct-literals 2 '(?a ?b ?c ?d ?e)) (ch19-distinct-literals 3 '(?a ?b ?c ?d ?e)))
   '(35 230 35 230))

  ;; 19-Knowledge-In-Learning/ex_8
  "ch19-ex08: FOIL learns Ancestor, covering every positive and no negative"
  ((setq ch19-background
	 (append (ch19-parent-facts)
		 (remove-if-not #'(lambda (f) (member (first f) '(male female)))
				*family-facts*))
	 ch19-positive (xy-bindings (ch19-ancestor-pairs))
	 ch19-negative (xy-bindings
			(loop for x in (ch19-people)
			      nconc (loop for y in (ch19-people)
					  unless (or (eq x y)
						     (member (list x y) (ch19-ancestor-pairs)
							     :test #'equal))
					    collect (list x y))))))
  ((length ch19-positive) 20)
  ((setq ch19-clauses (foil ch19-positive ch19-negative '(ancestor ?x ?y)
			    ch19-background))
   *)
  ((every #'(lambda (e) (ch19-covered-p ch19-clauses e ch19-background)) ch19-positive) t)
  ((some #'(lambda (e) (ch19-covered-p ch19-clauses e ch19-background)) ch19-negative) nil)
  "As in the community answer: 10 people, 20 positive pairs, and Parent(x,"
  "y) the body of the first clause"
  ((list (length (ch19-people)) (length ch19-positive) (first ch19-clauses))
   '(10 20 ((ancestor ?x ?y) (parent ?x ?y))))
  "The family of the community answer: 10 people, 20 positive and 80"
  "negative pairs; the gains of Parent(x, y), 27.86, and Parent(x, z); in"
  "the second clause the tie at 7.00 of four literals, and after Parent(x,"
  "z) the gains of Parent(z, y) and Parent(z, w); and the clauses FOIL learns"
  "when the covered examples become Ancestor facts"
  ((multiple-value-bind (people positive negative) (ch19-answer-examples)
     (let* ((parents (mapcar #'(lambda (p) (cons 'parent p)) *ch19-parents*))
	    (with-ancestors (append (remove-if-not #'(lambda (f) (member (rest f) *ch19-parents* :test #'equal))
						   (ch19-closure parents))
				    parents))
	    (grand (remove-if #'(lambda (e) (member (list (cdr (assoc '?x e)) (cdr (assoc '?y e)))
						    *ch19-parents* :test #'equal))
			      positive))
	    (extended (list (extend-examples grand '(parent ?x ?z) with-ancestors)
			    (extend-examples negative '(parent ?x ?z) with-ancestors))))
       (list (list (length people) (length positive) (length negative))
	     (foil-gain '(parent ?x ?y) positive negative parents)
	     (foil-gain '(parent ?x ?z) positive negative parents)
	     (mapcar #'(lambda (l) (foil-gain l grand negative with-ancestors))
		     '((parent ?x ?z) (parent ?z ?y) (ancestor ?x ?z) (ancestor ?z ?y)))
	     (foil-gain '(parent ?z ?y) (first extended) (second extended) with-ancestors)
	     (foil-gain '(parent ?z ?w) (first extended) (second extended) with-ancestors)
	     (mapcar #'(lambda (c) (ch19-rename-new (rest c)))
		     (subseq (ch19-answer-foil positive negative '(ancestor ?x ?y) parents) 0 2)))))
   (and (equal (first *) '(10 20 80))
	(approximately-equal (second *) (* 12 (- (log 0.2d0 2))) 1d-4)
	(approximately-equal (third *) 14.7393 1d-3)
	(every #'(lambda (g) (approximately-equal g 6.9963 1d-3)) (fourth *))
	(approximately-equal (fifth *) (* 8 (log 6d0 2)) 1d-4)
	(approximately-equal (sixth *) (* 16 (- (log 6d0 2) 1)) 1d-4)
	(equal (seventh *) '(((parent ?x ?y)) ((ancestor ?x ?z) (ancestor ?z ?w) (ancestor ?u ?y))))))
  )
