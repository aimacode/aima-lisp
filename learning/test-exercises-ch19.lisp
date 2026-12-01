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

  ;; 19-Knowledge-In-Learning/ex_5
  "ch19-ex05: chosen clauses C1 and C2 have the resolvent C"
  ((ch19-resolvent-p "Q(A,B)" "~Q(A,B) | P(A,B)" "P(A,B)") *)
  ((ch19-resolvent-p "~P(x,y) | Q(x,y)" "~Q(u,v) | P(u,F(v))" "~P(x,y) | P(x,F(y))") *)

  ;; 19-Knowledge-In-Learning/ex_7
  "ch19-ex07: FOIL tries every binary literal on five variables, up to renaming"
  ((length (new-literals '((target ?a ?b ?c ?d ?e)) '((p x y))))
   (= * (ch19-distinct-literals 2 '(?a ?b ?c ?d ?e))))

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
  )
