;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/test-exercises-ch4e7.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 7

;;; Sentences are in prefix form; a model is an alist (symbol . t-or-nil).

(defun ch4e7-equivalent? (a b)
  (eq (validity `(<=> ,a ,b)) 'valid))

(defun ch4e7-entails? (a b)
  (eq (validity `(=> ,a ,b)) 'valid))

(defun ch4e7-sat? (s)
  (not (null (dpll-satisfiable s))))

(defun ch4e7-true? (s model)
  "The truth of S in MODEL, by EVAL-TRUTH."
  (eval-truth s (mapcar #'(lambda (pair) (cons (car pair) (if (cdr pair) 'true 'false)))
			model)))

(defun ch4e7-models (symbols)
  "Every model of SYMBOLS, the first symbol varying slowest, false first."
  (if (null symbols)
      (list nil)
    (loop for value in '(nil t)
	  append (mapcar #'(lambda (m) (acons (first symbols) value m))
			 (ch4e7-models (rest symbols))))))

(defparameter *ch4e7-steps*
  '(((1 a) (<=> (<=> P Q) (and (=> P Q) (=> Q P))))
    ((1 b) (<=> (<=> P Q) (or (=> P Q) (=> Q P))))
    ((1 c) (<=> (<=> P Q) (and P Q)))
    ((2 a) (<=> (=> P Q) (or P (not Q))))
    ((2 b) (<=> (=> P Q) (or (not P) Q)))
    ((2 c) (<=> (=> P Q) (and (not P) Q)))
    ((3 a) (<=> (not (or P Q)) (and (not P) (not Q))))
    ((3 b) (<=> (not (or P Q)) (or (not P) (not Q))))
    ((3 c) (<=> (not (and P Q)) (or (not P) (not Q))))
    ((4 a) (<=> (or P (and Q R)) (or P Q R)))
    ((4 b) (<=> (or P (and Q R)) (and (or P Q) (or P R))))
    ((4 c) (<=> (or P (and Q R)) (or (and P Q) (and P R))))))

(defparameter *ch4e7-stages*
  '((<=> A (or C D))
    (and (=> A (or C D)) (=> (or C D) A))
    (and (or A (not (or C D))) (or (or C D) (not A)))
    (and (or A (and (not C) (not D))) (or (or C D) (not A)))
    (and (or A (not C) (not D)) (or C D (not A))))
  "The stages of Convert-to-CNF-ish on A <=> (C | D).")

(defparameter *ch4e7-h0* '(<=> Y (or X1 X2)))

(defparameter *ch4e7-examples*
  '((=> (and X1 X2) Y) (=> (and X1 (not X2)) Y) (=> (and (not X1) (not X2)) (not Y))))

(deftest exercises-ch4e7
  "Test the exercises new in the 4th edition, chapter 7"

  ;; 4e7-Logical-Agents/ex_2
  ;; 4e/7/PENG
  "ch4e7-ex02: each English sentence matches exactly one sentence of logic,"
  "with A = alive, B = at (0, 1), C = at (0, 0), D = Wumpus at (0, 1), as"
  "in the authors' answer"
  ((let* ((logic '((and (or C B) (or (not C) (not B)))
		   (and C (not D))
		   (or (not A) (not (and B D)))
		   D))
	  (english '(D (=> (and B D) (not A)) (and C (not D))
		     (and (or C B) (not (and C B)))))
	  (matches (mapcar #'(lambda (e)
			       (remove-if-not #'(lambda (f) (ch4e7-equivalent? e f)) logic))
			   english)))
     (and (every #'(lambda (m) (= (length m) 1)) matches)
	  (null (set-exclusive-or (mapcar #'first matches) logic :test #'equal))))
   t)

  ;; 4e7-Logical-Agents/ex_3
  ;; 4e/7/CNFZ
  "ch4e7-ex03: the valid steps, as in the authors' answer; (b) each stage"
  "of Convert-to-CNF-ish is equivalent to the previous one but the last;"
  "(c) the worlds where input and output differ, as in the authors' answer;"
  "the library's ->CNF, unlike the -ish procedure, is equivalent to the input"
  ((loop for (key s) in *ch4e7-steps*
	 when (eq (validity s) 'valid) collect key)
   '((1 a) (2 b) (3 a) (3 c) (4 b)))
  ((mapcar #'ch4e7-equivalent? *ch4e7-stages* (rest *ch4e7-stages*))
   '(t t t nil))
  ((loop for model in (ch4e7-models '(A C D))
	 unless (eq (ch4e7-true? (first *ch4e7-stages*) model)
		    (ch4e7-true? (car (last *ch4e7-stages*)) model))
	   collect (mapcar #'cdr model))
   '((nil nil t) (nil t nil)))
  ((ch4e7-equivalent? (first *ch4e7-stages*) (->cnf (first *ch4e7-stages*))) t)

  ;; 4e7-Logical-Agents/ex_4
  ;; 4e/7/UNCL
  "ch4e7-ex04: the eight clauses on A, B, C are unsatisfiable and entail"
  "anything, and without any one of them the set is satisfiable"
  ((setq ch4e7-clauses
	 (loop for a in '(A (not A))
	       append (loop for b in '(B (not B))
			    append (loop for c in '(C (not C))
					 collect `(or ,a ,b ,c))))))
  ((list (dpll-satisfiable `(and ,@ch4e7-clauses))
	 (ch4e7-entails? `(and ,@ch4e7-clauses) '(and A (not A)))
	 (every #'(lambda (c) (ch4e7-sat? `(and ,@(remove c ch4e7-clauses :test #'equal))))
		ch4e7-clauses))
   '(nil t t))

  ;; 4e7-Logical-Agents/ex_5
  ;; 4e/7/DCSP
  "ch4e7-ex05: the pure symbols are B (false) and C (true), as in the"
  "authors' answer, and FIND-PURE-SYMBOL returns one of them with its value"
  ((let* ((clauses (pl-sentence->clauses
		    '(and (or C D) (or C (not A)) (or (not D) A) (or (not B) A))))
	  (pure (loop for s in '(A B C D)
		      for pos = (some #'(lambda (c) (member s c :test #'equal)) clauses)
		      for neg = (some #'(lambda (c) (member (list 'not s) c :test #'equal))
				      clauses)
		      unless (eq (not pos) (not neg))
			collect (cons s (not (null pos))))))
     (multiple-value-bind (s value) (find-pure-symbol '(A B C D) clauses)
       (list pure (eq (cdr (assoc s pure)) value))))
   '(((B) (C . t)) t))

  ;; 4e7-Logical-Agents/ex_6
  ;; 4e/7/LOGS
  "ch4e7-ex06: (i) every labeled example is false in exactly one model;"
  "(j) the truth table of the authors' answer, and H0 entails the examples"
  ((let ((models (ch4e7-models '(X1 X2 Y))))
     (list (every #'(lambda (e)
		      (= 1 (count-if-not #'(lambda (m) (ch4e7-true? e m)) models)))
		  *ch4e7-examples*)
	   (mapcar #'(lambda (m)
		       (mapcar #'(lambda (s) (ch4e7-true? s m))
			       (append *ch4e7-examples* (list *ch4e7-h0*))))
		   models)
	   (ch4e7-entails? *ch4e7-h0* `(and ,@*ch4e7-examples*))))
   '(t ((t t t t) (t t nil nil) (t t t nil) (t t t t)
	(t nil t nil) (t t t t) (nil t t nil) (t t t t))
     t))
  "(k) only (iii) implements G, as in the authors' answer: it is true"
  "exactly when H entails the examples, here for H0 and for a hypothesis"
  "that misses E2"
  ((let ((examples `(and ,@*ch4e7-examples*))
	 (right '(0 1 2 3)))
     (dolist (h (list *ch4e7-h0* '(<=> Y X2) '(<=> Y (not X1))) right)
       (let ((g (ch4e7-entails? h examples))
	     (options (list (ch4e7-sat? `(and ,h ,examples))
			    (ch4e7-sat? `(and ,h (not ,examples)))
			    (not (ch4e7-sat? `(and ,h (not ,examples))))
			    (not (ch4e7-sat? `(and ,h ,examples))))))
	 (setf right (remove-if-not #'(lambda (i) (eq (nth i options) g)) right)))))
   '(2))
  "(l) the authors' answer says only (iv); (i) gives the label as well,"
  "since H and the inputs of U fix Y: checked on U4 (label true under H0)"
  "and on a negative example"
  ((loop for (u label) in '(((and (not X1) X2) t) ((and (not X1) (not X2)) nil))
	 always (let ((uy `(=> ,u Y))
		      (h0 *ch4e7-h0*))
		  (and (ch4e7-entails? `(and ,h0 ,u) (if label 'Y '(not Y)))
		       (equal (list (ch4e7-sat? `(and ,h0 ,u Y))
				    (not (ch4e7-sat? `(or ,h0 ,uy)))
				    (not (ch4e7-sat? `(and ,h0 ,uy)))
				    (not (ch4e7-sat? `(and ,h0 (not ,uy)))))
			      (list label nil nil label)))))
   t)
  )
