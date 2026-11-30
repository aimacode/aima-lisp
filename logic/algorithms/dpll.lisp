;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/algorithms/dpll.lisp

;;;; The DPLL Satisfiability Procedure and Branching Heuristics

;;; DPLL-SATISFIABLE takes a sentence and returns a model, an alist of
;;; (atom . t-or-nil) pairs, or NIL when the sentence is unsatisfiable.  When
;;; the sentence is satisfiable with no atoms at all, it returns T.  The model
;;; may leave out atoms whose value does not matter.  Clauses and literals are
;;; as in pl-inference.lisp.

(defun dpll-satisfiable (sentence &key (branching-heuristic
					#'no-branching-heuristic))
  "Return a model of the sentence, or NIL if it is unsatisfiable. [Fig. 7.17]
  BRANCHING-HEURISTIC chooses the symbol to branch on and its first value."
  (let ((clauses (pl-sentence->clauses sentence)))
    (dpll-clauses-satisfiable clauses :branching-heuristic branching-heuristic)))

(defun dpll-clauses-satisfiable (clauses &key (branching-heuristic
					       #'no-branching-heuristic))
  "DPLL-SATISFIABLE on a list of clauses."
  (let ((model (dpll clauses (pl-clauses-atoms clauses) nil
		     branching-heuristic)))
    (cond ((eq model :failure) nil)
	  ((null model) t)
	  (t (reverse model)))))

(defun dpll (clauses symbols model branching-heuristic)
  "The recursive part of DPLL. [Fig. 7.17]  Return a model or :FAILURE."
  ;; Unlike the figure, CLAUSES holds only the clauses whose value is still
  ;; unknown, without the literals that are false in MODEL; so a clause is
  ;; true when it has gone, and false when it is empty.
  (cond ((null clauses) model)
	((member nil clauses) :failure)
	(t (multiple-value-bind (p value) (find-pure-symbol symbols clauses)
	     (when (null p)
	       (multiple-value-setq (p value) (find-unit-clause clauses)))
	     (if p
		 (dpll-extend clauses symbols model branching-heuristic p value)
	       (multiple-value-bind (p value)
		   (funcall branching-heuristic symbols clauses)
		 (let ((result (dpll-extend clauses symbols model
					    branching-heuristic p value)))
		   (if (eq result :failure)
		       (dpll-extend clauses symbols model branching-heuristic
				    p (not value))
		     result))))))))

(defun dpll-extend (clauses symbols model branching-heuristic p value)
  "Assign VALUE to P and go on with DPLL."
  (dpll (dpll-assign clauses p value)
	(remove p symbols :test #'equal)
	(acons p value model)
	branching-heuristic))

(defun dpll-assign (clauses p value)
  "Simplify the clauses after P gets VALUE: drop the clauses that become
  true and the literals that become false."
  (let ((true-literal (if value p (list 'not p)))
	(false-literal (if value (list 'not p) p))
	(result nil))
    (dolist (clause clauses (nreverse result))
      (unless (member true-literal clause :test #'equal)
	(push (if (member false-literal clause :test #'equal)
		  (remove false-literal clause :test #'equal)
		clause)
	      result)))))

(defun find-pure-symbol (symbols clauses)
  "Return a symbol that appears with only one sign in the clauses, and the
  value that makes its literals true; or NIL."
  (let ((signs (make-hash-table :test #'equal)))
    ;; Bit 1 records a positive occurrence, bit 2 a negative one
    (dolist (clause clauses)
      (dolist (literal clause)
	(let ((atom (pl-literal-atom literal)))
	  (setf (gethash atom signs)
		(logior (gethash atom signs 0)
			(if (pl-negative-literal-p literal) 2 1))))))
    (dolist (s symbols (values nil nil))
      (case (gethash s signs 0)
	(1 (return (values s t)))
	(2 (return (values s nil)))))))

(defun find-unit-clause (clauses)
  "Return the symbol of a clause with a single literal, and the value that
  makes it true; or NIL.  (The clauses are already simplified by the model.)"
  (let ((unit (find-if #'length=1 clauses)))
    (if unit
	(let ((literal (first unit)))
	  (values (pl-literal-atom literal)
		  (not (pl-negative-literal-p literal))))
      (values nil nil))))

;;;; Branching Heuristics

;;; Each heuristic takes the unassigned symbols and the clauses still to be
;;; satisfied, and returns two values: the symbol to branch on and the value
;;; to try first.  They follow aima-python's logic.py.

(defun no-branching-heuristic (symbols clauses)
  "Branch on the first symbol, trying T first."
  (declare (ignore clauses))
  (values (first symbols) t))

(defun dpll-literal-counts (clauses &key (weight #'(lambda (clause)
						      (declare (ignore clause))
						      1)))
  "A table from each literal to the sum of WEIGHT over the clauses with it."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (clause clauses counts)
      (let ((w (funcall weight clause)))
	(dolist (literal clause)
	  (incf (gethash literal counts 0) w))))))

(defun dpll-min-clauses (clauses)
  "The clauses of minimum size, where unit clauses count as size 2."
  (let ((min-len (if clauses (reduce #'min clauses :key #'length) 2)))
    (when (<= min-len 1) (setf min-len 2))
    (remove-if-not #'(lambda (c) (= (length c) min-len)) clauses)))

(defun dpll-best-symbol (symbols fn)
  "The first symbol with the largest value of FN."
  (let ((best (first symbols)) (best-score (funcall fn (first symbols))))
    (dolist (s (rest symbols) best)
      (let ((score (funcall fn s)))
	(when (> score best-score)
	  (setf best s best-score score))))))

(defun dpll-positive-count (counts s) (gethash s counts 0))
(defun dpll-negative-count (counts s) (gethash (list 'not s) counts 0))

(defun dpll-sign-choice (counts p)
  "Return P and the value whose literal occurs more often (T on ties)."
  (values p (>= (dpll-positive-count counts p) (dpll-negative-count counts p))))

(defun moms (symbols clauses)
  "MOMS: the symbol with the Maximum Occurrences in clauses of Minimum Size."
  (let ((counts (dpll-literal-counts (dpll-min-clauses clauses))))
    (values (dpll-best-symbol symbols
			      #'(lambda (s) (+ (dpll-positive-count counts s)
					       (dpll-negative-count counts s))))
	    t)))

(defun momsf (symbols clauses &optional (k 0))
  "MOMS variant maximizing (f(x) + f(~x)) * 2^k + f(x) * f(~x), where f
  counts the occurrences in clauses of minimum size."
  (let ((counts (dpll-literal-counts (dpll-min-clauses clauses))))
    (dpll-sign-choice
     counts
     (dpll-best-symbol symbols
		       #'(lambda (s)
			   (let ((f+ (dpll-positive-count counts s))
				 (f- (dpll-negative-count counts s)))
			     (+ (* (+ f+ f-) (expt 2 k)) (* f+ f-))))))))

(defun posit (symbols clauses)
  "Freeman's POSIT version of MOMS: maximize f(x) + f(~x) in the clauses of
  minimum size."
  (let ((counts (dpll-literal-counts (dpll-min-clauses clauses))))
    (dpll-sign-choice
     counts
     (dpll-best-symbol symbols
		       #'(lambda (s) (+ (dpll-positive-count counts s)
					(dpll-negative-count counts s)))))))

(defun zm (symbols clauses)
  "Zabih and McAllester's MOMS: count only the negative occurrences in the
  clauses of minimum size."
  (let ((counts (dpll-literal-counts (dpll-min-clauses clauses))))
    (values (dpll-best-symbol symbols
			      #'(lambda (s) (dpll-negative-count counts s)))
	    t)))

(defun dlis (symbols clauses)
  "DLIS (Dynamic Largest Individual Sum): the literal that satisfies the
  most clauses."
  (let ((counts (dpll-literal-counts clauses)))
    (dpll-sign-choice
     counts
     (dpll-best-symbol symbols
		       #'(lambda (s) (dpll-positive-count counts s))))))

(defun dlcs (symbols clauses)
  "DLCS (Dynamic Largest Combined Sum): maximize the occurrences of x plus
  those of ~x."
  (let ((counts (dpll-literal-counts clauses)))
    (dpll-sign-choice
     counts
     (dpll-best-symbol symbols
		       #'(lambda (s) (+ (dpll-positive-count counts s)
					(dpll-negative-count counts s)))))))

(defun dpll-jw-weight (clause) (expt 2 (- (length clause))))

(defun jw (symbols clauses)
  "Jeroslow-Wang: maximize the sum of 2^-|c| over the clauses c with the
  symbol (of either sign)."
  (let ((counts (dpll-literal-counts clauses :weight #'dpll-jw-weight)))
    (values (dpll-best-symbol symbols
			      #'(lambda (s) (+ (dpll-positive-count counts s)
					       (dpll-negative-count counts s))))
	    t)))

(defun jw2 (symbols clauses)
  "Two-sided Jeroslow-Wang: maximize J(x) + J(~x), and choose the sign with
  the larger J."
  (let ((counts (dpll-literal-counts clauses :weight #'dpll-jw-weight)))
    (dpll-sign-choice
     counts
     (dpll-best-symbol symbols
		       #'(lambda (s) (+ (dpll-positive-count counts s)
					(dpll-negative-count counts s)))))))
