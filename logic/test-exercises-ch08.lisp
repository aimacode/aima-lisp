;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/test-exercises-ch08.lisp

;;;; Tests of the exercises of chapter 8

(defparameter *ch08-family*
  '((Elizabeth George Mum) (Margaret George Mum) (Diana Spencer Kydd)
    (Charles Elizabeth Philip) (Anne Elizabeth Philip)
    (Andrew Elizabeth Philip) (Edward Elizabeth Philip)
    (William Diana Charles) (Harry Diana Charles)
    (Peter Anne Mark) (Zara Anne Mark)
    (Beatrice Andrew Sarah) (Eugenie Andrew Sarah)
    (Louise Edward Sophie) (James Edward Sophie))
  "The family tree: each child with its two parents.")

(defparameter *ch08-kinship-rules*
  '((=> (and (Child $c $p) (Child $p $g)) (Grandchild $c $g))
    (=> (and (Child $c $p) (Grandchild $p $g)) (GreatGrandchild $c $g))
    (=> (Child $c $p) (Ancestor $p $c))
    (=> (and (Child $c $p) (Ancestor $a $p)) (Ancestor $a $c)))
  "Definite clauses for the kinship relations.")

(defun ch08-family-kb (kb)
  "Tell KB the Child facts of the family tree and the kinship rules."
  (dolist (entry *ch08-family*)
    (tell kb (list 'Child (first entry) (second entry)))
    (tell kb (list 'Child (first entry) (third entry))))
  (dolist (rule *ch08-kinship-rules*) (tell kb rule))
  kb)

(defun ch08-same-answers-p (query pattern)
  "Do backward chaining (on a HORN-KB) and forward chaining (on a
  FOL-DEFINITE-KB) find the same nonempty set of answers?"
  (let ((bc (remove-duplicates
	     (ask-patterns (ch08-family-kb (make-horn-kb)) query pattern)
	     :test #'equal))
	(fc (remove-duplicates
	     (ask-patterns (ch08-family-kb (make-fol-definite-kb)) query pattern)
	     :test #'equal)))
    (and bc (null (set-exclusive-or bc fc :test #'equal)))))

(defun ch08-gate-kb ()
  "Gates as tables of facts, a full adder and a four-bit ripple-carry
  adder as definite clauses over them."
  (let ((kb (make-horn-kb)))
    (dolist (a '(0 1))
      (dolist (b '(0 1))
	(tell kb (list 'AndGate a b (logand a b)))
	(tell kb (list 'OrGate a b (logior a b)))
	(tell kb (list 'XorGate a b (logxor a b)))))
    (tell kb '(=> (and (XorGate $a $b $x1) (XorGate $x1 $c $s)
		       (AndGate $a $b $y1) (AndGate $x1 $c $y2)
		       (OrGate $y1 $y2 $co))
		  (FullAdder $a $b $c $s $co)))
    (tell kb '(=> (and (FullAdder $a0 $b0 $c0 $s0 $c1)
		       (FullAdder $a1 $b1 $c1 $s1 $c2)
		       (FullAdder $a2 $b2 $c2 $s2 $c3)
		       (FullAdder $a3 $b3 $c3 $s3 $s4))
		  (Add4 $a3 $a2 $a1 $a0 $b3 $b2 $b1 $b0 $c0
			$s4 $s3 $s2 $s1 $s0)))
    kb))

(defun ch08-adder-kb ()
  "The gate KB with a half adder and the four-bit adder of the circuit:
  a half adder on the lowest bits and three full adders, with no carry in."
  (let ((kb (ch08-gate-kb)))
    (tell kb '(=> (and (XorGate $a $b $s) (AndGate $a $b $c))
		  (HalfAdder $a $b $s $c)))
    (tell kb '(=> (and (HalfAdder $a0 $b0 $s0 $c1)
		       (FullAdder $a1 $b1 $c1 $s1 $c2)
		       (FullAdder $a2 $b2 $c2 $s2 $c3)
		       (FullAdder $a3 $b3 $c3 $s3 $c4))
		  (Adder4 $a3 $a2 $a1 $a0 $b3 $b2 $b1 $b0 $c4 $s3 $s2 $s1 $s0)))
    kb))

(defun ch08-bits (n)
  "The four bits of N, most significant first."
  (loop for i from 3 downto 0 collect (ldb (byte 1 i) n)))

(defun ch08-value (bits)
  (reduce #'(lambda (acc b) (+ (* 2 acc) b)) bits :initial-value 0))

;;;; Helpers for the values of the community answers

(defun ch08-tuples (values n)
  "All the lists of N elements of VALUES."
  (if (= n 0)
      (list nil)
    (loop for v in values
	  append (mapcar #'(lambda (rest) (cons v rest))
			 (ch08-tuples values (- n 1))))))

(defun ch08-enumerate-models (d c p f)
  "The models with D objects, C constants, (P k) predicates and (F k)
  functions of arity k (alists), counted by enumerating them: each
  constant is an object, each predicate a table of D^k truth values, each
  function a table of D^k objects or nil (a partial function)."
  (let* ((objects (iota d))
	 (components
	  (append (loop repeat c collect objects)
		  (loop for (k . n) in p
			append (loop repeat n
				     collect (ch08-tuples '(t nil) (expt d k))))
		  (loop for (k . n) in f
			append (loop repeat n
				     collect (ch08-tuples (cons nil objects)
							  (expt d k)))))))
    (labels ((count-all (rest)
	       (if (null rest)
		   1
		 (loop for choice in (first rest)
		       sum (progn choice (count-all (rest rest)))))))
      (count-all components))))

(defun ch08-models-formula (d c p f)
  "D^c times the product over k of 2^(p_k D^k) (D + 1)^(f_k D^k)."
  (* (expt d c)
     (loop for (k . n) in p
	   for fk = (or (cdr (assoc k f)) 0)
	   for prod = (* (expt 2 (* n (expt d k))) (expt (+ d 1) (* fk (expt d k))))
	   for acc = prod then (* acc prod)
	   finally (return acc))))

;;; Exercise 18: the counter-model of the community answer, on a finite
;;; slice: the naturals (n k) and the extra numbers (a k).

(defun ch08-s (x) (list (first x) (+ (second x) 1)))

(defun ch08-plus (x y)
  (if (eq (first x) 'a)
      x
    (progn (dotimes (i (second x)) (setf y (ch08-s y)))
	   y)))

(deftest exercises-ch08
  "Test the exercises of chapter 8"

  ;; 8-First-Order-Logic/ex_17
  "ch08-ex17: backward and forward chaining agree on the family tree"
  ((ch08-same-answers-p '(Grandchild $x Elizabeth) '$x) *)
  ((ch08-same-answers-p '(GreatGrandchild Zara $x) '$x) *)
  ((ch08-same-answers-p '(Ancestor $x Eugenie) '$x) *)
  "As in the community answer: the answers, with Edward, Sophie, Louise and"
  "James in the tree, so that Elizabeth has 8 grandchildren"
  ((mapcar #'(lambda (query)
	       (remove-duplicates (ask-patterns (ch08-family-kb (make-horn-kb))
						query '$x)))
	   '((Grandchild $x Elizabeth) (GreatGrandchild Zara $x)
	     (Ancestor $x Eugenie)))
   (every #'(lambda (found expected)
	      (null (set-exclusive-or found expected)))
	  *
	  '((William Harry Peter Zara Beatrice Eugenie Louise James)
	    (George Mum)
	    (Andrew Sarah Elizabeth Philip George Mum))))

  ;; 8-First-Order-Logic/ex_33
  "ch08-ex33: the four-bit adder circuit adds every pair of 4-bit numbers"
  ((setf ch08-adder (ch08-adder-kb)))
  ((loop for a from 0 to 15
	 always (loop for b from 0 to 15
		      always (let ((out (ask-pattern
					 ch08-adder
					 (append (list 'Adder4)
						 (ch08-bits a) (ch08-bits b)
						 (list '$c4 '$s3 '$s2 '$s1 '$s0))
					 '($c4 $s3 $s2 $s1 $s0))))
			       (and out (= (ch08-value out) (+ a b))))))
   t)
  "As in the community answer: 11 + 6 = 17"
  ((ask-pattern ch08-adder
		(append (list 'Adder4) (ch08-bits 11) (ch08-bits 6)
			(list '$c4 '$s3 '$s2 '$s1 '$s0))
		'($c4 $s3 $s2 $s1 $s0))
   '(1 0 0 0 1))

  ;; 8-First-Order-Logic/ex_34
  "ch08-ex34: the gate-level adders add, for every input"
  ((setf ch08-kb (ch08-gate-kb)))
  ((loop for a in '(0 1)
	 always (loop for b in '(0 1)
		      always (loop for c in '(0 1)
				   always (let ((out (ask-pattern
						      ch08-kb
						      (list 'FullAdder a b c '$s '$co)
						      '($s $co))))
					    (= (+ (first out) (* 2 (second out)))
					       (+ a b c))))))
   t)
  ((loop for a from 0 to 15
	 always (loop for b from 0 to 15
		      always (loop for c in '(0 1)
				   always (let ((out (ask-pattern
						      ch08-kb
						      (append (list 'Add4)
							      (ch08-bits a) (ch08-bits b)
							      (list c '$s4 '$s3 '$s2
								    '$s1 '$s0))
						      '($s4 $s3 $s2 $s1 $s0))))
					    (= (ch08-value out) (+ a b c))))))
   t)

  ;; 8-First-Order-Logic/ex_6
  "ch08-ex6: the models counted by enumeration equal the formula, as in"
  "the community answer"
  ((every #'(lambda (args)
	      (= (apply #'ch08-enumerate-models args)
		 (apply #'ch08-models-formula args)))
	  '((2 1 ((1 . 1)) ((1 . 1))) (2 2 ((1 . 1) (2 . 1)) ((1 . 0) (2 . 0)))
	    (3 1 ((1 . 1)) ((1 . 1))) (2 0 ((1 . 0) (2 . 1)) ((1 . 1) (2 . 0)))))
   *)

  ;; 8-First-Order-Logic/ex_18
  "ch08-ex18: the counter-model of the community answer satisfies the"
  "axioms, and in it a0 + 1 = a0 while 1 + a0 = a1"
  ((setq ch08-domain (loop for kind in '(n a)
			   append (loop for k below 12 collect (list kind k)))))
  ((list (notany #'(lambda (x) (equal (ch08-s x) '(n 0))) ch08-domain)
	 (every #'(lambda (m) (equal (ch08-plus '(n 0) m) m)) ch08-domain)
	 (every #'(lambda (m)
		    (every #'(lambda (n)
			       (equal (ch08-plus (ch08-s m) n)
				      (ch08-s (ch08-plus m n))))
			   ch08-domain))
		ch08-domain))
   '(t t t))
  ((list (ch08-plus '(a 0) '(n 1)) (ch08-plus '(n 1) '(a 0))) '((a 0) (a 1)))

  ;; 8-First-Order-Logic/ex_13
  "ch08-ex13: as in the community answer, the one-directional sentence (b)"
  "gives understanding both ways, and with mutual understanding leading to"
  "friendship and transitivity, friendship propagates"
  ((setq ch08-friends (make-fol-definite-kb)))
  ((progn (dolist (s '((=> (and (SpeaksLanguage $x $l) (SpeaksLanguage $y $l))
			     (Understands $x $y))
		       (=> (and (Understands $x $y) (Understands $y $x))
			   (Friend $x $y))
		       (=> (and (Friend $x $y) (Friend $y $z)) (Friend $x $z))
		       (SpeaksLanguage Ann Italian) (SpeaksLanguage Bob Italian)
		       (SpeaksLanguage Bob Greek) (SpeaksLanguage Cid Greek)))
	    (tell ch08-friends s))
	  (mapcar #'(lambda (q) (not (null (ask ch08-friends q))))
		  '((Understands Bob Ann) (Understands Ann Bob) (Friend Ann Cid)
		    (Understands Ann Cid))))
   '(t t t nil))
  )

