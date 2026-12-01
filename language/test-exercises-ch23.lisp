;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/test-exercises-ch23.lisp

;;;; Tests of the exercises of chapter 23

;;; Grammars for the chart parser, built without changing *GRAMMAR*

(defun ch23-grammar (lexicon rules &optional (start 'S))
  (let ((*grammar* *grammar*))
    (grammar :lexicon lexicon :rules rules :start-symbol start)))

(defun ch23-tree-yield (tree)
  "The words at the leaves of a parse tree (category word ...)."
  (if (atom tree)
      (list tree)
    (mapcan #'ch23-tree-yield (copy-list (rest tree)))))

;;; Counting the parse trees of a sentence directly from the rules: the
;;; number of trees of category X over the words i..k-1 is a sum over the
;;; rules for X of the products of the counts of the parts, for every way of
;;; splitting the words among them.  (The grammars here have no empty rules
;;; and no cycles of unit rules.)

(defun ch23-count-parses (words lexicon rules &optional (start 'S))
  (let ((memo (make-hash-table :test #'equal))
	(n (length words)))
    (labels ((lexical (x word)
	       (count-if #'(lambda (entry) (and (eq (first entry) x)
						(member word (nthcdr 2 entry))))
			 lexicon))
	     (trees (x i k)
	       (let ((key (list x i k)))
		 (multiple-value-bind (value found) (gethash key memo)
		   (if found
		       value
		     (setf (gethash key memo)
			   (+ (if (= k (+ i 1)) (lexical x (nth i words)) 0)
			      (loop for rule in rules
				    when (eq (first rule) x)
				      sum (sequences (nthcdr 2 rule) i k))))))))
	     (sequences (parts i k)
	       (cond ((null parts) (if (= i k) 1 0))
		     (t (loop for j from (+ i 1) to (- k (length (rest parts)))
			      sum (let ((first (trees (first parts) i j)))
				    (if (zerop first)
					0
				      (* first (sequences (rest parts) j k)))))))))
      (trees start 0 n))))

(defun ch23-all-strings (alphabet n)
  "All the lists of N symbols of ALPHABET."
  (if (= n 0)
      (list nil)
    (loop for rest in (ch23-all-strings alphabet (- n 1))
	  nconc (mapcar #'(lambda (a) (cons a rest)) alphabet))))

(defun ch23-accepts-p (words grammar)
  (not (null (chart-parses words grammar))))

;;; The grammars of the exercises

(defparameter *ch23-walk-lexicon*
  '((Pronoun -> someone) (Verb -> walked) (Adv -> slowly) (Prep -> to)
    (Article -> the) (Noun -> supermarket)))

(defparameter *ch23-walk-grammars*
  '(((S -> NP VP) (NP -> Pronoun) (NP -> Article Noun) (VP -> VP PP)
     (VP -> VP Adv Adv) (VP -> Verb) (PP -> Prep NP) (NP -> Noun))
    ((S -> NP VP) (NP -> Pronoun) (NP -> Noun) (NP -> Article NP)
     (VP -> Verb Vmod) (Vmod -> Adv Vmod) (Vmod -> Adv) (Adv -> PP)
     (PP -> Prep NP))
    ((S -> NP VP) (NP -> Pronoun) (NP -> Article NP) (VP -> Verb Adv)
     (Adv -> Adv Adv) (Adv -> PP) (PP -> Prep NP) (NP -> Noun))))

(defparameter *ch23-sally-lexicon*
  '((Noun -> Sally pools streams swims) (Prep -> in)
    (Verb -> pools streams swims) (and -> and)))

(defparameter *ch23-sally-rules*
  '((S -> NP VP) (NP -> Noun) (NP -> NP and NP) (NP -> NP PP) (VP -> Verb)
    (VP -> VP and VP) (VP -> VP PP) (PP -> Prep NP)))

(defun ch23-check-grammar (sentence lexicon rules)
  "The chart parses of SENTENCE: their number equals the count from the
  rules, and each of them yields the sentence."
  (let ((parses (chart-parses sentence (ch23-grammar lexicon rules))))
    (and (= (length parses) (ch23-count-parses sentence lexicon rules))
	 (every #'(lambda (tree) (equal (ch23-tree-yield tree) sentence)) parses))))

(deftest exercises-ch23
  "Test the exercises of chapter 23"

  ;; 23-Natural-Language-For-Communication/ex_6
  "ch23-ex06: grammars for a^n b^n and for even palindromes, on every string"
  "of up to 6 letters"
  ((setq ch23-ab (ch23-grammar '((A -> a) (B -> b)) '((S -> A S B) (S -> A B)))
	 ch23-palindromes (ch23-grammar '((A -> a) (B -> b))
					'((S -> A S A) (S -> B S B) (S -> A A) (S -> B B)))))
  ((loop for n from 1 to 6
	 always (loop for s in (ch23-all-strings '(a b) n)
		      always (eq (ch23-accepts-p s ch23-ab)
				 (and (evenp n)
				      (every #'(lambda (x) (eq x 'a)) (subseq s 0 (/ n 2)))
				      (every #'(lambda (x) (eq x 'b)) (subseq s (/ n 2)))))))
   t)
  ((loop for n from 1 to 6
	 always (loop for s in (ch23-all-strings '(a b) n)
		      always (eq (ch23-accepts-p s ch23-palindromes)
				 (and (evenp n) (equal s (reverse s))))))
   t)

  ;; 23-Natural-Language-For-Communication/ex_7
  "ch23-ex07: each grammar parses the sentence as often as the rules allow"
  ((setq ch23-walk '(someone walked slowly to the supermarket)))
  ((loop for rules in *ch23-walk-grammars*
	 always (ch23-check-grammar ch23-walk *ch23-walk-lexicon* rules))
   t)
  ((mapcar #'(lambda (rules) (ch23-count-parses ch23-walk *ch23-walk-lexicon* rules))
	   *ch23-walk-grammars*)
   (some #'plusp *))

  ;; 23-Natural-Language-For-Communication/ex_11
  "ch23-ex11: the parses of 'Sally swims in streams and pools'"
  ((setq ch23-sally '(Sally swims in streams and pools)))
  ((ch23-check-grammar ch23-sally *ch23-sally-lexicon* *ch23-sally-rules*) t)
  ((ch23-count-parses ch23-sally *ch23-sally-lexicon* *ch23-sally-rules*) (> * 1))

  ;; 23-Natural-Language-For-Communication/ex_12
  "ch23-ex12: subject-verb agreement by augmentation"
  ((setq ch23-agreement
	 (ch23-grammar '(((Pronoun first) -> I) ((Pronoun third) -> it he)
			 ((Verb first) -> smell) ((Verb third) -> smells)
			 (Article -> the) (Noun -> wumpus))
		       '((S -> (NP $p) (VP $p)) ((NP $p) -> (Pronoun $p))
			 ((NP third) -> Article Noun)
			 ((VP $p) -> (Verb $p) (NP $q)) ((VP $p) -> (Verb $p))))))
  ((mapcar #'(lambda (s) (ch23-accepts-p s ch23-agreement))
	   '((I smell the wumpus) (it smells the wumpus) (the wumpus smells)
	     (I smells the wumpus) (it smell the wumpus) (the wumpus smell)))
   '(t t t nil nil nil))

  ;; 23-Natural-Language-For-Communication/ex_13
  "ch23-ex13: CYK returns the more probable of the two parses of 'I can fish'"
  ((let* ((noun 0.6) (pronoun 0.4)
	  (grammar (make-pcfg
		    :rules '((S NP VP 1.0) (VP Verb NP 0.8) (VP Modal Verb 0.2))
		    ;; NP -> Noun and NP -> Pronoun folded into the lexicon
		    :lexicon `((NP can ,(* noun 0.1)) (NP fish ,(* noun 0.3))
			       (NP I ,(* pronoun 0.4))
			       (Verb can 0.01) (Verb fish 0.1) (Modal can 0.3))))
	  (p-verb-np (* 1.0 (* pronoun 0.4) 0.8 0.01 (* noun 0.3)))
	  (p-modal (* 1.0 (* pronoun 0.4) 0.2 0.3 0.1)))
     (multiple-value-bind (tree p) (cyk-best-parse '(I can fish) grammar)
       (list tree (approximately-equal p (max p-verb-np p-modal) 1e-9)
	     (if (> p-modal p-verb-np) 'modal 'verb-np))))
   (destructuring-bind (tree same-p kind) *
     (and same-p
	  (equal tree (if (eq kind 'modal)
			  '(S (NP I) (VP (Modal can) (Verb fish)))
			'(S (NP I) (VP (Verb can) (NP fish))))))))

  ;; 23-Natural-Language-For-Communication/ex_14
  "ch23-ex14: an augmented grammar for a^n b^n c^n"
  ((setq ch23-abc
	 (ch23-grammar '((A -> a) (B -> b) (C -> c))
		       '((S -> (As $n) (Bs $n) (Cs $n))
			 ((As (s 0)) -> A) ((As (s $n)) -> A (As $n))
			 ((Bs (s 0)) -> B) ((Bs (s $n)) -> B (Bs $n))
			 ((Cs (s 0)) -> C) ((Cs (s $n)) -> C (Cs $n))))))
  ((loop for n from 1 to 6
	 always (loop for s in (ch23-all-strings '(a b c) n)
		      always (eq (ch23-accepts-p s ch23-abc)
				 (and (zerop (mod n 3))
				      (equal s (append (make-list (/ n 3) :initial-element 'a)
						       (make-list (/ n 3) :initial-element 'b)
						       (make-list (/ n 3) :initial-element 'c)))))))
   t)
  ((loop for n from 3 to 5
	 always (let ((as (make-list n :initial-element 'a))
		      (bs (make-list n :initial-element 'b))
		      (cs (make-list n :initial-element 'c)))
		  (and (ch23-accepts-p (append as bs cs) ch23-abc)
		       (not (ch23-accepts-p (append (cons 'a as) (rest bs) cs) ch23-abc))
		       (not (ch23-accepts-p (append as cs bs) ch23-abc))
		       (not (ch23-accepts-p (append (rest as) bs (cons 'c cs)) ch23-abc)))))
   t)

  ;; 23-Natural-Language-For-Communication/ex_15
  "ch23-ex15: article-noun agreement in noun phrases"
  ((setq ch23-np (ch23-grammar '(((Noun singular) -> agent) ((Noun plural) -> agents)
				 ((Article singular) -> an a) ((Article $n) -> the))
			       '((S -> (NP $n)) ((NP plural) -> (Noun plural))
				 ((NP $n) -> (Article $n) (Noun $n))))))
  ((mapcar #'(lambda (s) (ch23-accepts-p s ch23-np))
	   '((agents) (an agent) (the agents) (agent) (an agents)))
   '(t t t nil nil))
  )
