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

;;; Probabilistic grammars written as lists of rules (p lhs rhs...): a symbol
;;; that is the lhs of no rule is a word.  The inside probability of a phrase
;;; sums, over the rules for X, the rule probability times the ways of
;;; splitting the words among the parts of its right-hand side, an empty one
;;; included.  (A part that comes back to the same symbol and span is counted
;;; as 0: in the grammars here this happens only next to a part that cannot
;;; be empty, so that it adds nothing.)

(defun ch23-nonterminals (pcfg) (remove-duplicates (mapcar #'second pcfg)))

(defun ch23-inside (pcfg start words)
  (let ((nonterminals (ch23-nonterminals pcfg))
	(memo (make-hash-table :test #'equal))
	(n (length words)))
    (labels ((inside (x i k)
	       (cond ((not (member x nonterminals))
		      (if (and (= k (+ i 1)) (eq (nth i words) x)) 1 0))
		     (t (let ((key (list x i k)))
			  (multiple-value-bind (value found) (gethash key memo)
			    (if found
				value
			      (progn
				(setf (gethash key memo) 0)
				(setf (gethash key memo)
				      (loop for rule in pcfg
					    when (eq (second rule) x)
					      sum (* (first rule) (parts (cddr rule) i k)))))))))))
	     (parts (symbols i k)
	       (if (null symbols)
		   (if (= i k) 1 0)
		 (loop for j from i to k
		       sum (let ((first (inside (first symbols) i j)))
			     (if (zerop first) 0 (* first (parts (rest symbols) j k))))))))
      (inside start 0 n))))

(defun ch23-pcfg-grammar (pcfg start)
  "The grammar of PCFG for the chart parser: a rule whose right-hand side
  is one word goes in the lexicon."
  (let ((nonterminals (ch23-nonterminals pcfg)))
    (ch23-grammar
     (loop for (nil lhs . rhs) in pcfg
	   when (and (= (length rhs) 1) (not (member (first rhs) nonterminals)))
	     collect (list lhs '-> (first rhs)))
     (loop for (nil lhs . rhs) in pcfg
	   unless (and (= (length rhs) 1) (not (member (first rhs) nonterminals)))
	     collect (list* lhs '-> rhs))
     start)))

(defun ch23-tree-probability (tree pcfg)
  "The product of the probabilities of the rules used in a parse TREE."
  (if (atom tree)
      1
    (let* ((labels (mapcar #'(lambda (c) (if (consp c) (first c) c)) (rest tree)))
	   (rule (find-if #'(lambda (r) (and (eq (second r) (first tree))
					     (equal (cddr r) labels)))
			  pcfg)))
      (* (first rule)
	 (reduce #'* (mapcar #'(lambda (c) (ch23-tree-probability c pcfg)) (rest tree)))))))

(defun ch23-check-pcfg (pcfg start phrases)
  "For each phrase: does the chart parser accept it exactly when its inside
  probability is positive, does every parse yield it, and is the sum of the
  probabilities of the parses its inside probability?"
  (let ((grammar (ch23-pcfg-grammar pcfg start)))
    (every #'(lambda (phrase)
	       (let ((parses (chart-parses phrase grammar))
		     (p (ch23-inside pcfg start phrase)))
		 (and (eq (not (null parses)) (> p 0))
		      (every #'(lambda (tree) (equal (ch23-tree-yield tree) phrase)) parses)
		      (= p (sum parses #'(lambda (tree) (ch23-tree-probability tree pcfg)))))))
	   phrases)))

(defparameter *ch23-vp-pcfg*
  '((1/10 VP Verb) (1/5 VP Copula Adjective) (1/2 VP Verb Det Noun) (1/5 VP VP Adverb)
    (1 Det the) (1/2 Verb is) (1/2 Verb shoots) (4/5 Copula is) (1/5 Copula seems)
    (1/2 Adjective unwell) (1/2 Adjective well) (1/2 Adverb well) (1/2 Adverb badly)
    (3/5 Noun duck) (2/5 Noun well)))

(defparameter *ch23-np-pcfg*
  '((3/5 NP Det AdjString Noun) (2/5 NP Det NounNounCompound)
    (1/2 AdjString Adj AdjString) (1/2 AdjString)
    (1 NounNounCompound Noun Noun) (4/5 Det the) (1/5 Det a)
    (1/2 Adj small) (1/2 Adj green) (3/5 Noun village) (2/5 Noun green)))

;;; A two-state HMM as a PCFG (exercise 23.2): S -> N_s with the prior of s,
;;; N_s -> w N_t emits w and moves to t, N_s -> w emits the last word.

(defparameter *ch23-hmm-prior* '((A . 3/5) (B . 2/5)))
(defparameter *ch23-hmm-transition* '((A (A . 7/10) (B . 3/10)) (B (A . 1/5) (B . 4/5))))
(defparameter *ch23-hmm-emission* '((A (x . 9/10) (y . 1/10)) (B (x . 3/10) (y . 7/10))))

(defun ch23-hmm-state-symbol (s) (if (eq s 'A) 'NA 'NB))

(defun ch23-hmm-pcfg ()
  (append
   (loop for (s . p) in *ch23-hmm-prior* collect (list p 'S (ch23-hmm-state-symbol s)))
   (loop for (s . emissions) in *ch23-hmm-emission*
	 nconc (loop for (w . e) in emissions
		     nconc (cons (list e (ch23-hmm-state-symbol s) w)
				 (loop for (u . a) in (cdr (assoc s *ch23-hmm-transition*))
				       collect (list (* e a) (ch23-hmm-state-symbol s) w
						     (ch23-hmm-state-symbol u))))))))

(defun ch23-hmm-forward (words)
  "P(words) by the forward algorithm of the HMM."
  (flet ((emit (s w) (cdr (assoc w (cdr (assoc s *ch23-hmm-emission*))))))
    (let ((f (mapcar #'(lambda (s) (* (cdr (assoc s *ch23-hmm-prior*)) (emit s (first words))))
		     '(A B))))
      (dolist (w (rest words) (sum f))
	(setf f (mapcar #'(lambda (u)
			    (* (emit u w)
			       (sum (mapcar #'(lambda (s fs)
						(* fs (cdr (assoc u (cdr (assoc s *ch23-hmm-transition*))))))
					    '(A B) f))))
			'(A B)))))))

;;; Ordering phrases by bigram probability (exercise 23.20)

(defun ch23-permutations (list)
  (if (null list)
      (list nil)
    (loop for x in list
	  nconc (mapcar #'(lambda (p) (cons x p))
			(ch23-permutations (remove x list :count 1 :test #'eq))))))

(defun ch23-bigram-log-probability (words bigrams unigrams vocabulary)
  "The add-one log probability of the bigrams of WORDS."
  (loop for (a b) on words
	while b
	sum (log (/ (+ 1 (gethash (list a b) (ngram-model-counts bigrams) 0))
		    (+ (gethash a unigrams 0) vocabulary)))))

;;; Exercise 23.10: one word of each set of categories of a grammar, a
;;; recogniser PCFG for a CNF grammar, and random sentences

(defun ch23-word-kinds (grammar)
  "One word for each distinct set of lexical categories of GRAMMAR."
  (let ((kinds nil))
    (dolist (entry (grammar-lexicon grammar))
      (dolist (word (rule-rhs entry))
        (let ((key (sort (mapcar #'string (copy-list (categories-for word grammar)))
                         #'string<)))
          (unless (assoc key kinds :test #'equal)
            (push (cons key word) kinds)))))
    (mapcar #'cdr kinds)))

(defun ch23-recogniser-pcfg (grammar)
  "The PCFG of the CNF grammar GRAMMAR with probability 1 for every rule,
  so that CYK-PARSE gives a positive probability exactly to its sentences."
  (make-pcfg :rules (mapcar #'(lambda (r) (append (list (rule-lhs r)) (rule-rhs r) '(1)))
                            (grammar-rules grammar))
             :lexicon (loop for entry in (grammar-lexicon grammar)
                            nconc (loop for word in (rule-rhs entry)
                                        collect (list (rule-lhs entry) word 1)))
             :start-symbol (grammar-start-symbol grammar)))

(defun ch23-cyk-accepts-p (words pcfg)
  (> (nth-value 1 (cyk-best-parse words pcfg)) 0))

(defun ch23-generate (symbol depth grammar)
  "A random sentence of GRAMMAR from SYMBOL: a word of a lexical category
  (with probability 1/2 if the category also has rules), or the expansion
  of a random rule; throw CH23-TOO-DEEP past DEPTH rules."
  (let ((words (loop for entry in (grammar-lexicon grammar)
                     when (eq (rule-lhs entry) symbol) append (rule-rhs entry)))
        (rules (remove-if-not #'(lambda (r) (eq (rule-lhs r) symbol))
                              (grammar-rules grammar))))
    (cond ((and words (or (null rules) (< (random 1.0) 0.5)))
           (list (random-element words)))
          ((= depth 0) (throw 'ch23-too-deep nil))
          (t (loop for s in (rule-rhs (random-element rules))
                   append (ch23-generate s (- depth 1) grammar))))))

(defun ch23-longer-sentences (grammar seed &optional (n 10))
  "N random sentences of GRAMMAR of 5 to 8 words, drawn with depth 6 from
  the random state SEED (at most 5000 draws)."
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed
  (let ((found nil))
    (loop repeat 5000
          while (< (length found) n)
          do (let ((s (catch 'ch23-too-deep
                        (ch23-generate (grammar-start-symbol grammar) 6 grammar))))
               (when (and s (<= 5 (length s) 8))
                 (push s found))))
    found))

;;; Exercise 23.21: the phone HMM for [m], states 0 Start (silent, as the
;;; HMM starts from X_0), 1 Onset, 2 Mid, 3 End, 4 Final

(defparameter *ch23-phone-transition*
  '((0 1 0 0 0) (0 3/10 7/10 0 0) (0 0 9/10 1/10 0) (0 0 0 2/5 3/5) (0 0 0 0 1)))

(defparameter *ch23-phone-emission*
  '((1 (C1 . 1/2) (C2 . 1/5) (C3 . 3/10))
    (2 (C3 . 1/5) (C4 . 7/10) (C5 . 1/10))
    (3 (C4 . 1/10) (C6 . 1/2) (C7 . 2/5))))

(defun ch23-phone-sensor (e state)
  (or (cdr (assoc e (cdr (assoc state *ch23-phone-emission*)))) 0))

(defun ch23-phone-hmm ()
  (make-hmm :transition *ch23-phone-transition*
            :sensor (loop for e in '(C1 C2 C3 C4 C5 C6 C7)
                          collect (cons e (loop for state below 5
                                                collect (ch23-phone-sensor e state))))
            :prior '(1 0 0 0 0)))

(defun ch23-phone-joint (path ev)
  "P(path, ev) from the silent start state."
  (let ((p 1) (previous 0))
    (loop for state in path
          for e in ev
          do (setf p (* p (nth state (nth previous *ch23-phone-transition*))
                        (ch23-phone-sensor e state))
                   previous state))
    p))

(defun ch23-best-joint (ev)
  "The largest P(path, ev) over all the 5^n paths, by enumeration."
  (let ((best 0))
    (labels ((walk (path rest)
               (if (null rest)
                   (setf best (max best (ch23-phone-joint (reverse path) ev)))
                   (dotimes (state 5)
                     (walk (cons state path) (rest rest))))))
      (walk nil ev))
    best))

;;;; Helpers for the values of the community answers

(defun ch23-ww-strings (max-length)
  "The strings of a's and b's that the noncontracting grammar of the
  community answer for ww generates, up to MAX-LENGTH symbols: S -> a A S |
  b B S | a AE | b BE, AE -> ah, BE -> bh, ah -> a, bh -> b, X y -> y X and
  X yh -> xh y for X in {A, B} and y in {a, b}."
  ;; the shadows A and B are written SHA and SHB: symbols ignore case
  (let ((rules (append '(((S) (a SHA S)) ((S) (b SHB S)) ((S) (a AE)) ((S) (b BE))
			 ((AE) (ah)) ((BE) (bh)) ((ah) (a)) ((bh) (b)))
		       (loop for (x xh) in '((SHA ah) (SHB bh))
			     nconc (loop for (y yh) in '((a ah) (b bh))
					 collect (list (list x y) (list y x))
					 collect (list (list x yh) (list xh y))))))
	(seen (make-hash-table :test #'equal))
	(frontier (list '(S)))
	(generated nil))
    (loop while frontier
	  do (let ((form (pop frontier)))
	       (if (every #'(lambda (x) (member x '(a b))) form)
		   (pushnew form generated :test #'equal)
		 (loop for (lhs rhs) in rules
		       do (loop for i from 0 to (- (length form) (length lhs))
				when (equal (subseq form i (+ i (length lhs))) lhs)
				  do (let ((new (append (subseq form 0 i) rhs (subseq form (+ i (length lhs))))))
				       (when (and (<= (length new) max-length) (not (gethash new seen)))
					 (setf (gethash new seen) t)
					 (push new frontier))))))))
    generated))

(defun ch23-distortions (spans)
  "d_i = START(f_i) - END(f_i-1) - 1 for the French spans (start end) of the
  phrases, in the order of the English phrases."
  (loop for (start nil) in spans
	for previous-end = 0 then end
	for (nil end) in spans
	collect (- start previous-end 1)))

;;; The grammar E0 of aima-python (Figure 22.4 and its lexicon), and the
;;; nonempty cells of the CYK chart of a grammar in Chomsky Normal Form

(defun ch23-python-e0 ()
  (ch23-grammar
   '((Noun -> stench breeze glitter nothing wumpus pit pits gold east)
     (Verb -> is see smell shoot fell stinks go grab carry kill turn feel)
     (Adjective -> right left east south back smelly)
     (Adverb -> here there nearby ahead right left east south back)
     (Pronoun -> me you I it) (Name -> John Mary Boston Aristotle) (Article -> the a an)
     (Preposition -> to in on near) (Conjunction -> and or but) (Digit -> 0 1 2 3 4 5 6 7 8 9)
     (That -> that))
   '((S -> NP VP) (S -> S Conjunction S) (NP -> Pronoun) (NP -> Name) (NP -> Noun)
     (NP -> Article Noun) (NP -> Digit Digit) (NP -> NP PP) (NP -> NP RelClause) (VP -> Verb)
     (VP -> VP NP) (VP -> VP Adjective) (VP -> VP PP) (VP -> VP Adverb) (PP -> Preposition NP)
     (RelClause -> That VP))))

(defun ch23-cnf-rhs (grammar lhs)
  "The right-hand sides of the rules of LHS, as a sorted list."
  (sort (mapcar #'rule-rhs (remove-if-not #'(lambda (r) (eq (rule-lhs r) lhs)) (grammar-rules grammar)))
	#'string< :key #'prin1-to-string))

(defun ch23-cnf-words (grammar category)
  (remove-duplicates (loop for l in (grammar-lexicon grammar)
			   when (eq (rule-lhs l) category) append (rule-rhs l))))

(defun ch23-cyk-cells (words grammar)
  "An alist from (start length) to the categories that derive the words of
  that span, for a grammar in Chomsky Normal Form."
  (let* ((n (length words)) (cells (make-hash-table :test #'equal)))
    (loop for w in words for i from 0
	  do (setf (gethash (list i 1) cells)
		   (remove-duplicates (loop for l in (grammar-lexicon grammar)
					    when (member w (rule-rhs l)) collect (rule-lhs l)))))
    (loop for len from 2 to n
	  do (loop for start from 0 to (- n len)
		   do (let ((found nil))
			(loop for k from 1 below len
			      do (dolist (r (grammar-rules grammar))
				   (destructuring-bind (y z) (rule-rhs r)
				     (when (and (member y (gethash (list start k) cells))
						(member z (gethash (list (+ start k) (- len k)) cells)))
				       (pushnew (rule-lhs r) found)))))
			(setf (gethash (list start len) cells) found))))
    cells))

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

  "As in the community answer: the noncontracting grammar for ww, with"
  "shadows A, B, end markers AE, BE and hatted letters ah, bh, generates"
  "exactly the 30 strings ww up to length 8"
  ((ch23-ww-strings 8)
   (and (= (length *) 30)
	(null (set-exclusive-or * (loop for n from 1 to 4
					nconc (mapcar #'(lambda (w) (append w w)) (ch23-all-strings '(a b) n)))
				:test #'equal))))

  ;; 23-Natural-Language-For-Communication/ex_7
  "ch23-ex07: each grammar parses the sentence as often as the rules allow"
  ((setq ch23-walk '(someone walked slowly to the supermarket)))
  ((loop for rules in *ch23-walk-grammars*
	 always (ch23-check-grammar ch23-walk *ch23-walk-lexicon* rules))
   t)
  ((mapcar #'(lambda (rules) (ch23-count-parses ch23-walk *ch23-walk-lexicon* rules))
	   *ch23-walk-grammars*)
   (some #'plusp *))

  "As in the community answer: one parse tree in B and in C, and the six"
  "example sentences of each grammar (three English, three not) with the"
  "extended lexicon"
  ((mapcar #'(lambda (rules) (ch23-count-parses ch23-walk *ch23-walk-lexicon* rules))
	   *ch23-walk-grammars*)
   '(0 1 1))
  ((let ((lexicon '((Pronoun -> someone she) (Verb -> walked slept ran)
		    (Adv -> slowly soundly very quickly quietly) (Prep -> to in after)
		    (Article -> the a) (Noun -> supermarket dog dogs park station cat dinner garden))))
     (loop for rules in *ch23-walk-grammars*
	   for sentences in '(((the dog slept in the park) (she ran very quickly to the station)
			       (the cat slept very soundly after dinner) (dog slept in park after the dinner)
			       (she slept soundly very in the park) (a dogs slept in the garden))
			      ((the dog ran quickly after the cat) (she slept soundly in the garden)
			       (a cat walked in the park after dinner) (the the dog slept in the park)
			       (dog ran quickly to the station) (she slept quickly soundly slowly in the park))
			      ((a cat slept quietly in the garden) (someone walked to the station after dinner)
			       (she ran to the park very quickly) (a the dog slept in the park)
			       (she ran to the station quickly quickly) (a dogs ran quickly to the station)))
	   always (every #'(lambda (s) (plusp (ch23-count-parses s lexicon rules))) sentences)))
   t)

  ;; 23-Natural-Language-For-Communication/ex_11
  "ch23-ex11: the parses of 'Sally swims in streams and pools'"
  ((setq ch23-sally '(Sally swims in streams and pools)))
  ((ch23-check-grammar ch23-sally *ch23-sally-lexicon* *ch23-sally-rules*) t)
  ((ch23-count-parses ch23-sally *ch23-sally-lexicon* *ch23-sally-rules*) (> * 1))

  "As in the community answer: two trees"
  ((ch23-count-parses ch23-sally *ch23-sally-lexicon* *ch23-sally-rules*) 2)
  "and 22 entries of CYK on the CNF of the grammar, in these cells (start,"
  "length)"
  ((let ((cells (ch23-cyk-cells ch23-sally (cnf-grammar (ch23-grammar *ch23-sally-lexicon* *ch23-sally-rules*)))))
     (flet ((cell (start len) (sort (copy-list (gethash (list start len) cells)) #'string< :key #'symbol-name)))
       (list (loop for v being the hash-values of cells sum (length v))
	     (cell 0 1) (cell 2 1) (list (cell 1 1) (cell 3 1) (cell 5 1))
	     (list (cell 0 2) (cell 0 4) (cell 0 6)) (list (cell 2 2) (cell 2 4))
	     (list (cell 1 3) (cell 3 3) (cell 1 5)) (length (cell 4 2))
	     (loop for (start len) in '((0 3) (0 5) (1 2) (1 4) (2 3) (3 2)) append (cell start len)))))
   '(22 (NP) (Prep) ((NP VP) (NP VP) (NP VP)) ((S) (S) (S)) ((PP) (PP))
     ((NP VP) (NP VP) (NP VP)) 2 nil))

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

  "The grammar of the community answer, with a category for each person:"
  "they shoot it, he smells me, not they shoots it, he smell me"
  ((let ((g (ch23-grammar '((PronounPlain -> I you we they) (PronounThird -> he she it)
			    (PronounObject -> me you him her it us them) (Article -> the a)
			    (Noun -> wumpus pit) (VerbPlain -> smell shoot) (VerbThird -> smells shoots))
			  '((S -> NPplain VPplain) (S -> NP3 VP3) (NPplain -> PronounPlain)
			    (NP3 -> PronounThird) (NP3 -> Article Noun) (VPplain -> VerbPlain NP)
			    (VPplain -> VerbPlain) (VP3 -> VerbThird NP) (VP3 -> VerbThird)
			    (NP -> PronounObject) (NP -> Article Noun)))))
     (mapcar #'(lambda (s) (ch23-accepts-p s g))
	     '((I smell the wumpus) (it smells the pit) (they shoot it) (he smells me)
	       (I smells the wumpus) (it smell the pit) (they shoots it) (he smell me))))
   '(t t t t nil nil nil nil))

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

  "As in the community answer: the two priors 0.00096 and 0.0002304, their"
  "sum, and the posteriors 0.806 and 0.194"
  ((let* ((lexicon '((NP can 0.06d0) (NP fish 0.18d0) (NP I 0.16d0)
		     (Verb can 0.01d0) (Verb fish 0.1d0) (Modal can 0.3d0)))
	  (modal (nth-value 1 (cyk-best-parse '(I can fish)
					      (make-pcfg :rules '((S NP VP 1.0d0) (VP Verb NP 0.8d0)
								  (VP Modal Verb 0.2d0))
							 :lexicon lexicon))))
	  (verb (nth-value 1 (cyk-best-parse '(I can fish)
					     (make-pcfg :rules '((S NP VP 1.0d0) (VP Verb NP 0.8d0))
							:lexicon lexicon)))))
     (list modal verb (+ modal verb) (/ modal (+ modal verb)) (/ verb (+ modal verb))))
   (and (approximately-equal (subseq * 0 3) '(0.00096d0 0.0002304d0 0.0011904d0) 1d-12)
	(= (round (* 1000 (fourth *))) 806) (= (round (* 1000 (fifth *))) 194)))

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

  "As in the community answer"
  ((list (ch23-accepts-p '(a a b b c c) ch23-abc) (ch23-accepts-p '(a a b b b c) ch23-abc))
   '(t nil))

  ;; 23-Natural-Language-For-Communication/ex_15
  "ch23-ex15: article-noun agreement in noun phrases"
  ((setq ch23-np (ch23-grammar '(((Noun singular) -> agent) ((Noun plural) -> agents)
				 ((Article singular) -> an a) ((Article $n) -> the))
			       '((S -> (NP $n)) ((NP plural) -> (Noun plural))
				 ((NP $n) -> (Article $n) (Noun $n))))))
  ((mapcar #'(lambda (s) (ch23-accepts-p s ch23-np))
	   '((agents) (an agent) (the agents) (agent) (an agents)))
   '(t t t nil nil))

  "The grammar of the community answer, with a and an: as in the answer,"
  "the agent, not a agent, an pit or a agents"
  ((let ((g (ch23-grammar '((NounSg -> wumpus pit) (NounSgVowel -> agent)
			    (NounPlural -> agents wumpuses pits) (ArticleAny -> the)
			    (ArticleSg -> a the) (AnSg -> an))
			  '((NP -> NounPlural) (NP -> ArticleAny NounPlural) (NP -> ArticleSg NounSg)
			    (NP -> AnSg NounSgVowel) (NP -> ArticleAny NounSgVowel))
			  'NP)))
     (mapcar #'(lambda (s) (ch23-accepts-p s g))
	     '((agents) (an agent) (agent) (an agents) (a pit) (the agents)
	       (the agent) (a agent) (an pit) (a agents))))
   '(t t nil nil t t t nil nil nil))

  ;; 23-Natural-Language-For-Communication/ex_2
  "ch23-ex02: the PCFG of an HMM gives every string its forward probability"
  ((setq ch23-hmm-pcfg (ch23-hmm-pcfg)))
  ((loop for n from 1 to 4
	 always (loop for s in (ch23-all-strings '(x y) n)
		      always (= (ch23-inside ch23-hmm-pcfg 'S s) (ch23-hmm-forward s))))
   t)

  ;; 23-Natural-Language-For-Communication/ex_3
  "ch23-ex03: the VP grammar accepts exactly the phrases of positive"
  "probability, and P('is well well') is the sum over its parses"
  ((mapcar #'(lambda (s) (> (ch23-inside *ch23-vp-pcfg* 'VP s) 0))
	   '((shoots the duck well well well) (seems the well well)
	     (shoots the unwell well badly)))
   '(t nil nil))
  ((ch23-check-pcfg *ch23-vp-pcfg* 'VP
		    '((is well well) (shoots the duck well well well) (seems the well well)
		      (shoots the unwell well badly) (is) (seems unwell badly)))
   t)
  ((length (chart-parses '(is well well) (ch23-pcfg-grammar *ch23-vp-pcfg* 'VP))) (> * 1))

  "As in the community answer: P('shoots the duck well well well') ="
  "1.5e-4, P('is well well') = 0.0085 with two parses, and the probability"
  "of a VP of 1, 2 and 3 words"
  ((list (ch23-inside *ch23-vp-pcfg* 'VP '(shoots the duck well well well))
	 (ch23-inside *ch23-vp-pcfg* 'VP '(is well well))
	 (length (chart-parses '(is well well) (ch23-pcfg-grammar *ch23-vp-pcfg* 'VP))))
   '(3/20000 17/2000 2))
  ((let ((vocabulary '(the is shoots seems unwell well badly duck)))
     (loop for n from 1 to 3
	   collect (loop for s in (ch23-all-strings vocabulary n)
			 sum (ch23-inside *ch23-vp-pcfg* 'VP s))))
   '(1/10 11/50 68/125))

  ;; 23-Natural-Language-For-Communication/ex_4
  "ch23-ex04: with the empty AdjString, the NP grammar accepts exactly the"
  "phrases of positive probability, and P('the green green') sums its parses"
  ((mapcar #'(lambda (s) (> (ch23-inside *ch23-np-pcfg* 'NP s) 0))
	   '((a small green village) (a green green green) (a small village green)))
   '(t t nil))
  ((ch23-check-pcfg *ch23-np-pcfg* 'NP
		    '((the green green) (a small green village) (a green green green)
		      (a small village green) (the village) (a village green)))
   t)
  ((length (chart-parses '(the green green) (ch23-pcfg-grammar *ch23-np-pcfg* 'NP)))
   (> * 1))

  "As in the community answer: 0.00225, 0.0015, the two parses of 'the"
  "green green' (0.024 and 0.0512) and their sum 0.0752"
  ((list (ch23-inside *ch23-np-pcfg* 'NP '(a small green village))
	 (ch23-inside *ch23-np-pcfg* 'NP '(a green green green))
	 (* 3/5 4/5 (* 1/2 1/2 1/2) 2/5) (* 2/5 4/5 1 2/5 2/5)
	 (ch23-inside *ch23-np-pcfg* 'NP '(the green green))
	 (length (chart-parses '(the green green) (ch23-pcfg-grammar *ch23-np-pcfg* 'NP))))
   '(9/4000 3/2000 3/125 32/625 47/625 2))

  ;; 23-Natural-Language-For-Communication/ex_20
  "ch23-ex20: the most probable order of 4 words under a bigram model of"
  "Pride and Prejudice recovers the original phrase far above chance (1/24)"
  ((let* ((text (text-words (read-aima-data-text "EN-text/pride.txt")))
	  (train (subseq text 0 100000))
	  (test (coerce (subseq text 100000) 'vector))
	  (bigrams (make-ngram-model 2 train))
	  (unigrams (make-hash-table :test #'equal)))
     (dolist (w train) (incf (gethash w unigrams 0)))
     #+sbcl (setf *random-state* (sb-ext:seed-random-state 20))
     (loop repeat 100
	   count (let* ((start (random (- (length test) 4)))
			(phrase (coerce (subseq test start (+ start 4)) 'list))
			(vocabulary (+ 1 (hash-table-count unigrams))))
		   (equal phrase
			  (the-biggest #'(lambda (p) (ch23-bigram-log-probability
						      p bigrams unigrams vocabulary))
				       (ch23-permutations phrase))))))
   (>= * 20))

  "The best order of the words of the community answer"
  ((let* ((text (text-words (read-aima-data-text "EN-text/pride.txt")))
	  (train (subseq text 0 100000))
	  (bigrams (make-ngram-model 2 train))
	  (unigrams (make-hash-table :test #'equal)))
     (dolist (w train) (incf (gethash w unigrams 0)))
     (the-biggest #'(lambda (p) (ch23-bigram-log-probability p bigrams unigrams
							       (+ 1 (hash-table-count unigrams))))
		  (ch23-permutations '("i" "have" "never" "seen" "a" "better" "programming" "language"))))
   '("programming" "language" "never" "seen" "i" "have" "a" "better"))

  ;; 23-Natural-Language-For-Communication/ex_10
  "ch23-ex10: the CNF form of E0 has binary rules only, and it and CYK"
  "accept the same strings as E0, up to 4 words and on longer sentences"
  ((setq ch23-cnf (cnf-grammar *E0*)
         ch23-cnf-pcfg (ch23-recogniser-pcfg ch23-cnf)))
  ((every #'(lambda (r)
              (and (= (length (rule-rhs r)) 2)
                   (every #'(lambda (s)
                              (or (rewrites-for s ch23-cnf)
                                  (find s (grammar-lexicon ch23-cnf) :key #'rule-lhs)))
                          (rule-rhs r))))
          (grammar-rules ch23-cnf))
   t)
  ((some #'(lambda (r) (member 'S (rule-rhs r))) (grammar-rules ch23-cnf)) nil)
  "One word for each set of categories, all the strings of 1 to 4 words:"
  ((let ((kinds (ch23-word-kinds *E0*)) (accepted 0) (agree t))
     (loop for n from 1 to 4 do
       (dolist (s (ch23-all-strings kinds n))
         (let ((original (ch23-accepts-p s *E0*)))
           (unless (and (eq original (ch23-accepts-p s ch23-cnf))
                        (eq original (ch23-cyk-accepts-p s ch23-cnf-pcfg)))
             (setf agree nil))
           (when original (incf accepted)))))
     (list agree accepted))
   (and (first *) (> (second *) 100)))
  "Random sentences of E0 of 5 to 8 words, from 3 seeds:"
  ((loop for seed in '(10 11 12)
         collect (ch23-longer-sentences *E0* seed))
   (every #'(lambda (sentences)
              (and (= (length sentences) 10)
                   (every #'(lambda (s)
                              (and (ch23-accepts-p s *E0*)
                                   (ch23-accepts-p s ch23-cnf)
                                   (ch23-cyk-accepts-p s ch23-cnf-pcfg)))
                          sentences)))
          *))

  "As in the community answer, on the E0 of aima-python: 15 binary rules,"
  "the rules of S and S', of Conjunction_S' and of NP, 17 words for NP and"
  "12 for VP, and no Pronoun, Name or Verb left"
  ((let ((cnf (cnf-grammar (ch23-python-e0))))
     (list (length (grammar-rules cnf))
	   (ch23-cnf-rhs cnf 'S) (ch23-cnf-rhs cnf (intern "S'")) (ch23-cnf-rhs cnf (intern "CONJUNCTION_S'"))
	   (ch23-cnf-rhs cnf 'NP)
	   (length (ch23-cnf-words cnf 'NP)) (length (ch23-cnf-words cnf 'VP))
	   (intersection '(Pronoun Name Verb) (mapcar #'rule-lhs (grammar-lexicon cnf)))))
   (let ((s1 (intern "S'")) (cs1 (intern "CONJUNCTION_S'")))
     (equal * `(15 ((NP VP) (,s1 ,cs1)) ((NP VP) (,s1 ,cs1)) ((Conjunction ,s1))
		((Article Noun) (Digit Digit) (NP PP) (NP RelClause)) 17 12 nil))))

  ;; 23-Natural-Language-For-Communication/ex_21
  "ch23-ex21: Viterbi on the phone HMM for [m] finds a path of maximal"
  "joint probability among all the 5^7 paths"
  ((setq ch23-phones '(C1 C2 C3 C4 C4 C6 C7)))
  ((multiple-value-list (hmm-viterbi (ch23-phone-hmm) ch23-phones))
   (destructuring-bind (path probabilities) *
     (let ((best (ch23-best-joint ch23-phones))
           (p-e1 (loop for state below 5
                       sum (* (nth state (first *ch23-phone-transition*))
                              (ch23-phone-sensor 'C1 state)))))
       (and (= (length path) 7)
            (> best 0)
            (= (ch23-phone-joint path ch23-phones) best)
            ;; the first message is normalized by P(C1)
            (= (* (car (last probabilities)) p-e1) best)))))
  "As in the community answer: the Viterbi messages (times P(C1) = 0.5),"
  "the 5 possible paths, the second best, the total probability, and the"
  "best path ending in Final"
  ((mapcar #'(lambda (m) (* m 1/2)) (second (multiple-value-list (hmm-viterbi (ch23-phone-hmm) ch23-phones))))
   (approximately-equal * '(0.5 0.03 0.0042 0.002646 0.00166698 0.000083349 0.000013336) 1e-9))
  ((let ((joints nil))
     (labels ((walk (path rest)
		(if (null rest)
		    (let ((p (ch23-phone-joint (reverse path) ch23-phones)))
		      (when (> p 0) (push p joints)))
		  (dotimes (state 5) (walk (cons state path) (rest rest))))))
       (walk nil ch23-phones))
     (setq joints (sort joints #'>))
     (list (length joints) (/ (round (* (second joints) (expt 10 8))) (expt 10 8))
	   (/ (round (* (reduce #'+ joints) (expt 10 7))) (expt 10 7))
	   (/ (round (* (first joints) 3/5 (expt 10 8))) (expt 10 8))))
   '(5 667/100000000 213/10000000 800/100000000))

  ;; 23-Natural-Language-For-Communication/ex_19
  "ch23-ex19: as in the community answer, the distortions of the red car"
  "add up to -1, and in general to END(f_n) - N"
  ((list (ch23-distortions '((1 4) (6 6) (5 5) (7 8) (9 11))) (ch23-distortions '((1 1) (3 3) (2 2))))
   '((0 1 -2 1 0) (0 1 -2)))
  ((every #'(lambda (perm)
	      (let ((lengths '(1 2 1 3)) (starts nil) (pos 1))
		(dolist (k perm) (push (cons k pos) starts) (incf pos (nth k lengths)))
		(let ((spans (loop for k below 4
				   collect (let ((s (cdr (assoc k starts)))) (list s (+ s (nth k lengths) -1))))))
		  (= (reduce #'+ (ch23-distortions spans)) (- (second (car (last spans))) 7)))))
	  (ch23-permutations '(0 1 2 3)))
   t)
  )
