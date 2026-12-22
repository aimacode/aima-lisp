
(deftest language 
  "Test the chart parser on some grammars."
  "First the simple E0 grammar from page 665."
  ((chart-parses '(I smell a stench) *E0*)
   '((S (NP (PRONOUN I)) 
        (VP (VP (VERB SMELL)) (NP (ARTICLE A) (NOUN STENCH))))))
  ((chart-parses '(the gold is in 2 2) *E0*)
   '((S (NP (ARTICLE THE) (NOUN GOLD)) 
        (VP (VP (VERB IS)) (PP (PREPOSITION IN) (NP (DIGIT 2) (DIGIT 2)))))))
  "Now the E1 grammar to show how pronoun case is handled."
  "It is grammatical to use 'I' as a subject, but not 'me'."
  ((chart-parses '(I shot the wumpus) *E1*)
   (renaming? * '((S ((NP SUBJECTIVE) ((PRONOUN SUBJECTIVE) I)) 
                     (VP (VERB SHOT) 
                         ((NP $CASE.10) (ARTICLE THE) (NOUN WUMPUS)))))))
   ((chart-parses '(Me shot the wumpus) *E1*)
    'NIL)
   "The E0 grammar allows anything (including 'me') as a subject:"
   ((chart-parses '(Me shot the wumpus) *E0*)
    '((S (NP (PRONOUN ME)) 
         (VP (VP (VERB SHOT)) (NP (ARTICLE THE) (NOUN WUMPUS))))))
   "Now for a longer sentence"
   ((chart-parses '(I see the wumpus in 2 3 and it is smelly ) *e1*)
    (renaming?
     *
     '((S (S ((NP SUBJECTIVE) ((PRONOUN SUBJECTIVE) I)) 
             (VP (VERB SEE) 
                 ((NP $CASE.218) ((NP $CASE.220) (ARTICLE THE) (NOUN WUMPUS)) 
                  (PP (PREPOSITION IN) ((NP $CASE.225) (DIGIT 2) (DIGIT 3)))))) 
          (CONJUNCTION AND) 
          (S ((NP $CASE.234) ((PRONOUN $CASE) IT)) 
             (VP (VERB IS) (ADJECTIVE SMELLY)))))))
   "An example from the simple arithmetic grammar."
   ((chart-parses '([ 1 + 2 ] * 3 0) *arithmetic-grammar*)
    '(((EXP (* (+ 1 2) (+ (* 10 3) 0))) 
       ((EXP (+ 1 2)) 
        ([ [) 
        ((EXP (+ 1 2)) 
         ((EXP 1) ((NUMBER 1) ((DIGIT 1) 1)))
         ((OPERATOR +) +)
         ((EXP 2) ((NUMBER 2) ((DIGIT 2) 2))))
        (] ]))
       ((OPERATOR *) *)
       ((EXP (+ (* 10 3) 0)) 
        ((NUMBER (+ (* 10 3) 0)) ((NUMBER 3) ((DIGIT 3) 3)) ((DIGIT 0) 0))))))
   "The function MEANINGS picks out just the semantics"
   ((meanings '([ 1 + 2 ] * 3 0) *arithmetic-grammar*)
    '((* (+ 1 2) (+ (* 10 3) 0))))
   "Note that strings can be ambiguous, yielding two or more parses."
   ((meanings '(1 + 2 * 3) *arithmetic-grammar*)
    '((* (+ 1 2) 3) (+ 1 (* 2 3))))
   ((chart-parses '(1 + 2 * 3) *arithmetic-grammar*)
    '(((EXP (* (+ 1 2) 3)) 
       ((EXP (+ 1 2)) ((EXP 1) ((NUMBER 1) ((DIGIT 1) 1)))
        ((OPERATOR +) +) ((EXP 2) ((NUMBER 2) ((DIGIT 2) 2))))
       ((OPERATOR *) *) ((EXP 3) ((NUMBER 3) ((DIGIT 3) 3))))
      ((EXP (+ 1 (* 2 3))) 
       ((EXP 1) ((NUMBER 1) ((DIGIT 1) 1))) 
       ((OPERATOR +) +) 
       ((EXP (* 2 3)) ((EXP 2) ((NUMBER 2) ((DIGIT 2) 2))) ((OPERATOR *) *) 
        ((EXP 3) ((NUMBER 3) ((DIGIT 3) 3)))))))
   ((chart-parses '(i shot the wumpus that stinks) *e2*)
    (renaming?
     *
     '(((S ((SHOT (THE $X.648 (AND (WUMPUS $X.648) (STINKS $X.648)))) I))
        ((NP I) ((PRONOUN I) I))
        ((VP (SHOT (THE $X.648 (AND (WUMPUS $X.648) (STINKS $X.648)))))
         ((VP SHOT) ((VERB SHOT) SHOT))
         ((NP (THE $X.648 (AND (WUMPUS $X.648) (STINKS $X.648))))
          ((NP (THE $X.655 (WUMPUS $X.655))) ((ARTICLE THE) THE)
           ((NOUN WUMPUS) WUMPUS))
          ((RELCLAUSE STINKS) (THAT THAT)
           ((VP STINKS) ((VERB STINKS) STINKS)))))))))
   ((meanings '(i shoot the wumpus that stinks and i grab the gold) *e2*)
    (renaming?
     *
     '((AND ((SHOOT (THE $X.746 (AND (WUMPUS $X.746) (STINKS $X.746)))) I)
            ((GRAB (THE $X.851 (GOLD $X.851))) I)))))

   "Probabilistic parsing with the CYK algorithm (Figure 23.5)."
   ((multiple-value-list (cyk-best-parse '(the robot is good) *e-prob-chomsky*))
    (approximately-equal * '((S (NP (Article the) (Noun robot))
                                (VP (Verb is) (Adjective good)))
                             0.015)
                         1e-6))
   ((cyk-best-parse '(robot the is good) *e-prob-chomsky*) 'nil)
   ((subspans 3) '((0 0 1) (1 1 2) (0 0 2) (0 1 2)))
   "The inside algorithm (Section 23.3): a sentence with one parse tree has"
   "the probability of CYK-PARSE; a grammar not in CNF is converted first,"
   "and the sentence he is has the only parse S -> NP VP, NP -> Pronoun,"
   "VP -> Verb."
   ((inside-probability '(the robot is good) *e-prob-chomsky*)
    (and (approximately-equal * (nth-value 1 (cyk-best-parse '(the robot is good)
                                                             *e-prob-chomsky*))
                              1e-6)
         (approximately-equal * (* 1 (* 0.6 0.5 0.4) (* 0.5 0.5 0.5)) 1e-6)))
   ((inside-probability '(he is) *e-prob*)
    (approximately-equal (/ * (* 0.6 (* 0.2 0.3) (* 0.3 0.5))) 1 1e-4))
   "The PP attaches to the VP or to the NP: the probability is the sum of"
   "the two trees; a sentence that the grammar does not generate has 0."
   ((inside-probability '(he is the robot in the fence) *e-prob*)
    (let* ((he (* 0.2 0.3)) (is (* 0.3 0.5)) (the-robot (* 0.15 0.5 0.4))
           (pp (* 1 0.3 (* 0.15 0.5 0.2)))
           (vp-attachment (* 0.15 (* 0.2 is the-robot) pp))
           (np-attachment (* 0.2 is (* 0.15 the-robot pp))))
      (approximately-equal (/ * (* 0.6 he (+ vp-attachment np-attachment))) 1 1e-4)))
   ((inside-probability '(is he) *e-prob*) (zerop *))
   "The treebank tree of Figure 23.8: its words, and the antecedents of its traces."
   ((format nil "~{~A~^ ~}" (tree-words *sentence-tree*))
    "Her eyes were glazed as if she did n't hear or even see him .")
   ((tree-traces *sentence-tree*) '((1 "him") (2 "Her" "eyes")))
   "N-gram models of a small text, and segmentation of a text without spaces."
   ((setq corpus-words (text-words *small-corpus*)))
   ((length corpus-words) 77)
   ((first (ngram-top (make-ngram-model 1 corpus-words) 1)) '(8 "a"))
   ((first (ngram-top (make-ngram-model 2 corpus-words) 1)) '(3 "of" "the"))
   ((ngram-conditional-probability (make-ngram-model 2 corpus-words) '("it") "is") 1)
   ((length (ngram-samples (make-ngram-model 2 corpus-words) 10)) 10)
   ((viterbi-segment "itiseasytoreadwordswithoutspaces" (make-ngram-model 1 corpus-words))
    '("it" "is" "easy" "to" "read" "words" "without" "spaces"))
   "Information retrieval on five short Unix manual pages."
   ((setq unix-consultant (make-ir-system "how do i the a of")))
   ((dolist (page *unix-manual-pages*)
      (index-document unix-consultant (first page) (second page))))
   ((mapcar #'(lambda (result) (ir-document-url unix-consultant (cdr result)))
            (ir-query unix-consultant "how do I remove a file"))
    '("rm" "cp"))
   ((mapcar #'(lambda (result) (ir-document-url unix-consultant (cdr result)))
            (ir-query unix-consultant "count the lines of a file"))
    '("grep" "wc"))
   ((ir-query unix-consultant "delete") 'nil)
   "Hubs and authorities (HITS) for the query 'inherit': D has the most"
   "inlinks, and E the most outlinks."
   ((setq web (make-web *web-pages*)))
   ((mapcar #'page-address (relevant-pages "his dad" web)) '("A" "C" "E"))
   ((mapcar #'page-address (expand-pages (relevant-pages "his dad" web) web))
    '("A" "B" "C" "D" "E" "F"))
   ((hits "inherit" web)
    (and (equal (page-address (the-biggest #'page-authority *)) "D")
         (equal (page-address (the-biggest #'page-hub *)) "E")))

   "The chart (Figure 23.4) of a sentence of E0 has one complete S edge"
   "spanning it, and a non-sentence has none."
   ((setq chart (chart-parse '(I smell a stench) *E0*)))
   ((let ((*grammar* *E0*)) (mapcar #'edge->tree (spanning-edges chart)))
    '((S (NP (PRONOUN I))
         (VP (VP (VERB SMELL)) (NP (ARTICLE A) (NOUN STENCH))))))
   ((let ((*grammar* *E0*)) (spanning-edges (chart-parse '(smell I) *E0*))) 'nil)
   "The CYK table of 'the robot is good': the best NP spans words 0..1"
   "with probability 0.6 x 0.5 x 0.4, and the S the whole sentence."
   ((multiple-value-list (cyk-parse '(the robot is good) *e-prob-chomsky*))
    (destructuring-bind (tt p) *
      (and (equal (gethash '(NP 0 1) tt) '(NP (Article the) (Noun robot)))
           (approximately-equal (gethash '(NP 0 1) p) 0.12 1e-6)
           (approximately-equal (gethash '(VP 2 3) p) 0.125 1e-6)
           (approximately-equal (gethash '(S 0 3) p) 0.015 1e-6)
           (null (gethash '(S 0 1) tt)))))
   "A probabilistic grammar: the lexical rules of a word, and a new grammar."
   ((pcfg-lexical-rules *e-prob-chomsky* 'robot) '((Noun . 0.4)))
   ((pcfg-p (make-pcfg :lexicon '((A x 1.0)) :rules nil)) *)
   ((multiple-value-list
     (cyk-best-parse '(x y) (make-pcfg :lexicon '((A x 1) (B y 1/2) (B x 1/2))
                                       :rules '((S A B 1/2) (S B B 1/2)))))
    '((S (A x) (B y)) 1/4))
   "Parsing as search: bottom-up A* and beam search with the E0 grammar."
   ((astar-search-parsing '(I smell a stench) *E0*)
    (and (equal (first *) '((I smell a stench)))
         (equal (car (last *)) '(nil S))))
   ((astar-search-parsing '(smell I) *E0*) 'nil)
   ((beam-search-parsing '(the wumpus is in 2 2) *E0*)
    (and (equal (first *) '((the wumpus is in 2 2)))
         (equal (car (last *)) '(nil S))))
   ((beam-search-parsing '(smell I) *E0*) 'nil)
   "A character n-gram model: each word is preceded by a space."
   ((setq char-model (make-ngram-char-model 2 '("the" "then"))))
   ((ngram-model-total char-model) 7)
   ((ngram-probability char-model (list #\t #\h)) 2/7)
   ((ngram-conditional-probability char-model (list #\h) #\e) 1)
   ((ngram-probability char-model (list #\Space #\t)) 2/7)
   "Decoding ciphers with the letter bigrams of Flatland (from aima-data)."
   ((setq flatland (make-bigram-letter-model (read-aima-data-text "EN-text/flatland.txt"))))
   ((shift-encode "abc z" 1) "bcd a")
   ((rot13 (rot13 "Hello")) "Hello")
   ((shift-decode (shift-encode "The quick brown fox jumps over the lazy dog" 7) flatland)
    "The quick brown fox jumps over the lazy dog")
   ((setq plaintext (canonical-text "It is a truth universally acknowledged, that a single
man in possession of a good fortune, must be in want of a wife. However little known
the feelings or views of such a man may be on his first entering a neighbourhood,
this truth is so well fixed in the minds of the surrounding families, that he is
considered the rightful property of some one or other of their daughters.")))
   ((permutation-decode (substitute-letters plaintext "gqxobfvkjnzmdiwuacyptlersh") flatland)
    (> (/ (count t (map 'list #'char= * plaintext)) (length plaintext)) 0.95))
      "Edge cases: an empty text is segmented into no words, with probability"
   "1; a text of unknown letters has probability 0 but is still covered."
   ((multiple-value-list (viterbi-segment "" (make-ngram-model 1 corpus-words))) '(nil 1))
   ((multiple-value-list (viterbi-segment "qqq" (make-ngram-model 1 corpus-words)))
    (destructuring-bind (words p) *
      (and (zerop p) (string= (apply #'concatenate 'string words) "qqq"))))
   "An n-gram model of fewer than n words counts nothing; an unseen prefix"
   "has no successors."
   ((ngram-model-total (make-ngram-model 3 '("a" "b"))) 0)
   ((ngram-probability (make-ngram-model 3 '("a" "b")) '("a" "b" "c")) 0)
   ((ngram-conditional-probability (make-ngram-model 2 corpus-words) '("zebra") "is") 0)
   ((ngram-model-total (make-ngram-char-model 2 nil)) 0)
   "The empty sentence has no parse; an unknown word takes the categories"
   "for unknown words."
   ((chart-parses nil *E0*) nil)
   ((chart-parses '(I smell a zorp) *E0*)
    (and * (every #'(lambda (tree) (equal (car (last (car (last (car (last tree))))))
                                          '(NOUN ZORP)))
                  *)))
   "CYK: a single word is no sentence of this grammar, and an unknown word"
   "has no lexical rules."
   ((multiple-value-list (cyk-best-parse '(robot) *e-prob-chomsky*)) '(nil 0))
   ((pcfg-lexical-rules *e-prob-chomsky* 'zorp) nil)
   "A query of stopwords only finds nothing."
   ((ir-query unix-consultant "the a of") nil)
   "Ciphers: shifting by 0 or 26 is the identity; the canonical empty text."
   ((shift-encode "abc z" 0) "abc z")
   ((shift-encode "abc z" 26) "abc z")
   ((canonical-text "  ,;  ") "")

   "Chomsky Normal Form: a PCFG with unit and longer rules becomes binary,"
   "the probabilities of each symbol still sum to 1, and a sentence keeps"
   "its probability: S -> NP VP [1], NP -> you [2/5], VP -> is [1/2 1/2]."
   ((setq cnf-pcfg
	  (pcfg->cnf (make-pcfg
		      :rules '((S NP VP 1) (NP Pronoun 2/5) (NP Article Noun 3/5)
			       (VP Verb 1/2) (VP Verb NP 1/2))
		      :lexicon '((Pronoun you 1) (Article the 1) (Noun wumpus 1)
				 (Verb is 1/2) (Verb sees 1/2))))))
   ((every #'(lambda (r) (= (length r) 4)) (pcfg-rules cnf-pcfg)) t)
   ((some #'(lambda (r) (member 'S (subseq r 1 3))) (pcfg-rules cnf-pcfg)) nil)
   ((every #'(lambda (x)
	       (= 1 (+ (loop for r in (pcfg-rules cnf-pcfg)
			     when (eq (first r) x) sum (fourth r))
		       (loop for l in (pcfg-lexicon cnf-pcfg)
			     when (eq (first l) x) sum (third l)))))
	   (remove-duplicates (append (mapcar #'first (pcfg-rules cnf-pcfg))
				      (mapcar #'first (pcfg-lexicon cnf-pcfg)))))
    t)
   ((third (find-if #'(lambda (l) (and (eq (first l) 'NP) (eq (second l) 'you)))
		    (pcfg-lexicon cnf-pcfg)))
    (= * (* 2/5 1)))
   ((nth-value 1 (cyk-best-parse '(you is) cnf-pcfg)) (= * (* 1 2/5 1/2 1/2)))
   ((nth-value 1 (cyk-best-parse '(you sees the wumpus) cnf-pcfg))
    (= * (* 1 2/5 1/2 1/2 3/5)))
   "A word inside a longer right-hand side gets a symbol of its own, and"
   "*GRAMMAR* is left as it is."
   ((setq cnf-before *grammar*
	  cnf-likes (cnf-grammar (let ((*grammar* *grammar*))
				   (grammar :lexicon '((NP -> John Mary))
					    :rules '((S -> NP likes NP)))))))
   ((eq *grammar* cnf-before) t)
   ((every #'(lambda (r) (= (length (rule-rhs r)) 2)) (grammar-rules cnf-likes)) t)
   ((categories-for 'likes cnf-likes) (= (length *) 1))
   ((chart-parses '(John likes Mary) cnf-likes) *)
   ((chart-parses '(John Mary) cnf-likes) nil)
   "A cycle of unit rules has no CNF form with the same probabilities."
   ((handler-case (pcfg->cnf (make-pcfg :rules '((S A 1) (A B 1/2) (B A 1))
					:lexicon '((A x 1/2))))
      (error () :error))
    :error)
   "Edge cases: CYK on no words, on an unknown word, and with a lexical rule"
   "of probability 0 has no parse."
   ((multiple-value-list (cyk-best-parse nil *e-prob-chomsky*)) '(nil 0))
   ((multiple-value-list (cyk-best-parse '(zorp is good) *e-prob-chomsky*)) '(nil 0))
   ((multiple-value-list
     (cyk-best-parse '(x) (make-pcfg :lexicon '((S x 0) (S y 1)) :rules nil)))
    '(nil 0))
   "A tree of one word, and no tree; HITS with no relevant page returns no"
   "page, and with one page that page."
   ((tree-words '(S "word")) '("word"))
   ((list (tree-words nil) (tree-traces '(S "word"))) '(nil nil))
   ((hits "zzzunknown" web) nil)
   ((mapcar #'page-address (hits "inherit" (make-web (list (first *web-pages*)))))
    '("A"))
   "A one-word text is that word; models of no word count nothing; a model of"
   "one character, and an unseen pair of characters."
   ((multiple-value-list (viterbi-segment "it" (make-ngram-model 1 corpus-words)))
    '(("it") 2/77))
   ((list (ngram-model-total (make-ngram-model 1 nil))
	  (ngram-probability (make-ngram-model 1 nil) '("a")))
    '(0 0))
   ((ngram-probability (make-ngram-char-model 2 '("a")) (list #\Space #\a)) 1)
   ((ngram-probability (make-ngram-char-model 2 '("a")) (list #\z #\q)) 0)
   "An unknown word takes the open classes of the grammar, here Noun after"
   "the article; a grammar without the categories for unknown words parses"
   "no sentence with an unknown word, as in the book; a grammar with no"
   "rules parses nothing; a one-word sentence of a one-rule grammar has one"
   "parse, also by search, while no words have none."
   ((let ((g (copy-grammar *E0*)))
      (setf (grammar-unknown-word-cats g) nil)
      (chart-parses '(I smell a zorp) g))
    nil)
   ((chart-parses '(I smell a zorp) *E0*)
    '((S (NP (PRONOUN I)) (VP (VP (VERB SMELL)) (NP (ARTICLE A) (NOUN ZORP))))))
   ((setq run-grammar (let ((*grammar* *grammar*))
			(grammar :lexicon '((Verb -> run)) :rules '((S -> Verb))))))
   ((chart-parses '(run) (let ((*grammar* *grammar*))
			   (grammar :lexicon '((Verb -> run)) :rules nil)))
    nil)
   ((length (chart-parses '(run) run-grammar)) 1)
   ((astar-search-parsing '(run) run-grammar) (equal (car (last *)) '(nil S)))
   ((list (astar-search-parsing nil *E0*) (beam-search-parsing nil *E0*)) '(nil nil))
   "No result is asked for; the empty text is its own encoding and decoding,"
   "and a one-letter text decodes to the most frequent letter."
   ((ir-query unix-consultant "remove a file" 0) nil)
   ((list (shift-encode "" 3) (shift-decode "" (make-bigram-letter-model "the cat")))
    '("" ""))
   ((permutation-decode "" (make-bigram-letter-model "the cat")) "")
   ((permutation-decode "a" (make-bigram-letter-model "the cat")) "t")
   )
