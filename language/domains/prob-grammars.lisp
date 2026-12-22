;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/domains/prob-grammars.lisp

;;;; Probabilistic Grammars, in Chomsky Normal Form and not, and a Treebank Tree

(defparameter *e-prob-chomsky*
  (make-pcfg
   :rules '((S NP VP 1.0)
            (NP Article Noun 0.6) (NP Adjective Noun 0.4)
            (VP Verb NP 0.5) (VP Verb Adjective 0.5))
   :lexicon '((Article the 0.5) (Article a 0.25) (Article an 0.25)
              (Noun robot 0.4) (Noun sheep 0.4) (Noun fence 0.2)
              (Adjective good 0.5) (Adjective new 0.2) (Adjective sad 0.3)
              (Verb is 0.5) (Verb say 0.3) (Verb are 0.2)))
  "A small probabilistic grammar in Chomsky Normal Form for the CYK parser.")

(defparameter *e-prob*
  (make-pcfg
   :rules '((S NP VP 0.6) (S S Conjunction S 0.4)
            (NP Pronoun 0.2) (NP Name 0.05) (NP Noun 0.2) (NP Article Noun 0.15)
            (NP Article Adjs Noun 0.1) (NP Digit 0.05) (NP NP PP 0.15)
            (NP NP RelClause 0.1)
            (VP Verb 0.3) (VP VP NP 0.2) (VP VP Adjective 0.25) (VP VP PP 0.15)
            (VP VP Adverb 0.1)
            (Adjs Adjective 0.5) (Adjs Adjective Adjs 0.5)
            (PP Preposition NP 1.0)
            (RelClause RelPro VP 1.0))
   :lexicon '((Verb is 0.5) (Verb say 0.3) (Verb are 0.2)
              (Noun robot 0.4) (Noun sheep 0.4) (Noun fence 0.2)
              (Adjective good 0.5) (Adjective new 0.2) (Adjective sad 0.3)
              (Adverb here 0.6) (Adverb lightly 0.1) (Adverb now 0.3)
              (Pronoun me 0.3) (Pronoun you 0.4) (Pronoun he 0.3)
              (RelPro that 0.5) (RelPro who 0.3) (RelPro which 0.2)
              (Name john 0.4) (Name mary 0.4) (Name peter 0.2)
              (Article the 0.5) (Article a 0.25) (Article an 0.25)
              (Preposition to 0.4) (Preposition in 0.3) (Preposition at 0.3)
              (Conjunction and 0.5) (Conjunction or 0.2) (Conjunction but 0.3)
              (Digit |0| 0.35) (Digit |1| 0.35) (Digit |2| 0.3)))
  "The probabilistic grammar E_Prob of aima-python, not in Chomsky Normal
  Form, with the rules (X Y ... p) that PCFG->CNF converts.")

(defparameter *sentence-tree*
  '(S (NP-2 "Her" "eyes")
      (VP "were"
          (VP "glazed"
              (NP "*-2")
              (SBAR-ADV "as" "if"
                        (S (NP "she")
                           (VP "did" "n't"
                               (VP (VP "hear" (NP "*-1"))
                                   "or"
                                   (VP (ADVP "even") "see" (NP "*-1"))
                                   (NP-1 "him")))))))
      ".")
  "The annotated tree of Figure 23.8, from the Penn Treebank.")
