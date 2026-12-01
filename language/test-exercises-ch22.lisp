;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/test-exercises-ch22.lisp

;;;; Tests of the exercises of chapter 22

(defun ch22-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed)

(defun ch22-words (name &optional (n nil))
  "The words of the aima-data text NAME, the first N of them if given."
  (let ((words (text-words (read-aima-data-text name))))
    (if n (subseq words 0 (min n (length words))) words)))

(defun ch22-log-perplexity (n words)
  "The log perplexity, per word, of WORDS under the n-gram model trained on
  them: the first words are scored by the lower-order models."
  (let ((models (loop for k from 1 to n collect (make-ngram-model k words))))
    (/ (- (loop for i from 0 below (length words)
		sum (let* ((k (min (+ i 1) n))
			   (model (nth (- k 1) models)))
		      (log (if (= k 1)
			       (ngram-probability model (list (nth i words)))
			     (ngram-conditional-probability
			      model (subseq words (- i (- k 1)) i) (nth i words)))))))
       (length words))))

(defun ch22-text-log-probability (model text)
  "The bigram log probability of TEXT per character."
  (let ((canonical (canonical-text text)))
    (/ (bigram-log-probability model canonical) (length canonical))))

(defun ch22-least-squares-error (w0 w1 xs ys)
  (loop for x in xs for y in ys sum (square (- y (+ w0 (* w1 x))))))

;;; A small spam and ham corpus for naive Bayes (exercise 22.5): each message
;;; is a list of words, and its examples have one Boolean attribute per word
;;; of the vocabulary.

(defparameter *ch22-spam*
  '((win money now) (cheap money offer) (win a free prize now) (free offer click now)
    (cheap prize win) (click for free money) (limited offer win cash) (cash prize click)))

(defparameter *ch22-ham*
  '((meeting at noon tomorrow) (lunch with the team) (project report attached)
    (see you at the meeting) (notes from the project meeting) (the report is ready)
    (team lunch at noon) (call me about the report) (agenda for tomorrow)
    (draft of the project notes)))

(defparameter *ch22-vocabulary*
  (remove-duplicates (apply #'append (append *ch22-spam* *ch22-ham*))))

(defun ch22-message-example (message class)
  (cons (cons 'class class)
	(mapcar #'(lambda (w) (cons w (if (member w message) 1 0))) *ch22-vocabulary*)))

;;;; Helpers for the values of the community answers

(defun ch22-zipf-values ()
  "For the words of Pride and Prejudice: the total, the distinct words and
  those seen once, the five largest counts, the least-squares alpha of f =
  alpha / rank over all ranks and over the ranks 10 to 1000, the extreme
  ratios f / (alpha / rank) over these ranks, and the slope of log f
  against log rank there."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (w (ch22-words "EN-text/pride.txt")) (incf (gethash w table 0)))
    (let* ((counts (sort (loop for c being the hash-values of table collect c) #'>))
	   (n (length counts))
	   (alpha (exp (/ (loop for f in counts for r from 1 sum (+ (log (float f 1d0)) (log (float r 1d0)))) n)))
	   (middle (subseq counts 9 1000))
	   (ranks (loop for r from 10 to 1000 collect r))
	   (alpha-middle (exp (/ (loop for f in middle for r in ranks sum (+ (log (float f 1d0)) (log (float r 1d0))))
				 (length middle))))
	   (ratios (loop for f in middle for r in ranks collect (/ f (/ alpha-middle r)))))
      (multiple-value-bind (w0 w1)
	  (univariate-linear-regression (mapcar #'(lambda (r) (log (float r 1d0))) ranks)
					(mapcar #'(lambda (f) (log (float f 1d0))) middle))
	(declare (ignore w0))
	(list (reduce #'+ counts) n (count 1 counts) (subseq counts 0 5)
	      (round alpha) (round alpha-middle)
	      (/ (round (* 100 (reduce #'min ratios))) 100) (/ (round (* 100 (reduce #'max ratios))) 100)
	      (/ (round (* 100 w1)) 100))))))

(deftest exercises-ch22
  "Test the exercises of chapter 22"

  ;; 22-Natural-Language-Processing/ex_1
  "ch22-ex01: n-gram counts, generated text and perplexity on Flatland"
  ((setq ch22-words (ch22-words "EN-text/flatland.txt" 3000)))
  ((loop for n from 1 to 3
	 always (let ((model (make-ngram-model n ch22-words))
		      (counted 0))
		  (maphash #'(lambda (ngram count) (declare (ignore ngram)) (incf counted count))
			   (ngram-model-counts model))
		  (= (ngram-model-total model) counted (- (length ch22-words) (- n 1)))))
   t)
  ((progn
     (ch22-seed 22)
     (loop for n from 1 to 3
	   always (subsetp (ngram-samples (make-ngram-model n ch22-words) 100) ch22-words
			   :test #'string=)))
   t)
  ((mapcar #'(lambda (n) (ch22-log-perplexity n ch22-words)) '(1 2 3))
   (and (> (first *) (second *)) (> (second *) (third *))))

  ;; 22-Natural-Language-Processing/ex_2
  "ch22-ex02: Viterbi segmentation of a URL without spaces into known words"
  ((setq ch22-text "thelongestlistofthelongeststuffatthelongestdomainnameatlonglast"
	 ch22-vocabulary (append (ch22-words "EN-text/federalist.txt")
				 (ch22-words "EN-text/flatland.txt"))
	 ch22-unigrams (make-ngram-model 1 ch22-vocabulary)))
  ((multiple-value-list (viterbi-segment ch22-text ch22-unigrams))
   (destructuring-bind (words p) *
     (and (> p 0)
	  (string= (apply #'concatenate 'string words) ch22-text)
	  (every #'(lambda (w) (> (ngram-probability ch22-unigrams (list w)) 0)) words))))

  "As in the community answer, with the unigrams of the five texts of"
  "EN-text"
  ((let ((model (make-ngram-model 1 (loop for name in '("flatland" "pride" "sense" "federalist" "zola")
					  append (ch22-words (format nil "EN-text/~A.txt" name))))))
     (mapcar #'(lambda (text) (first (multiple-value-list (viterbi-segment text model))))
	     (list ch22-text "itisatruthuniversallyacknowledged" "wheninthecourseofhumanevents"
		   "choosespain")))
   '(("the" "longest" "list" "of" "the" "longest" "stuff" "at" "the" "longest" "domain" "name"
      "at" "long" "last")
     ("it" "is" "a" "truth" "universally" "acknowledged") ("when" "in" "the" "course" "of" "human" "events")
     ("choose" "spain")))

  ;; 22-Natural-Language-Processing/ex_3
  "ch22-ex03: rank-frequency data, and the least-squares Zipf exponent"
  ((setq ch22-frequencies (mapcar #'car (ngram-top (make-ngram-model 1 ch22-words) 200))))
  ((loop for (a b) on ch22-frequencies while b always (>= a b)) t)
  ((let* ((xs (loop for r from 1 to (length ch22-frequencies) collect (log r)))
	  (ys (mapcar #'log ch22-frequencies)))
     (multiple-value-bind (w0 w1) (univariate-linear-regression xs ys)
       (let ((best (ch22-least-squares-error w0 w1 xs ys)))
	 (list w1
	       (loop for dw in '(-0.2 -0.1 0.1 0.2)
		     ;; another exponent, with its best constant
		     always (let* ((w1b (+ w1 dw))
				   (w0b (/ (loop for x in xs for y in ys sum (- y (* w1b x)))
					   (length xs))))
			      (< best (ch22-least-squares-error w0b w1b xs ys))))))))
   (and (< (first *) 0) (second *)))

  "As in the community answer, for Pride and Prejudice: the counts, alpha"
  "7638 over all ranks and 14864 over the ranks 10 to 1000, the ratios to"
  "Zipf's law between 0.79 and 1.50 there, and the slope -1.13"
  ((ch22-zipf-values)
   '(122826 6325 2425 (4330 4162 3609 3585 2228) 7638 14864 79/100 3/2 -113/100))

  ;; 22-Natural-Language-Processing/ex_4
  "ch22-ex04: letter bigrams of two authors recognize held-out text of each"
  ((let* ((austen (make-bigram-letter-model
		   (subseq (read-aima-data-text "EN-text/pride.txt") 0 200000)))
	  (federalist-text (read-aima-data-text "EN-text/federalist.txt"))
	  (federalist (make-bigram-letter-model (subseq federalist-text 0 200000)))
	  (austen-held-out (subseq (read-aima-data-text "EN-text/sense.txt") 50000 60000))
	  (federalist-held-out (subseq federalist-text 400000 410000)))
     (list (> (ch22-text-log-probability austen austen-held-out)
	      (ch22-text-log-probability federalist austen-held-out))
	   (> (ch22-text-log-probability federalist federalist-held-out)
	      (ch22-text-log-probability austen federalist-held-out))))
   '(t t))

  ;; 22-Natural-Language-Processing/ex_5
  "ch22-ex05: naive Bayes spam filtering beats the majority class"
  ((let* ((train (append (mapcar #'(lambda (m) (ch22-message-example m 'spam))
				 (subseq *ch22-spam* 0 6))
			 (mapcar #'(lambda (m) (ch22-message-example m 'ham))
				 (subseq *ch22-ham* 0 8))))
	  (test (append (mapcar #'(lambda (m) (ch22-message-example m 'spam))
				(append (subseq *ch22-spam* 6) '((free cash now))))
			(mapcar #'(lambda (m) (ch22-message-example m 'ham))
				(append (subseq *ch22-ham* 8)
					'((report for the team meeting))))))
	  (goals '((class spam ham)))
	  (h (naive-bayes-learning
	      (make-learning-problem
	       :examples train :goals goals
	       :attributes (mapcar #'(lambda (w) (list w 0 1)) *ch22-vocabulary*))))
	  (plurality (majority train (first goals))))
     (list (accuracy h #'nb-predict test goals)
	   (accuracy plurality #'(lambda (c e) (declare (ignore e)) (list c)) test goals)))
   (> (first *) (second *)))
  )
