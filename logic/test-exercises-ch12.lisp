;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/test-exercises-ch12.lisp

;;;; Tests of the exercises of chapter 12

;;;; Routes on the Romania map as definite clauses (exercise 12.16).
;;;; Path(x, y, p, n): p is a list of at most n roads from x to y, with n in
;;;; successor notation, so backward chaining stays bounded.

(defun ch12-route-kb ()
  (let ((kb (make-horn-kb)))
    (dolist (entry *romania-map*)
      (dolist (neighbor (third entry))
	(tell kb (list 'Road (first entry) (car neighbor)))))
    (tell kb '(Path $x $x (Cons $x Empty) $n))
    (tell kb '(=> (and (Road $x $y) (Path $y $z $p $n))
		  (Path $x $z (Cons $x $p) (S $n))))
    kb))

(defun ch12-cons->list (term)
  "The cities of a (Cons city (Cons ... Empty)) term."
  (if (eq term 'Empty)
      nil
    (cons (second term) (ch12-cons->list (third term)))))

(defun ch12-road-length (a b)
  (cdr (assoc b (third (assoc a *romania-map*)))))

;;;; Possible worlds of the cards game (exercise 12.22).  Each of the three
;;;; players holds two of four aces and four kings; a deal is a list of
;;;; three hands, and a player sees every hand but their own.

(defparameter *ch12-hands* '("AA" "AK" "KK"))

(defun ch12-deals ()
  (let ((deals nil))
    (dolist (a *ch12-hands*)
      (dolist (b *ch12-hands*)
	(dolist (c *ch12-hands*)
	  (let ((d (list a b c)))
	    (when (and (<= (count #\A (apply #'concatenate 'string d)) 4)
		       (<= (count #\K (apply #'concatenate 'string d)) 4))
	      (push d deals))))))
    (nreverse deals)))

(defun ch12-knows-p (player deal worlds)
  "Does PLAYER know their own hand in DEAL, among the possible WORLDS?"
  (let ((same-view (remove-if-not
		    #'(lambda (w)
			(loop for i below 3
			      always (or (= i player)
					 (equal (nth i w) (nth i deal)))))
		    worlds)))
    (= 1 (length (remove-duplicates (mapcar #'(lambda (w) (nth player w))
					    same-view)
				    :test #'equal)))))

(defun ch12-announce-dont-know (player worlds)
  (remove-if #'(lambda (w) (ch12-knows-p player w worlds)) worlds))

(defun ch12-truthful-then (turns deal)
  "Whether every 'I don't know' of TURNS is truthful in DEAL, and the worlds
  left after them."
  (let ((worlds (ch12-deals)) (truthful t))
    (dolist (player turns (values truthful worlds))
      (setf truthful (and truthful (not (ch12-knows-p player deal worlds)))
	    worlds (ch12-announce-dont-know player worlds)))))

(defun ch12-game-consistent-p (turns hands)
  "For every deal that starts with HANDS, the announcements of TURNS are
  truthful exactly when Carlos holds AK, and then Carlos knows his hand."
  (every #'(lambda (deal)
	     (multiple-value-bind (truthful worlds)
		 (ch12-truthful-then turns deal)
	       (and (eq truthful (equal (third deal) "AK"))
		    (or (not truthful) (ch12-knows-p 2 deal worlds)))))
	 (remove-if-not #'(lambda (d) (equal (subseq d 0 2) hands))
			(ch12-deals))))

;;;; A product-description grammar (exercise 12.29):
;;;; Description -> Category [Connector Modifier]*,
;;;; Modifier -> Attribute [Op Value].

(defun ch12-tokens (text)
  "Words, operators, commas and values such as 2.5 GHz or $500."
  (let ((tokens nil) (i 0) (n (length text)))
    (flet ((run (pred)
	     (let ((start i))
	       (loop while (and (< i n) (funcall pred (char text i)))
		     do (incf i))
	       (subseq text start i))))
      (loop while (< i n)
	    do (let ((c (char text i)))
		 (cond ((char= c #\Space) (incf i))
		       ((find c "=<>,") (push (string c) tokens) (incf i))
		       ((or (char= c #\$) (digit-char-p c))
			(when (char= c #\$) (incf i))
			(let ((number (run #'(lambda (x) (or (digit-char-p x)
							     (char= x #\.))))))
			  ;; a unit right after the value belongs to it
			  (let ((save i))
			    (run #'(lambda (x) (char= x #\Space)))
			    (let ((unit (run #'alpha-char-p)))
			      (unless (member unit '("GHz" "GB") :test #'string=)
				(setf i save))))
			  (push (list :value (read-from-string number)) tokens)))
		       ((alpha-char-p c) (push (run #'alpha-char-p) tokens))
		       (t (incf i))))))
    (nreverse tokens)))

(defun ch12-parse-description (text)
  "The category and the list of (attribute op value) modifiers."
  (let* ((tokens (ch12-tokens text))
	 (category (first tokens))
	 (rest (rest tokens))
	 (modifiers nil))
    (loop while rest
	  do (let ((connector (pop rest)) (attribute (pop rest)))
	       (assert (member connector '("with" "and" ",") :test #'equal))
	       (if (and rest (member (first rest) '("=" ">" "<") :test #'equal))
		   (let ((op (pop rest)) (value (second (pop rest))))
		     (push (list attribute op value) modifiers))
		 (push (list attribute nil nil) modifiers))))
    (values category (nreverse modifiers))))

(defun ch12-matches-p (product modifiers)
  "Does PRODUCT, an alist from attribute names to numbers, meet MODIFIERS?"
  (every #'(lambda (m)
	     (destructuring-bind (attribute op value) m
	       (let ((entry (assoc attribute product :test #'string=)))
		 (and entry
		      (or (null op)
			  (funcall (cond ((string= op "=") #'=)
					 ((string= op ">") #'>)
					 (t #'<))
				   (cdr entry) value))))))
	 modifiers))

(defparameter *ch12-offers*
  '((("CPU" . 3.0) ("price" . 450))
    (("CPU" . 2.0) ("price" . 300))
    (("CPU" . 3.2) ("price" . 700))))

(deftest exercises-ch12
  "Test the exercises of chapter 12"

  ;; 12-Knowledge-Representation/ex_16
  "ch12-ex16: a route from Arad to Bucharest of at most 3 roads, by backward"
  "chaining, along real roads and within a 20-gallon tank at 0.02 per mile"
  ((setq ch12-route
	 (ch12-cons->list
	  (ask-pattern (ch12-route-kb)
		       '(Path Arad Bucharest $p (S (S (S Zero))))
		       '$p))))
  ((first ch12-route) 'Arad)
  ((car (last ch12-route)) 'Bucharest)
  ((every #'ch12-road-length ch12-route (rest ch12-route)) *)
  ((* 0.02 (loop for (a b) on ch12-route while b
		 sum (ch12-road-length a b)))
   (<= * 20))
  "No route of a single road:"
  ((ask-pattern (ch12-route-kb) '(Path Arad Bucharest $p (S Zero)) '$p) nil)

  ;; 12-Knowledge-Representation/ex_22
  "ch12-ex22: possible worlds tell what Carlos can truthfully announce"
  "Game 1: after Alice and Bob do not know, Carlos knows he holds AK"
  ((multiple-value-bind (truthful worlds)
       (ch12-truthful-then '(0 1) '("AA" "KK" "AK"))
     (list truthful (ch12-knows-p 2 '("AA" "KK" "AK") worlds)
	   (remove-duplicates
	    (mapcar #'third
		    (remove-if-not #'(lambda (w) (equal (subseq w 0 2)
							'("AA" "KK")))
				   worlds))
	    :test #'equal)))
   '(t t ("AK")))
  "and with AA or KK, Alice or Bob would have known:"
  ((every #'(lambda (wrong)
	      (let ((deal (list "AA" "KK" wrong)) (worlds (ch12-deals)))
		(or (ch12-knows-p 0 deal worlds)
		    (ch12-knows-p 1 deal (ch12-announce-dont-know 0 worlds)))))
	  '("AA" "KK"))
   t)
  "Game 2: Carlos, Alice and Bob do not know; Alice KK, Bob AK"
  ((ch12-game-consistent-p '(2 0 1) '("KK" "AK")) t)
  "Game 3: Alice, Carlos, Bob and Alice again do not know; both hold AK"
  ((ch12-game-consistent-p '(0 2 1 0) '("AK" "AK")) t)

  ;; 12-Knowledge-Representation/ex_29
  "ch12-ex29: parse a product description and select the offers"
  ((multiple-value-list
    (ch12-parse-description "computer with CPU > 2.5 GHz and price < $500"))
   '("computer" (("CPU" ">" 2.5) ("price" "<" 500))))
  ((remove-if-not #'(lambda (o)
		      (ch12-matches-p
		       o (second (multiple-value-list
				  (ch12-parse-description
				   "computer with CPU > 2.5 GHz and price < $500")))))
		  *ch12-offers*)
   (equal * (list (first *ch12-offers*))))
  ((multiple-value-list (ch12-parse-description "laptop with webcam, RAM = 16 GB"))
   '("laptop" (("webcam" nil nil) ("RAM" "=" 16))))
  )
