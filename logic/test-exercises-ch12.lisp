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

;;;; Helpers for the values of the community answers

(defun ch12-longest-game ()
  "Over every order of play and every deal, the latest turn at which some
  player knows his hand, the others having said they do not."
  (let ((longest 0))
    (dolist (order '((0 1 2) (0 2 1) (1 0 2) (1 2 0) (2 0 1) (2 1 0)) longest)
      (dolist (deal (ch12-deals))
	(let ((worlds (ch12-deals)) (turn 0))
	  (loop until (ch12-knows-p (nth (mod turn 3) order) deal worlds)
		do (setf worlds (ch12-announce-dont-know (nth (mod turn 3) order)
							 worlds))
		   (incf turn))
	  (setf longest (max longest (+ turn 1))))))))

;;; Exercise 12.15: intervals as pairs of dates written yyyymmdd.

(defparameter *ch12-intervals*
  '((LK 19170529 19631122) (IK 19170529 19190529) (PK 19610120 19631122)
    (LJ 19080827 19730122) (PJ 19631122 19690120) (LO 19610804 20261201)))

(defun ch12-allen-relation (i j)
  "The relation of Allen's interval algebra from I to J, by their dates."
  (destructuring-bind (bi ei) (rest (assoc i *ch12-intervals*))
    (destructuring-bind (bj ej) (rest (assoc j *ch12-intervals*))
      (cond ((< ei bj) 'Before)
	    ((= ei bj) 'Meet)
	    ((and (= bi bj) (= ei ej)) 'Equals)
	    ((and (= bi bj) (< ei ej)) 'Starts)
	    ((and (= ei ej) (> bi bj)) 'Finishes)
	    ((and (< bj bi) (< ei ej)) 'During)
	    ((< bi bj ei ej) 'Overlap)))))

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
  "As in the community answer: the roads out of Arad, a path the query"
  "returns, and a range of 1000 miles"
  ((third (assoc 'Arad *romania-map*))
   (null (set-exclusive-or * '((Zerind . 75) (Sibiu . 140) (Timisoara . 118))
			   :test #'equal)))
  ((ask (ch12-route-kb) '(Path Arad Bucharest
			  (Cons Arad (Cons Sibiu (Cons Fagaras (Cons Bucharest Empty))))
			  (S (S (S Zero)))))
   t)
  ((list (/ 20 0.02d0) (+ 140 80 97 101)) (and (= (first *) 1000) (>= 1000 (second *))))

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
  "As in the community answer: 19 deals, and in every order of play"
  "someone knows his hand at the latest on the 5th turn"
  ((length (ch12-deals)) 19)
  ((ch12-longest-game) 5)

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
  "As in the community answer: only the first computer, and a modifier may"
  "be a bare attribute"
  ((multiple-value-list (ch12-parse-description "computer with CPU"))
   '("computer" (("CPU" nil nil))))

  ;; 12-Knowledge-Representation/ex_15
  "ch12-ex15: as in the community answer, Allen's relations between the six"
  "intervals, from their dates"
  ((mapcar #'(lambda (r) (ch12-allen-relation (second r) (third r)))
	   '((Starts IK LK) (Finishes PK LK) (During LK LJ) (Meet LK PJ)
	     (Overlap LK LO) (Before IK PK) (During IK LJ) (Before IK PJ)
	     (Before IK LO) (During PK LJ) (Meet PK PJ) (Overlap PK LO)
	     (During PJ LJ) (Overlap LJ LO) (During PJ LO)))
   '(Starts Finishes During Meet Overlap Before During Before Before During
     Meet Overlap During Overlap During))

  ;; 12-Knowledge-Representation/ex_28
  "ch12-ex28: as in the community answer, compatibility through interfaces,"
  "conflicts and replacements"
  ((setq ch12-shop (make-horn-kb)))
  ((progn
     (dolist (s '((=> (and (Accepts $x $k $i) (Provides $y $k $i)) (Compatible $y $x))
		  (=> (and (InOrder $o $x) (InOrder $o $y) (Accepts $x $k $j)
			   (Provides $y $k $i) (Different $i $j))
		      (Conflict $o $y $x))
		  (=> (and (Conflict $o $y $x) (Provides $y $k $i) (Accepts $x $k $j)
			   (Provides $z $k $j))
		      (Replacement $o $y $z))
		  (Accepts CamA Battery BT40) (Accepts CamA Card SD)
		  (Accepts CamB Battery BT60) (Accepts CamB Card CFexpress)
		  (Provides Bat1 Battery BT40) (Provides Bat2 Battery BT60)
		  (Provides Card1 Card SD) (Provides Card2 Card CFexpress)
		  (Different BT40 BT60) (Different BT60 BT40) (Different SD CFexpress)
		  (Different CFexpress SD) (InOrder O1 CamA) (InOrder O1 Bat2)))
       (tell ch12-shop s))
     (mapcar #'(lambda (query)
		 (remove-duplicates (ask-patterns ch12-shop (first query) (second query))))
	     '(((Compatible $y CamA) $y) ((Conflict O1 $y $x) $y)
	       ((Replacement O1 Bat2 $z) $z))))
   (every #'(lambda (found expected) (null (set-exclusive-or found expected)))
	  * '((Bat1 Card1) (Bat2) (Bat1))))
  )

