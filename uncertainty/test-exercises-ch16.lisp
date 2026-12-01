;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch16.lisp

;;;; Tests of the exercises of chapter 16

;;; The candy network: the flavor causes both the shape and the wrapper.

(defun ch16-candy-net (p-strawberry p-round p-red p-square-anchovy p-brown-anchovy)
  "Flavor (T for strawberry) is the parent of Round and Red."
  (bayes-net `((strawberry () ,p-strawberry)
               (round (strawberry) (((t) . ,p-round)
                                    ((nil) . ,(- 1 p-square-anchovy))))
               (red (strawberry) (((t) . ,p-red)
                                  ((nil) . ,(- 1 p-brown-anchovy)))))))

(defun ch16-candy-checks (p-strawberry p-round p-red p-square-anchovy
                          p-brown-anchovy)
  "Do P(red) and P(strawberry | round, red) by ENUMERATION-ASK equal the
  sum and the Bayes ratio written out from the CPTs?"
  (let* ((bn (ch16-candy-net p-strawberry p-round p-red p-square-anchovy
                             p-brown-anchovy))
         (p-anchovy (- 1 p-strawberry))
         (p-red-anchovy (- 1 p-brown-anchovy))
         (p-round-anchovy (- 1 p-square-anchovy))
         (red (+ (* p-strawberry p-red) (* p-anchovy p-red-anchovy)))
         (joint-strawberry (* p-strawberry p-round p-red))
         (joint-anchovy (* p-anchovy p-round-anchovy p-red-anchovy)))
    (and (= (probability-of t (enumeration-ask 'red nil bn)) red)
         (= (probability-of t (enumeration-ask 'strawberry
                                               '((round . t) (red . t)) bn))
            (/ joint-strawberry (+ joint-strawberry joint-anchovy)))
         ;; given the flavor, the wrapper does not depend on the shape
         (= (probability-of t (enumeration-ask 'red '((strawberry . t) (round . t))
                                               bn))
            (probability-of t (enumeration-ask 'red '((strawberry . t)) bn))))))

;;; A small decision network, with the expected utilities written out

(defun ch16-expected-utility (dn action e)
  "Sum over the values of the single utility variable of its posterior
  given E and the ACTION, by ENUMERATION-ASK, times the utility."
  (let* ((variable (first (decision-network-utility-variables dn)))
         (posterior (enumeration-ask variable
                                     (extend-event e (decision-network-decision dn)
                                                   action)
                                     (decision-network-bn dn))))
    (loop for (value . p) in posterior
          sum (* p (funcall (decision-network-utility dn) action
                            (list (cons variable value)))))))

;;; The textbook decision: B is buying the book, M mastering the material,
;;; P passing the course.

(defparameter *ch16-book-network*
  (make-decision-network
   :bn (bayes-net '((m (b) (((buy) . 9/10) ((dont) . 7/10)))
                    (p (b m) (((buy t) . 9/10) ((buy nil) . 1/2)
                              ((dont t) . 4/5) ((dont nil) . 3/10)))))
   :decision 'b
   :actions '(buy dont)
   :utility-variables '(p)
   :utility #'(lambda (action event)
                (+ (if (eq action 'buy) -100 0)
                   (if (event-value 'p event) 2000 0)))))

(defun ch16-book-utility (action)
  "The expected utility of ACTION, summed over M and P from the CPTs."
  (let ((p-m (if (eq action 'buy) 9/10 7/10))
        (p-pass (if (eq action 'buy) '((t . 9/10) (nil . 1/2))
                  '((t . 4/5) (nil . 3/10)))))
    (+ (if (eq action 'buy) -100 0)
       (loop for m in '(t nil)
             sum (* (if m p-m (- 1 p-m))
                    (cdr (assoc m p-pass))
                    2000)))))

;;; The used car: Q is good shape, PASS the outcome of the test.

(defparameter *ch16-car-network*
  (make-decision-network
   :bn (bayes-net '((q () 7/10)
                    (pass (q) (((t) . 4/5) ((nil) . 7/20)))))
   :decision 'buy
   :actions '(buy dont)
   :utility-variables '(q)
   :utility #'(lambda (action event)
                (if (eq action 'buy)
                    (- (if (event-value 'q event) 2000 1300) 1500)
                  0))))

(defun ch16-car-utility (action q)
  (if (eq action 'buy) (- (if q 2000 1300) 1500) 0))

;;; Value of information of sets of observations: observe them one after
;;; the other, then act.

(defun ch16-value-after (variables belief actions utility)
  "The expected utility of acting after observing VARIABLES in order."
  (if (null variables)
      (max-expected-utility actions belief utility)
    (let ((variable (first variables)))
      (loop for value in (evidence-variable-values variable)
            sum (let* ((joint (mapcar #'(lambda (pair)
                                          (cons (car pair)
                                                (* (cdr pair)
                                                   (funcall (evidence-variable-likelihood
                                                             variable)
                                                            value (car pair)))))
                                      belief))
                       (p (reduce #'+ joint :key #'cdr)))
                  (if (zerop p)
                      0
                    (* p (ch16-value-after (rest variables)
                                           (normalize-distribution joint)
                                           actions utility))))))))

(defun ch16-vpi-set (variables belief actions utility)
  (- (ch16-value-after variables belief actions utility)
     (max-expected-utility actions belief utility)))

(defun ch16-random-belief (states)
  (normalize-distribution
   (mapcar #'(lambda (s) (cons s (+ 1 (random 10)))) states)))

(defun ch16-random-sensor (name states)
  "A Boolean observation with random likelihoods in each state."
  (let ((table (mapcar #'(lambda (s) (cons s (/ (random 11) 10))) states)))
    (make-evidence-variable
     :name name :values '(yes no)
     :likelihood #'(lambda (v s)
                     (let ((p (cdr (assoc s table))))
                       (if (eq v 'yes) p (- 1 p)))))))

(defun ch16-random-utility (actions states)
  (let ((table (mapcar #'(lambda (a)
                           (cons a (mapcar #'(lambda (s) (cons s (random 20)))
                                           states)))
                       actions)))
    #'(lambda (a s) (cdr (assoc s (cdr (assoc a table)))))))

;;; Two fair coins; the action is a guess of whether they are equal, so
;;; that one coin alone tells nothing and both tell everything.

(defparameter *ch16-coins* '((hh . 1/4) (ht . 1/4) (th . 1/4) (tt . 1/4)))

(defun ch16-coin-sensor (name position)
  (make-evidence-variable
   :name name :values '(#\h #\t)
   :likelihood #'(lambda (v s)
                   (if (char= v (char (string-downcase (symbol-name s)) position))
                       1 0))))

(defun ch16-coin-utility (a s)
  (if (eq a (if (member s '(hh tt)) 'same 'different)) 1 0))

;;; The airport-siting model: three sites A, B and C; the chance nodes
;;; AirTraffic, Litigation and Construction are shared, and each site has
;;; its own CPTs for the outcomes Noise and Deaths (given AirTraffic) and
;;; Cost (given Litigation and Construction), all Boolean (T = high).  The
;;; numbers are chosen by the test; PARAMS is an alist from entry names to
;;; probabilities, so that one entry at a time can be perturbed.

(defparameter *ch16-airport-params*
  '(((at) . 1/2) ((lit) . 3/10) ((con) . 2/5)
    ((a noise t) . 9/10) ((a noise nil) . 3/5)
    ((a deaths t) . 1/50) ((a deaths nil) . 1/100)
    ((a cost t t) . 1/2) ((a cost t nil) . 3/10)
    ((a cost nil t) . 2/5) ((a cost nil nil) . 1/10)
    ((b noise t) . 1/2) ((b noise nil) . 1/5)
    ((b deaths t) . 3/100) ((b deaths nil) . 1/50)
    ((b cost t t) . 7/10) ((b cost t nil) . 1/2)
    ((b cost nil t) . 3/5) ((b cost nil nil) . 3/10)
    ((c noise t) . 3/10) ((c noise nil) . 1/10)
    ((c deaths t) . 1/20) ((c deaths nil) . 3/100)
    ((c cost t t) . 9/10) ((c cost t nil) . 7/10)
    ((c cost nil t) . 4/5) ((c cost nil nil) . 1/2)))

(defparameter *ch16-airport-weights* '(10 200 40)
  "The disutility of high noise, deaths and cost.")

(defun ch16-param (params &rest key)
  (cdr (assoc key params :test #'equal)))

(defun ch16-perturb (params key delta)
  "A copy of PARAMS with the entry KEY increased by DELTA."
  (mapcar #'(lambda (entry)
              (if (equal (car entry) key)
                  (cons key (+ (cdr entry) delta))
                entry))
          params))

(defun ch16-airport-net (params site)
  (flet ((p (&rest key) (apply #'ch16-param params site key)))
    (bayes-net
     `((airtraffic () ,(ch16-param params 'at))
       (litigation () ,(ch16-param params 'lit))
       (construction () ,(ch16-param params 'con))
       (noise (airtraffic) (((t) . ,(p 'noise t)) ((nil) . ,(p 'noise nil))))
       (deaths (airtraffic) (((t) . ,(p 'deaths t)) ((nil) . ,(p 'deaths nil))))
       (cost (litigation construction)
             (((t t) . ,(p 'cost t t)) ((t nil) . ,(p 'cost t nil))
              ((nil t) . ,(p 'cost nil t)) ((nil nil) . ,(p 'cost nil nil))))))))

(defun ch16-joint (variables e bn)
  "The joint posterior of VARIABLES given E, as a list of (event . p),
  by the chain rule over ENUMERATION-ASK."
  (if (null variables)
      (list (cons nil 1))
    (loop for (value . p) in (enumeration-ask (first variables) e bn)
          append (mapcar #'(lambda (pair)
                             (cons (cons (cons (first variables) value) (car pair))
                                   (* p (cdr pair))))
                         (ch16-joint (rest variables)
                                     (extend-event e (first variables) value)
                                     bn)))))

(defun ch16-airport-utility (weights event)
  (- (loop for w in weights
           for v in '(noise deaths cost)
           sum (if (event-value v event) w 0))))

(defun ch16-site-eu (params weights site &optional e)
  "Expected utility of SITE given E, in the outcome-utility form."
  (loop for (event . p) in (ch16-joint '(noise deaths cost) e
                                       (ch16-airport-net params site))
        sum (* p (ch16-airport-utility weights event))))

(defun ch16-site-eu-by-hand (params weights site)
  "The same, from the marginals of the outcomes written out."
  (flet ((p (&rest key) (apply #'ch16-param params key)))
    (let ((at (p 'at)) (l (p 'lit)) (c (p 'con)))
      (- (+ (* (first weights) (+ (* at (p site 'noise t))
                                  (* (- 1 at) (p site 'noise nil))))
            (* (second weights) (+ (* at (p site 'deaths t))
                                   (* (- 1 at) (p site 'deaths nil))))
            (* (third weights)
               (+ (* l c (p site 'cost t t)) (* l (- 1 c) (p site 'cost t nil))
                  (* (- 1 l) c (p site 'cost nil t))
                  (* (- 1 l) (- 1 c) (p site 'cost nil nil)))))))))

(defun ch16-best-site (eu-fn)
  (the-biggest eu-fn '(a b c)))

(defun ch16-airport-meu (params weights e)
  (reduce #'max (mapcar #'(lambda (s) (ch16-site-eu params weights s e))
                        '(a b c))))

(defun ch16-airport-vpi (params weights variable &optional e)
  "The value of perfect information of a chance node given E."
  (- (loop for (value . p) in (enumeration-ask variable e
                                               (ch16-airport-net params 'a))
           sum (* p (ch16-airport-meu params weights
                                      (extend-event e variable value))))
     (ch16-airport-meu params weights e)))

(defun ch16-action-utility-eu (params weights site)
  "Expected utility of SITE in the action-utility form: U(site, roots) sums
  the outcomes out given the roots, and the roots are then summed out."
  (let ((net (ch16-airport-net params site)))
    (loop for (roots . p) in (ch16-joint '(airtraffic litigation construction)
                                         nil net)
          sum (* p (loop for (event . q) in (ch16-joint '(noise deaths cost)
                                                        roots net)
                         sum (* q (ch16-airport-utility weights event)))))))

(defun ch16-sensitivities (params weights site delta)
  "For each CPT entry, the change of the expected utility of SITE when the
  entry is increased by DELTA, as a list of (key . change)."
  (let ((eu0 (ch16-site-eu params weights site)))
    (mapcar #'(lambda (entry)
                (cons (car entry)
                      (- (ch16-site-eu (ch16-perturb params (car entry) delta)
                                       weights site)
                         eu0)))
            params)))

;;;; Helpers for the values of the community answers

(defun ch16-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

(defun ch16-root (f low high &optional (iterations 200))
  "A root of F in [LOW, HIGH], where F changes sign, by bisection."
  (let ((f-low (funcall f low)))
    (loop repeat iterations
	  do (let ((mid (/ (+ low high) 2)))
	       (if (eq (plusp (funcall f mid)) (plusp f-low))
		   (setf low mid)
		 (setf high mid))))
    (/ (+ low high) 2)))

(defun ch16-normal-cdf (x)
  "The standard normal CDF, from the error function of Abramowitz and
  Stegun 7.1.26 (absolute error below 1.5e-7)."
  (let* ((z (/ (abs x) (sqrt 2d0)))
	 (u (/ 1 (+ 1 (* 0.3275911d0 z))))
	 (erf (- 1 (* (+ (* 0.254829592d0 u) (* -0.284496736d0 u u) (* 1.421413741d0 (expt u 3))
			 (* -1.453152027d0 (expt u 4)) (* 1.061405429d0 (expt u 5)))
		      (exp (- (* z z)))))))
    (if (minusp x) (/ (- 1 erf) 2) (/ (+ 1 erf) 2))))

(defun ch16-expected-max-normal (k &optional (n 4000))
  "The expected maximum of K independent standard normal variables, by
  Simpson's rule on [-12, 12]."
  (let ((h (/ 24d0 n)))
    (flet ((f (x) (* x k (/ (exp (/ (* x x) -2)) (sqrt (* 2 pi)))
		     (expt (ch16-normal-cdf x) (- k 1)))))
      (* (/ h 3)
	 (loop for i from 0 to n
	       sum (* (cond ((or (= i 0) (= i n)) 1) ((oddp i) 4) (t 2))
		      (f (+ -12 (* i h)))))))))

(defun ch16-st-petersburg-price (k &optional (terms 200))
  "The most a player of wealth K with U = log2 pays to play the St.
  Petersburg game."
  (ch16-root #'(lambda (c)
		 (- (loop for n from 1 below terms
			  sum (* (expt 2d0 (- n)) (log (+ (- k c) (expt 2d0 n)) 2)))
		    (log (float k 1d0) 2)))
	     0d0 (+ k 1.999d0)))

;;; The airport model of the community answer of exercise 16.22: AirTraffic
;;; in {100, 200, 300} thousand flights, P(Litigation) = 0.3, P(Construction)
;;; = 0.2, P(Deaths = 150 | site, traffic) = r traffic / 100, Noise = n
;;; traffic / 100 thousand residents, U = -(Cost + 10 Deaths + 10 Noise).

(defun ch16-answer-airport (&key (traffic '((100 . 3/10) (200 . 1/2) (300 . 1/5)))
				 (p-litigation 3/10) (p-construction 1/5)
				 (noise-weight 10) (noise-scale 1) p-deaths)
  "The utility U(site, traffic, litigation, construction), with Deaths summed
  out, and the worlds ((traffic litigation construction) . probability)."
  (let ((base '((s1 . 1800) (s2 . 2300) (s3 . 2600)))
	(litigation '((s1 . 600) (s2 . 300) (s3 . 100)))
	(construction '((s1 . 200) (s2 . 300) (s3 . 1000)))
	(r '((s1 . 1/25) (s2 . 1/20) (s3 . 3/50)))
	(n '((s1 . 30) (s2 . 8) (s3 . 1))))
    (values
     #'(lambda (site tr lit con)
	 (let ((deaths (* 150 (or (cdr (assoc (list site tr) p-deaths :test #'equal))
				  (/ (* (cdr (assoc site r)) tr) 100))))
	       (noise (/ (* noise-scale (cdr (assoc site n)) tr) 100)))
	   (- (+ (cdr (assoc site base)) (if lit (cdr (assoc site litigation)) 0)
		 (if con (cdr (assoc site construction)) 0) (* 10 deaths) (* noise-weight noise)))))
     (loop for (tr . pt) in traffic
	   nconc (loop for lit in '(t nil)
		       nconc (loop for con in '(t nil)
				   collect (cons (list tr lit con)
						 (* pt (if lit p-litigation (- 1 p-litigation))
						    (if con p-construction (- 1 p-construction))))))))))

(defun ch16-answer-eu (utility worlds site &optional (given #'(lambda (w) (declare (ignore w)) t)))
  (let ((weighted (remove-if-not #'(lambda (entry) (funcall given (car entry))) worlds)))
    (/ (loop for (w . p) in weighted sum (* p (apply utility site w)))
       (loop for (nil . p) in weighted sum p))))

(defun ch16-answer-meu (utility worlds &optional (given #'(lambda (w) (declare (ignore w)) t)))
  (loop for site in '(s1 s2 s3) maximize (ch16-answer-eu utility worlds site given)))

(defun ch16-answer-vpi (utility worlds index)
  "The VPI of the chance node at INDEX (0 traffic, 1 litigation, 2
  construction)."
  (- (loop for x in (remove-duplicates (mapcar #'(lambda (e) (nth index (car e))) worlds))
	   sum (* (loop for (w . p) in worlds when (eql (nth index w) x) sum p)
		  (ch16-answer-meu utility worlds #'(lambda (w) (eql (nth index w) x)))))
     (ch16-answer-meu utility worlds)))

(defun ch16-answer-best (&rest args)
  (multiple-value-bind (utility worlds) (apply #'ch16-answer-airport args)
    (the-biggest #'(lambda (s) (ch16-answer-eu utility worlds s)) '(s1 s2 s3))))

(defun ch16-exponential-lottery (r sure p prize)
  "U(SURE), the expected utility of [P, PRIZE; 1 - P, 0] and its certainty
  equivalent, for U(x) = -exp(-x/R)."
  (flet ((u (x) (- (exp (/ (- x) r)))))
    (let ((eu (+ (* p (u prize)) (* (- 1 p) (u 0)))))
      (list (u sure) eu (* (- r) (log (- eu)))))))

(defun ch16-indifference-r ()
  "R at which 100 for sure is worth [0.5, 500; 0.5, 0] with U(x) =
  -exp(-x/R)."
  (flet ((u (x r) (- (exp (/ (- x) r)))))
    (ch16-root #'(lambda (r) (- (u 100 r) (* 1/2 (u 500 r)) (* 1/2 (u 0 r)))) 10d0 10000d0)))

(deftest exercises-ch16
  "Test the exercises of chapter 16"

  ;; 16-Making-Simple-Decisions/ex_6
  "ch16-ex06: P(red) and P(strawberry | round, red) in the candy network"
  ((ch16-candy-checks 3/4 7/10 7/10 9/10 9/10) t)
  "As in the community answer: P(red) = 0.55, P(red | round) = 0.37 / 0.55,"
  "P(strawberry | round, red) = 0.3675 / 0.37, about 0.993, and the"
  "wrapped candies worth on average what the box is worth"
  ((let ((bn (ch16-candy-net 3/4 7/10 7/10 9/10 9/10)))
     (list (probability-of t (enumeration-ask 'red nil bn))
	   (probability-of t (enumeration-ask 'red '((round . t)) bn))
	   (probability-of t (enumeration-ask 'strawberry '((round . t) (red . t)) bn))
	   (probability-of t (enumeration-ask 'strawberry '((red . t)) bn))
	   (probability-of t (enumeration-ask 'strawberry '((red . nil)) bn))))
   (and (equal * (list 11/20 (/ 37/100 55/100) (/ 3675/10000 37/100) (/ 525/1000 55/100) 1/2))
	(= (ch16-round (third *) 3) 993/1000)
	(= (+ (* 11/20 (fourth *)) (* 9/20 (fifth *))) 3/4)))

  ;; 16-Making-Simple-Decisions/ex_7
  "ch16-ex07: P(red) and P(strawberry | round, red) in the candy network"
  ((ch16-candy-checks 7/10 4/5 4/5 9/10 9/10) t)
  "As in the community answer: P(red) = 0.59, P(strawberry | round, red) ="
  "0.448 / 0.451, about 0.9933, and P(strawberry | red) and | brown"
  ((let ((bn (ch16-candy-net 7/10 4/5 4/5 9/10 9/10)))
     (list (probability-of t (enumeration-ask 'red nil bn))
	   (probability-of t (enumeration-ask 'strawberry '((round . t) (red . t)) bn))
	   (probability-of t (enumeration-ask 'strawberry '((red . t)) bn))
	   (probability-of t (enumeration-ask 'strawberry '((red . nil)) bn))))
   (and (equal * (list 59/100 (/ 448/1000 451/1000) (/ 56/100 59/100) (/ 14/100 41/100)))
	(= (ch16-round (second *) 4) 9933/10000)))

  ;; 16-Making-Simple-Decisions/ex_20
  "ch16-ex20: the best action of a decision network, and nonnegative VPI"
  ((multiple-value-list
    (decision-network-best-action *umbrella-decision-network* '((forecast . t))))
   (let ((utilities (mapcar #'(lambda (a)
                                (ch16-expected-utility *umbrella-decision-network*
                                                       a '((forecast . t))))
                            '(take leave))))
     (and (approximately-equal (second *) (reduce #'max utilities) 1e-4)
          (approximately-equal
           (ch16-expected-utility *umbrella-decision-network* (first *)
                                  '((forecast . t)))
           (reduce #'max utilities) 1e-4))))
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
          (loop repeat 100
                always (let ((states '(s1 s2 s3)) (actions '(a1 a2 a3)))
                         (>= (value-of-perfect-information
                              (ch16-random-sensor 'e states)
                              (ch16-random-belief states) actions
                              (ch16-random-utility actions states))
                             0))))
   t)

  ;; 16-Making-Simple-Decisions/ex_21
  "The oil decision of the community answer: drilling is worth 30 with oil"
  "and -20 without, P(oil) = 0.4, the survey positive with probability 0.9"
  "and 0.2: EU(drill) = EU(pass) = 0, VPI(survey) = 8.4, VPI(oil) = 12, and"
  "P(oil | survey) = 0.75"
  ((let* ((bn (bayes-net '((oil () 2/5) (survey (oil) (((t) . 9/10) ((nil) . 1/5))))))
	  (u #'(lambda (a oil) (if (eq a 'drill) (if oil 30 -20) 0)))
	  (eu #'(lambda (a e)
		  (let ((p (probability-of t (enumeration-ask 'oil e bn))))
		    (+ (* p (funcall u a t)) (* (- 1 p) (funcall u a nil))))))
	  (meu #'(lambda (e) (max (funcall eu 'drill e) (funcall eu 'pass e))))
	  (p-survey (probability-of t (enumeration-ask 'survey nil bn))))
     (list (funcall eu 'drill nil) (funcall eu 'pass nil)
	   (- (+ (* p-survey (funcall meu '((survey . t))))
		 (* (- 1 p-survey) (funcall meu '((survey . nil)))))
	      (funcall meu nil))
	   (- (+ (* 2/5 (funcall meu '((oil . t)))) (* 3/5 (funcall meu '((oil . nil)))))
	      (funcall meu nil))
	   (> (funcall eu 'drill '((survey . t))) (funcall eu 'pass '((survey . t))))
	   (< (funcall eu 'drill '((survey . nil))) (funcall eu 'pass '((survey . nil))))
	   (probability-of t (enumeration-ask 'oil '((survey . t)) bn))))
   '(0 0 42/5 12 t t 3/4))
  "ch16-ex21: the expected utilities of buying the book or not"
  ((mapcar #'(lambda (a)
               (decision-network-expected-utility *ch16-book-network* a nil))
           '(buy dont))
   (equal * (mapcar #'ch16-book-utility '(buy dont))))
  ((decision-network-best-action *ch16-book-network* nil)
   (eq * (if (> (ch16-book-utility 'buy) (ch16-book-utility 'dont)) 'buy 'dont)))
  "As in the community answer: 1620 and 1300, P(pass | buy) = 0.86 and"
  "P(pass | not buy) = 0.65"
  ((list (mapcar #'ch16-book-utility '(buy dont))
	 (mapcar #'(lambda (a) (probability-of t (enumeration-ask 'p (list (cons 'b a))
								  (decision-network-bn *ch16-book-network*))))
		 '(buy dont)))
   '((1620 1300) (43/50 13/20)))

  ;; 16-Making-Simple-Decisions/ex_23
  "ch16-ex23: the posteriors of the car test and the value of its information"
  ((probability-of t (enumeration-ask 'q '((pass . t))
                                      (decision-network-bn *ch16-car-network*)))
   (= * (/ (* 7/10 4/5) (+ (* 7/10 4/5) (* 3/10 7/20)))))
  ((probability-of t (enumeration-ask 'q '((pass . nil))
                                      (decision-network-bn *ch16-car-network*)))
   (= * (/ (* 7/10 1/5) (+ (* 7/10 1/5) (* 3/10 13/20)))))
  ((decision-network-expected-utility *ch16-car-network* 'buy nil)
   (= * (+ (* 7/10 (ch16-car-utility 'buy t)) (* 3/10 (ch16-car-utility 'buy nil)))))
  ((value-of-perfect-information
    (make-evidence-variable :name 'pass :values '(t nil)
                            :likelihood #'(lambda (v q)
                                            (let ((p (if q 4/5 7/20)))
                                              (if v p (- 1 p)))))
    '((t . 7/10) (nil . 3/10)) '(buy dont) #'ch16-car-utility)
   (= * (- (loop for outcome in '(t nil)
                 sum (* (probability-of outcome
                                        (enumeration-ask
                                         'pass nil
                                         (decision-network-bn *ch16-car-network*)))
                        (nth-value 1 (decision-network-best-action
                                      *ch16-car-network*
                                      (list (cons 'pass outcome))))))
           (nth-value 1 (decision-network-best-action *ch16-car-network* nil)))))
  "As in the community answer: P(pass) = 0.665, the posteriors 0.8421 and"
  "0.4179, EU(buy) = 259 / 0.665 and 31 / 0.335 after the test, buying in"
  "both cases, so the test is worth nothing"
  ((let ((bn (decision-network-bn *ch16-car-network*)))
     (list (probability-of t (enumeration-ask 'pass nil bn))
	   (ch16-round (probability-of t (enumeration-ask 'q '((pass . t)) bn)) 4)
	   (ch16-round (probability-of t (enumeration-ask 'q '((pass . nil)) bn)) 4)
	   (decision-network-expected-utility *ch16-car-network* 'buy '((pass . t)))
	   (decision-network-expected-utility *ch16-car-network* 'buy '((pass . nil)))
	   (first (multiple-value-list (decision-network-best-action *ch16-car-network* '((pass . t)))))
	   (first (multiple-value-list (decision-network-best-action *ch16-car-network* '((pass . nil)))))))
   (and (equal * (list 133/200 8421/10000 4179/10000 (/ 259 665/1000) (/ 31 335/1000) 'buy 'buy))
	(equal (list (ch16-round (fourth *) 2) (ch16-round (fifth *) 2)) '(38947/100 9254/100))))

  ;; 16-Making-Simple-Decisions/ex_24
  "ch16-ex24: VPI is nonnegative and order independent, but not submodular"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 7))
          (loop repeat 50
                always (let* ((states '(s1 s2 s3 s4)) (actions '(a1 a2 a3))
                              (belief (ch16-random-belief states))
                              (utility (ch16-random-utility actions states))
                              (e1 (ch16-random-sensor 'e1 states))
                              (e2 (ch16-random-sensor 'e2 states)))
                         (and (>= (ch16-vpi-set (list e1 e2) belief actions utility) 0)
                              (= (ch16-vpi-set (list e1 e2) belief actions utility)
                                 (ch16-vpi-set (list e2 e1) belief actions utility))
                              (= (ch16-vpi-set (list e1) belief actions utility)
                                 (value-of-perfect-information e1 belief actions
                                                               utility))))))
   t)
  ((let ((first-coin (ch16-coin-sensor 'first 0))
         (second-coin (ch16-coin-sensor 'second 1))
         (actions '(same different)))
     (flet ((vpi (variables)
              (ch16-vpi-set variables *ch16-coins* actions #'ch16-coin-utility)))
       (list (- (vpi (list second-coin)) (vpi nil))
             (- (vpi (list first-coin second-coin)) (vpi (list first-coin))))))
   (< (first *) (second *)))
  "As in the community answer: MEU 0.5 with or without one coin, VPI 0 for"
  "either coin and 0.5 for both"
  ((let ((first-coin (ch16-coin-sensor 'first 0))
         (second-coin (ch16-coin-sensor 'second 1))
         (actions '(same different)))
     (list (max-expected-utility actions *ch16-coins* #'ch16-coin-utility)
	   (max-expected-utility actions '((hh . 1/2) (ht . 1/2)) #'ch16-coin-utility)
	   (ch16-vpi-set (list first-coin) *ch16-coins* actions #'ch16-coin-utility)
	   (ch16-vpi-set (list second-coin) *ch16-coins* actions #'ch16-coin-utility)
	   (ch16-vpi-set (list first-coin second-coin) *ch16-coins* actions #'ch16-coin-utility)))
   '(1/2 1/2 0 0 1/2))

  ;; 16-Making-Simple-Decisions/ex_22
  "ch16-ex22: airport siting, the best site, tripling the noise weight, VPIs"
  ((mapcar #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                       *ch16-airport-weights* s))
           '(a b c))
   (equal * (mapcar #'(lambda (s) (ch16-site-eu-by-hand *ch16-airport-params*
                                                        *ch16-airport-weights* s))
                    '(a b c))))
  ((setq ch16-heavy-noise (cons (* 3 (first *ch16-airport-weights*))
                                (rest *ch16-airport-weights*))))
  ((list (ch16-best-site #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                                     *ch16-airport-weights* s)))
         (ch16-best-site #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                                     ch16-heavy-noise s))))
   (and (equal * (list (ch16-best-site
                        #'(lambda (s) (ch16-site-eu-by-hand
                                       *ch16-airport-params*
                                       *ch16-airport-weights* s)))
                       (ch16-best-site
                        #'(lambda (s) (ch16-site-eu-by-hand
                                       *ch16-airport-params*
                                       ch16-heavy-noise s)))))
        (not (eq (first *) (second *)))))
  ((mapcar #'(lambda (v) (ch16-airport-vpi *ch16-airport-params*
                                           *ch16-airport-weights* v))
           '(airtraffic litigation construction))
   (every #'(lambda (vpi) (>= vpi 0)) *))
  ((mapcar #'(lambda (v) (ch16-airport-vpi *ch16-airport-params*
                                           ch16-heavy-noise v))
           '(airtraffic litigation construction))
   (every #'(lambda (vpi) (>= vpi 0)) *))

  ;; 16-Making-Simple-Decisions/ex_18
  "ch16-ex18: the action-utility airport diagram chooses the same site"
  ((mapcar #'(lambda (s) (ch16-action-utility-eu *ch16-airport-params*
                                                 *ch16-airport-weights* s))
           '(a b c))
   (equal * (mapcar #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                                *ch16-airport-weights* s))
                    '(a b c))))
  ((ch16-best-site #'(lambda (s) (ch16-action-utility-eu *ch16-airport-params*
                                                         *ch16-airport-weights* s)))
   (eq * (ch16-best-site #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                                     *ch16-airport-weights* s)))))
  "The model of the community answer: the expected utilities and the VPIs"
  "of traffic, litigation and construction, as given, with half the noise,"
  "and with three times its weight"
  ((mapcar #'(lambda (args)
	       (multiple-value-bind (utility worlds) (apply #'ch16-answer-airport args)
		 (list (mapcar #'(lambda (s) (ch16-answer-eu utility worlds s)) '(s1 s2 s3))
		       (mapcar #'(lambda (i) (ch16-answer-vpi utility worlds i)) '(0 1 2)))))
	   '(() (:noise-scale 1/2) (:noise-weight 30)))
   '(((-2704 -5489/2 -3020) (37 1017/20 0))
     ((-2419 -5337/2 -6021/2) (0 0 0))
     ((-3844 -6097/2 -3058) (46 783/20 522/5))))
  ((multiple-value-bind (utility worlds) (ch16-answer-airport)
     (list (funcall utility 's1 300 t t)
	   (ch16-answer-eu utility worlds 's1 #'(lambda (w) (= (first w) 300)))
	   (ch16-answer-eu utility worlds 's2 #'(lambda (w) (= (first w) 300)))
	   (mapcar #'(lambda (s) (/ (- (funcall utility s 200 nil nil) (funcall utility s 100 nil nil))
				    -100))
		   '(s1 s2 s3))))
   '(-3680 -3100 -2915 (18/5 31/20 1)))

  ;; 16-Making-Simple-Decisions/ex_19
  "ch16-ex19: the CPT entry to which the best site's utility is most sensitive"
  ((setq ch16-best (ch16-best-site
                    #'(lambda (s) (ch16-site-eu *ch16-airport-params*
                                                *ch16-airport-weights* s)))))
  ((setq ch16-changes (ch16-sensitivities *ch16-airport-params*
                                          *ch16-airport-weights* ch16-best 1/100)))
  "The expected utility is linear in each entry:"
  ((ch16-sensitivities *ch16-airport-params* *ch16-airport-weights* ch16-best 1/50)
   (every #'(lambda (d2 d1) (= (cdr d2) (* 2 (cdr d1)))) * ch16-changes))
  "Only the shared roots and the chosen site's own entries matter:"
  "The model of the community answer: the derivatives of MEU = EU(S1) with"
  "respect to the CPT entries, and how far an entry must move before S2"
  "becomes the best site"
  ((multiple-value-bind (utility worlds) (ch16-answer-airport)
     (let ((meu (ch16-answer-meu utility worlds)) (h 1/1000000))
       (flet ((slope (&rest args)
		(/ (- (multiple-value-call #'ch16-answer-meu (apply #'ch16-answer-airport args)) meu) h)))
	 (list meu
	       (slope :p-litigation (+ 3/10 h)) (slope :p-construction (+ 1/5 h))
	       (slope :traffic `((100 . ,(- 3/10 h)) (200 . 1/2) (300 . ,(+ 1/5 h))))
	       (slope :traffic `((100 . ,(- 3/10 h)) (200 . ,(+ 1/2 h)) (300 . 1/5)))
	       (slope :traffic `((100 . 3/10) (200 . ,(- 1/2 h)) (300 . ,(+ 1/5 h))))
	       (mapcar #'(lambda (tr) (slope :p-deaths `(((s1 ,tr) . ,(+ (/ (* 1/25 tr) 100) h)))))
		       '(100 200 300))
	       (mapcar #'(lambda (tr) (slope :p-deaths `(((s2 ,tr) . ,(+ (/ (* 1/20 tr) 100) h)))))
		       '(100 200 300))))))
   '(-2704 -600 -200 -720 -360 -360 (-450 -750 -300) (0 0 0)))
  ((list (ch16-answer-best :p-litigation 434/1000) (ch16-answer-best :p-litigation 436/1000)
	 (ch16-answer-best :p-deaths '(((s1 200) . 134/1000)))
	 (ch16-answer-best :p-deaths '(((s1 200) . 135/1000)))
	 (ch16-answer-best :traffic '((100 . 202/1000) (200 . 1/2) (300 . 298/1000)))
	 (ch16-answer-best :traffic '((100 . 1/5) (200 . 1/2) (300 . 3/10)))
	 (mapcar #'(lambda (pc) (ch16-answer-best :p-construction pc)) '(0 1/2 1)))
   '(s1 s2 s1 s2 s1 s2 (s1 s1 s1)))
  ((remove-if #'(lambda (change)
                  (or (null (cdar change)) (eq (caar change) ch16-best)))
              ch16-changes)
   (every #'(lambda (change) (zerop (cdr change))) *))
  "The most sensitive entry is one of the chosen site's Deaths entries,
  whose change is weighted by the large death disutility:"
  ((car (the-biggest #'(lambda (change) (abs (cdr change))) ch16-changes))
   (and (eq (first *) ch16-best) (eq (second *) 'deaths)))
  ((reduce #'max (mapcar #'(lambda (change) (abs (cdr change))) ch16-changes))
   (> * 0))

  ;; 16-Making-Simple-Decisions/ex_1
  "ch16-ex1: as in the community answer, at most 5 of 20 calibrated"
  "quartile intervals hit with probability 0.02, and the standard"
  "deviation of the hits is 2.2"
  ((ch16-round (/ (loop for k from 0 to 5 sum (ch13-binomial 20 k)) (expt 2 20)) 2) 1/50)
  ((ch16-round (sqrt (* 20 1/2 1/2)) 1) 22/10)

  ;; 16-Making-Simple-Decisions/ex_2
  "ch16-ex2: as in the community answer, the expected maximum of 4 and of"
  "10 standard normal variables, and their difference"
  ((list (ch16-expected-max-normal 4) (ch16-expected-max-normal 10))
   (equal (list (ch16-round (first *) 2) (ch16-round (second *) 2)
		(ch16-round (- (second *) (first *)) 2))
	  '(103/100 154/100 51/100)))

  ;; 16-Making-Simple-Decisions/ex_3
  "ch16-ex3: the same for 5 and 11, as in the community answer"
  ((list (ch16-expected-max-normal 5) (ch16-expected-max-normal 11))
   (equal (list (ch16-round (first *) 2) (ch16-round (second *) 2)
		(ch16-round (- (second *) (first *)) 2))
	  '(116/100 159/100 42/100)))

  ;; 16-Making-Simple-Decisions/ex_4
  "ch16-ex4: as in the community answer, the St. Petersburg game is worth"
  "2a + b to U = a log2 x + b, and the most a player of wealth k with U ="
  "log2 x pays"
  ((loop for n from 1 below 200 sum (* (expt 2d0 (- n)) (+ (* 3 n) 1)))
   (approximately-equal * 7 1e-9))
  ((mapcar #'(lambda (k) (ch16-round (ch16-st-petersburg-price k) 2))
	   '(1 10 100 1000 10000 1000000 1000000000))
   '(282/100 497/100 779/100 1095/100 1424/100 2087/100 3084/100))

  ;; 16-Making-Simple-Decisions/ex_10
  "ch16-ex10: as in the community answer, the lottery ticket loses 0.3 in"
  "money, and is worth buying when U(M) > 1.6 million U(S_k+1)"
  ((+ (/ 10 50) (/ 1000000 2000000) -1) -3/10)
  ((flet ((eu-buy (u-million) (+ (/ 10 50) (/ u-million 2000000))))
     (list (eu-buy 1600000) (> (eu-buy 1600001) 1) (< (eu-buy 1000000) 1)))
   '(1 t t))

  ;; 16-Making-Simple-Decisions/ex_14
  "ch16-ex14: as in the community answer, with R = 500: U(500), the"
  "expected utility of the lottery, its certainty equivalent 458, and the R"
  "of indifference between 100 and [0.5, 500; 0.5, 0]"
  ((ch16-exponential-lottery 500d0 500 3/5 5000)
   (equal (list (ch16-round (first *) 4) (ch16-round (second *) 4) (round (third *)))
	  '(-3679/10000 -4000/10000 458)))
  ((ch16-indifference-r)
   (equal (list (ch16-round * 2) (ch16-round (exp (/ -100 *)) 4)) '(15238/100 5188/10000)))

  ;; 16-Making-Simple-Decisions/ex_15
  "ch16-ex15: the same with R = 400, as in the community answer"
  ((ch16-exponential-lottery 400d0 400 3/5 5000)
   (equal (list (ch16-round (first *) 4) (ch16-round (second *) 4) (round (third *)))
	  '(-3679/10000 -4000/10000 367)))
  ((round (ch16-indifference-r)) 152)

  ;; 16-Making-Simple-Decisions/ex_16
  "ch16-ex16: as in the community answer, the two games have mean 50 and"
  "variances 2500 and 1250; a risk-averse utility prefers the second"
  ((let ((g1 '((1/2 . 100) (1/2 . 0))) (g2 '((1/4 . 100) (1/2 . 50) (1/4 . 0))))
     (flet ((mean (g) (loop for (p . x) in g sum (* p x)))
	    (eu (g u) (loop for (p . x) in g sum (* p (funcall u x)))))
       (list (mean g1) (mean g2)
	     (loop for (p . x) in g1 sum (* p (expt (- x (mean g1)) 2)))
	     (loop for (p . x) in g2 sum (* p (expt (- x (mean g2)) 2)))
	     (> (eu g2 #'sqrt) (eu g1 #'sqrt))
	     (> (eu g2 #'(lambda (x) (log (+ 1 x)))) (eu g1 #'(lambda (x) (log (+ 1 x)))))
	     (< (eu g2 #'(lambda (x) (* x x))) (eu g1 #'(lambda (x) (* x x)))))))
   '(50 50 2500 1250 t t t))

  ;; 16-Making-Simple-Decisions/ex_17
  "ch16-ex17: as in the community answer, the order of the outcomes, and"
  "the pairs of attributes that are preferentially independent"
  ((flet ((v (x) (+ (* 4 (first x))
		    (cdr (assoc (rest x) '(((0 0) . 0) ((0 1) . 1) ((1 1) . 2) ((1 0) . 3))
				:test #'equal)))))
     (list (sort (loop for a in '(0 1) nconc (loop for b in '(0 1) nconc (loop for c in '(0 1)
									  collect (list a b c))))
		 #'< :key #'v)
	   (mapcar #'(lambda (pair)
		       (destructuring-bind (i j) pair
			 (let ((k (- 3 i j)))
			   (flet ((order (z)
				    (sort (list '(0 0) '(0 1) '(1 0) '(1 1)) #'<
					  :key #'(lambda (ab)
						   (let ((x (list 0 0 0)))
						     (setf (nth i x) (first ab) (nth j x) (second ab)
							   (nth k x) z)
						     (v x))))))
			     (equal (order 0) (order 1))))))
		   '((0 1) (1 2) (0 2)))))
   '(((0 0 0) (0 0 1) (0 1 1) (0 1 0) (1 0 0) (1 0 1) (1 1 1) (1 1 0)) (t t nil)))

  ;; 16-Making-Simple-Decisions/ex_11
  "ch16-ex11: as in the community answer, the R of the certainty equivalent"
  "3000 for [0.5, 10000; 0.5, 0], about 5550, and the table of U"
  ((flet ((u (x r) (/ (- 1 (exp (/ (- x) r))) (- 1 (exp (/ -10000 r))))))
     (let ((r (ch16-root #'(lambda (r) (- (u 3000 r) 1/2)) 100d0 1d6)))
       (list (* 10 (round r 10))
	     (mapcar #'(lambda (m) (ch16-round (u m r) 2)) '(500 1000 2000 3000 5000 7500)))))
   '(5550 (1/10 1/5 36/100 1/2 71/100 89/100)))
  )

