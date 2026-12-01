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

(deftest exercises-ch16
  "Test the exercises of chapter 16"

  ;; 16-Making-Simple-Decisions/ex_6
  "ch16-ex06: P(red) and P(strawberry | round, red) in the candy network"
  ((ch16-candy-checks 3/4 7/10 7/10 9/10 9/10) t)

  ;; 16-Making-Simple-Decisions/ex_7
  "ch16-ex07: P(red) and P(strawberry | round, red) in the candy network"
  ((ch16-candy-checks 7/10 4/5 4/5 9/10 9/10) t)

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
  "ch16-ex21: the expected utilities of buying the book or not"
  ((mapcar #'(lambda (a)
               (decision-network-expected-utility *ch16-book-network* a nil))
           '(buy dont))
   (equal * (mapcar #'ch16-book-utility '(buy dont))))
  ((decision-network-best-action *ch16-book-network* nil)
   (eq * (if (> (ch16-book-utility 'buy) (ch16-book-utility 'dont)) 'buy 'dont)))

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
  )
