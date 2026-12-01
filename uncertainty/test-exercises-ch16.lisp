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
  )
