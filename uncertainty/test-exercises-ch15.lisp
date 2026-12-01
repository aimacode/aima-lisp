;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/test-exercises-ch15.lisp

;;;; Tests of the exercises of chapter 15

;;; Fixed points of one-dimensional maps

(defun ch15-bisect (g low high &optional (iterations 60))
  "A root of the continuous function G in [LOW, HIGH], where G changes sign."
  (let ((g-low (funcall g low)))
    (loop repeat iterations
          do (let ((mid (/ (+ low high) 2)))
               (if (eq (plusp (funcall g mid)) (plusp g-low))
                   (setf low mid)
                 (setf high mid))))
    (/ (+ low high) 2)))

(defun ch15-umbrella-step (p)
  "P(rain) after one more day with the umbrella, from P(rain) = P,
  written out from the CPTs of the umbrella world."
  (let ((q (+ (* 0.7d0 p) (* 0.3d0 (- 1 p)))))
    (/ (* 0.9d0 q) (+ (* 0.9d0 q) (* 0.2d0 (- 1 q))))))

(defun ch15-increasing-p (numbers &optional (slack 1e-6))
  (loop for (a b) on numbers while b always (<= a (+ b slack))))

;;; Divide-and-conquer smoothing: only the messages at the ends and in the
;;; middle of the current segment are kept.

(defun ch15-dc-smooth (hmm f b ev)
  "The smoothed distributions of the steps of the evidence segment EV,
  given the forward message F before it and the backward message B after
  it."
  (if (null (rest ev))
      (list (normalize-vector (mapcar #'* (hmm-forward hmm f (first ev)) b)))
    (let* ((h (floor (length ev) 2))
           (first-half (subseq ev 0 h))
           (second-half (subseq ev h))
           (f-middle f)
           (b-middle b))
      (dolist (e first-half)
        (setf f-middle (hmm-forward hmm f-middle e)))
      (dolist (e (reverse second-half))
        (setf b-middle (hmm-backward hmm b-middle e)))
      (append (ch15-dc-smooth hmm f b-middle first-half)
              (ch15-dc-smooth hmm f-middle b second-half)))))

(defun ch15-dc-forward-backward (hmm ev)
  (when ev
    (ch15-dc-smooth hmm (hmm-prior hmm)
                    (make-list (length (hmm-prior hmm)) :initial-element 1)
                    ev)))

(defun ch15-random-evidence (n)
  (loop repeat n collect (zerop (random 2))))

;;; An HMM in which the most likely state of each step, taken separately,
;;; makes an impossible sequence: from the start state 4 the chain goes to
;;; 0 (then 1), to 2 (then 2) or to 3 (then 2); the evidence says nothing.

(defparameter *ch15-forbidden-hmm*
  (make-hmm :transition '((0 1 0 0 0) (0 1 0 0 0) (0 0 1 0 0) (0 0 1 0 0)
                          (2/5 0 3/10 3/10 0))
            :sensor '((o 1 1 1 1 1))
            :prior '(0 0 0 0 1)))

(defun ch15-path-probability (hmm path)
  "P(X_1:t = PATH), summed over the state at time 0, for evidence of
  likelihood 1."
  (let ((tt (hmm-transition hmm)))
    (loop for x0 from 0 below (length (hmm-prior hmm))
          sum (* (nth x0 (hmm-prior hmm))
                 (let ((p 1) (previous x0))
                   (dolist (x path p)
                     (setf p (* p (nth x (nth previous tt)))
                           previous x)))))))

(defun ch15-argmax (vector)
  (the-biggest #'(lambda (i) (nth i vector)) (iota (length vector))))

;;; The likelihood of the evidence from the unnormalized forward message

(defun ch15-likelihood (hmm ev)
  "P(e_1:t): the sum of the forward message computed without normalizing."
  (let ((f (hmm-prior hmm)))
    (dolist (e ev (reduce #'+ f))
      (setf f (mapcar #'* (hmm-sensor-vector hmm e) (hmm-predict hmm f))))))

(defun ch15-chain-likelihood (bn variable values)
  "P(VARIABLE_1 = v_1, ..., VARIABLE_t = v_t) in the unrolled network BN,
  by the chain rule over the slices, each factor by ENUMERATION-ASK."
  (let ((e nil) (p 1))
    (loop for v in values
          for time from 1
          do (let ((x (dbn-slice-variable variable time)))
               (setf p (* p (probability-of v (enumeration-ask x e bn))))
               (push (cons x v) e)))
    p))

;;; The sleep DBN, and its HMM with a single observation (red eyes, sleeps
;;; in class) of four values; state 0 is enough sleep.

(defparameter *ch15-sleep-dbn*
  (make-dynamic-bayes-net
   :prior '((enoughsleep () 7/10))
   :transition '((enoughsleep ((prev enoughsleep)) (((t) . 4/5) ((nil) . 3/10)))
                 (redeyes (enoughsleep) (((t) . 1/5) ((nil) . 7/10)))
                 (sleepinclass (enoughsleep) (((t) . 1/10) ((nil) . 3/10))))))

(defun ch15-sleep-likelihood (observation state)
  "P(red eyes, sleeping in class = OBSERVATION | STATE), written out."
  (destructuring-bind (red sleep) observation
    (let ((p-red (if (= state 0) 1/5 7/10))
          (p-sleep (if (= state 0) 1/10 3/10)))
      (* (if red p-red (- 1 p-red)) (if sleep p-sleep (- 1 p-sleep))))))

(defparameter *ch15-sleep-hmm*
  (make-hmm :transition '((4/5 1/5) (3/10 7/10))
            :prior '(7/10 3/10)
            :sensor (mapcar #'(lambda (o)
                                (list o (ch15-sleep-likelihood o 0)
                                      (ch15-sleep-likelihood o 1)))
                            '((t t) (t nil) (nil t) (nil nil)))))

(defun ch15-sleep-evidence (observations)
  "The evidence event of the unrolled sleep DBN for the OBSERVATIONS."
  (loop for (red sleep) in observations
        for time from 1
        collect (cons (dbn-slice-variable 'redeyes time) red)
        collect (cons (dbn-slice-variable 'sleepinclass time) sleep)))

(defun ch15-sleep-ask (ask k observations)
  "P(EnoughSleep_K | OBSERVATIONS) by ASK on the sleep DBN unrolled for as
  many slices as there are observations."
  (probability-of t (funcall ask (dbn-slice-variable 'enoughsleep k)
                             (ch15-sleep-evidence observations)
                             (dbn-unroll *ch15-sleep-dbn* (length observations)))))

(defun ch15-sleep-filter (ask observations)
  (ch15-sleep-ask ask (length observations) observations))

(defparameter *ch15-sleep-observations* '((nil nil) (t nil) (t t)))

(defun ch15-sleep-step (p)
  "P(enough sleep) after one more day of red eyes and sleeping in class."
  (let* ((q (+ (* 4/5 p) (* 3/10 (- 1 p))))
         (a (* q (ch15-sleep-likelihood '(t t) 0)))
         (b (* (- 1 q) (ch15-sleep-likelihood '(t t) 1))))
    (/ a (+ a b))))

;;; The Kalman filter variance

(defun ch15-kalman-variances (sigma-x sigma-z n)
  "The variances of the one-dimensional random-walk Kalman filter after
  each of N observations."
  (mapcar #'(lambda (estimate) (first (first (cdr estimate))))
          (kalman-filter (make-kalman-model :transition '((1)) :sensor '((1))
                                            :transition-noise (list (list sigma-x))
                                            :sensor-noise (list (list sigma-z)))
                         '(0) '((1d0)) (make-list n :initial-element 0))))

(defun ch15-variance-fixed-point (sigma-x sigma-z)
  "The positive root of s = (s + sx) sz / (s + sx + sz), i.e. of
  s^2 + sx s - sx sz = 0."
  (/ (+ (- sigma-x) (sqrt (+ (* sigma-x sigma-x) (* 4 sigma-x sigma-z)))) 2))

;;; Variable elimination in a given order, reporting the size (in
;;; variables) of the largest factor formed

(defun ch15-eliminate (query e bn order)
  "P(QUERY = T | E) by eliminating the variables of ORDER in that order,
  and the number of variables of the largest factor formed."
  (let ((factors (mapcar #'(lambda (node) (make-bn-factor node e))
                         (bayes-net-nodes bn)))
        (largest 0))
    (dolist (v order)
      (setf largest
            (max largest
                 (length (remove-duplicates
                          (loop for f in factors
                                when (member v (factor-variables f))
                                  append (factor-variables f))))))
      (setf factors (sum-out v factors)))
    (let* ((product (pointwise-product factors))
           (p-true (factor-value product (list (cons query t))))
           (p-false (factor-value product (list (cons query nil)))))
      (values (/ p-true (+ p-true p-false)) largest))))

(defun ch15-umbrella-orders (k)
  "Elimination of Rain_0 ... Rain_k-1 in forward and in backward order on
  the umbrella DBN unrolled for K slices, with the umbrella seen every day:
  the two posteriors of Rain_k, the one of ELIMINATION-ASK, and the two
  largest factor sizes."
  (let* ((bn (dbn-unroll *umbrella-dbn* k))
         (query (dbn-slice-variable 'rain k))
         (e (loop for i from 1 to k
                  collect (cons (dbn-slice-variable 'umbrella i) t)))
         (order (loop for i from 0 below k
                      collect (dbn-slice-variable 'rain i))))
    (multiple-value-bind (p-forward size-forward) (ch15-eliminate query e bn order)
      (multiple-value-bind (p-backward size-backward)
          (ch15-eliminate query e bn (reverse order))
        (list p-forward p-backward
              (probability-of t (elimination-ask query e bn))
              size-forward size-backward)))))

(deftest exercises-ch15
  "Test the exercises of chapter 15"

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_2
  "ch15-ex02: filtering with umbrellas rises to a fixed point, prediction to 0.5"
  ((setq ch15-fixed-point
         (ch15-bisect #'(lambda (p) (- (ch15-umbrella-step p) p)) 0.5d0 1d0)))
  ((loop for n from 1 to 30
         collect (first (hmm-filter *umbrella-hmm*
                                    (make-list n :initial-element t))))
   (and (ch15-increasing-p *)
        (approximately-equal (car (last *)) ch15-fixed-point 1e-4)))
  ((let ((f (hmm-filter *umbrella-hmm* '(t t))))
     (loop repeat 20
           collect (first (setf f (hmm-predict *umbrella-hmm* f)))))
   (and (ch15-increasing-p (mapcar #'(lambda (p) (- (abs (- p 0.5)))) *))
        (approximately-equal (car (last *)) 0.5 1e-3)))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_3
  "ch15-ex03: divide-and-conquer smoothing equals forward-backward"
  ((progn #+sbcl (setf *random-state* (sb-ext:seed-random-state 42))
          (loop for n from 1 to 9
                always (loop repeat 3
                             always (let ((ev (ch15-random-evidence n)))
                                      (approximately-equal
                                       (ch15-dc-forward-backward *umbrella-hmm* ev)
                                       (forward-backward *umbrella-hmm* ev)
                                       1e-4)))))
   t)
  ((every #'(lambda (ev)
              (equal (ch15-dc-forward-backward *ch15-sleep-hmm* ev)
                     (forward-backward *ch15-sleep-hmm* ev)))
          '(((t t)) ((nil nil) (t nil) (t t)) ((t t) (nil t) (t nil) (t t) (nil nil))))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_4
  "ch15-ex04: the most likely state of each step can make an impossible sequence"
  ((setq ch15-smoothed-path
         (mapcar #'ch15-argmax (forward-backward *ch15-forbidden-hmm* '(o o)))))
  ((ch15-path-probability *ch15-forbidden-hmm* ch15-smoothed-path) 0)
  ((ch15-path-probability *ch15-forbidden-hmm*
                          (hmm-viterbi *ch15-forbidden-hmm* '(o o)))
   (plusp *))
  ((let ((paths (loop for a below 5 nconc (loop for b below 5 collect (list a b)))))
     (= (ch15-path-probability *ch15-forbidden-hmm*
                               (hmm-viterbi *ch15-forbidden-hmm* '(o o)))
        (reduce #'max (mapcar #'(lambda (p) (ch15-path-probability
                                             *ch15-forbidden-hmm* p))
                              paths))))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_5
  "ch15-ex05: the unnormalized forward message gives the likelihood"
  ((ch15-likelihood *umbrella-hmm* '(t t nil t))
   (approximately-equal
    * (ch15-chain-likelihood (dbn-unroll *umbrella-dbn* 4) 'umbrella '(t t nil t))
    1e-5))
  "With exact rationals, on the sleep model, against the sum over all the"
  "hidden variables of the unrolled network:"
  ((ch15-likelihood *ch15-sleep-hmm* *ch15-sleep-observations*)
   (= * (enumerate-all (bayes-net-nodes (dbn-unroll *ch15-sleep-dbn* 3))
                       (ch15-sleep-evidence *ch15-sleep-observations*))))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_15
  "ch15-ex15: the sleep DBN and its four-symbol HMM filter alike"
  ((every #'(lambda (observations)
              (= (ch15-sleep-filter #'enumeration-ask observations)
                 (first (hmm-filter *ch15-sleep-hmm* observations))))
          '(((t t)) ((nil nil) (t nil)) ((nil nil) (t nil) (t t))
            ((t nil) (nil t) (nil t) (t t))))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_16
  "ch15-ex16: the sleep DBN and its four-symbol HMM filter alike"
  ((every #'(lambda (observations)
              (= (ch15-sleep-filter #'elimination-ask observations)
                 (first (hmm-filter *ch15-sleep-hmm* observations))))
          '(((nil t)) ((t t) (t t)) ((nil nil) (t nil) (t t))))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_17
  "ch15-ex17: filtering and smoothing the sleep DBN by enumeration and elimination"
  ((loop for k from 1 to 3
         for observations = (subseq *ch15-sleep-observations* 0 k)
         always (= (ch15-sleep-filter #'enumeration-ask observations)
                   (ch15-sleep-filter #'elimination-ask observations)))
   t)
  ((setq ch15-smoothed
         (loop for k from 1 to 3
               collect (ch15-sleep-ask #'enumeration-ask k
                                       *ch15-sleep-observations*))))
  ((loop for k from 1 to 3
         collect (ch15-sleep-ask #'elimination-ask k *ch15-sleep-observations*))
   (equal * ch15-smoothed))
  ((mapcar #'first (forward-backward *ch15-sleep-hmm* *ch15-sleep-observations*))
   (equal * ch15-smoothed))
  ((third ch15-smoothed)
   (= * (ch15-sleep-filter #'enumeration-ask *ch15-sleep-observations*)))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_18
  "ch15-ex18: red eyes and sleep every day: filtering converges to a fixed point"
  ((setq ch15-sleep-fixed-point
         (ch15-bisect #'(lambda (p) (- (ch15-sleep-step p) p)) 0d0 1d0)))
  ((float (first (hmm-filter *ch15-sleep-hmm* (make-list 40 :initial-element '(t t))))
          1d0)
   (approximately-equal * ch15-sleep-fixed-point 1e-6))
  ((loop for n from 1 to 5
         collect (ch15-sleep-filter #'elimination-ask
                                    (make-list n :initial-element '(t t))))
   (and (equal * (loop for n from 1 to 5
                       collect (first (hmm-filter *ch15-sleep-hmm*
                                                  (make-list n :initial-element '(t t))))))
        (ch15-increasing-p (mapcar #'(lambda (p)
                                       (- (abs (- p ch15-sleep-fixed-point))))
                                   (rest *))
                           0)))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_14
  "ch15-ex14: the Kalman variance converges to the root of its fixed-point equation"
  ((every #'(lambda (noises)
              (destructuring-bind (sx sz) noises
                (approximately-equal (car (last (ch15-kalman-variances sx sz 200)))
                                     (ch15-variance-fixed-point sx sz)
                                     1e-6)))
          '((1d0 1d0) (2d0 1d0) (1d0 4d0) (0.5d0 3d0) (0.01d0 1d0)))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_20
  "ch15-ex20: forward and backward elimination orders on the umbrella DBN"
  ((mapcar #'ch15-umbrella-orders '(3 4 5 6))
   (every #'(lambda (row)
              (destructuring-bind (pf pb pe sf sb) row
                (and (approximately-equal pf pb 1e-5)
                     (approximately-equal pf pe 1e-5)
                     ;; the largest factor does not grow with the slices
                     (= sf (fourth (first *)))
                     (= sb (fifth (first *)))
                     (<= sf 3) (<= sb 3))))
          *))
  )
