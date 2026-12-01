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

;;; HMMs in matrix form, with any number of states and evidence symbols:
;;; A[i,j] = P(X_t+1 = j | X_t = i) and B[i,o] = P(E_t = o | X_t = i).

(defun ch15-matrix-filter (a b prior observations)
  "The filtered distributions (vectors) after each of the OBSERVATIONS."
  (let* ((n (length prior))
	 (f (coerce prior 'vector))
	 (out nil))
    (dolist (o observations (nreverse out))
      (let ((g (make-array n :initial-element 0d0)))
	(dotimes (i n)
	  (let ((fi (aref f i)))
	    (unless (zerop fi)
	      (dotimes (j n)
		(let ((aij (aref a i j)))
		  (unless (zerop aij)
		    (incf (aref g j) (* fi aij))))))))
	(dotimes (j n)
	  (setf (aref g j) (* (aref g j) (aref b j o))))
	(let ((total (reduce #'+ g)))
	  (dotimes (j n)
	    (setf (aref g j) (/ (aref g j) total))))
	(setf f g)
	(push g out)))))

(defun ch15-vector-argmax (v)
  (let ((best 0))
    (dotimes (i (length v) best)
      (when (> (aref v i) (aref v best))
	(setf best i)))))

(defun ch15-sample-index (matrix row)
  "Draw a column index of MATRIX with the probabilities of ROW."
  (let ((r (random 1d0))
	(last-positive 0))
    (dotimes (j (array-dimension matrix 1) last-positive)
      (let ((p (aref matrix row j)))
	(when (plusp p)
	  (setf last-positive j)
	  (decf r p)
	  (when (minusp r)
	    (return j)))))))

;;; A small maze: # walls, the robot on the . cells; the sensor reports the
;;; four wall bits (up, down, left, right), each wrong with probability
;;; epsilon.

(defparameter *ch15-maze* '("#######"
			    "#.....#"
			    "#.#.#.#"
			    "#.....#"
			    "#######"))

(defparameter *ch15-maze-moves* '((-1 0) (1 0) (0 -1) (0 1)))

(defun ch15-maze-free-p (r c)
  (char= (char (nth r *ch15-maze*) c) #\.))

(defun ch15-maze-cells ()
  (loop for row in *ch15-maze* for r from 0
	nconc (loop for c below (length row)
		    when (ch15-maze-free-p r c) collect (list r c))))

(defun ch15-maze-walls (cell)
  (mapcar #'(lambda (m) (not (ch15-maze-free-p (+ (first cell) (first m))
					     (+ (second cell) (second m)))))
	  *ch15-maze-moves*))

(defun ch15-wall-symbols ()
  "The 16 possible readings of the four wall bits."
  (let ((symbols '(nil)))
    (dotimes (k 4 symbols)
      (setf symbols (loop for s in symbols nconc (list (cons t s) (cons nil s)))))))

(defun ch15-maze-hmm (epsilon)
  "Return the cells, A, B and the index of the true reading of each cell."
  (let* ((cells (ch15-maze-cells))
	 (n (length cells))
	 (symbols (ch15-wall-symbols))
	 (a (make-array (list n n) :initial-element 0d0))
	 (b (make-array (list n (length symbols)) :initial-element 0d0)))
    (loop for cell in cells for i from 0
	  do (let ((neighbours
		     (loop for m in *ch15-maze-moves*
			   for next = (list (+ (first cell) (first m))
					    (+ (second cell) (second m)))
			   when (ch15-maze-free-p (first next) (second next))
			     collect (position next cells :test #'equal))))
	       (dolist (j neighbours)
		 (setf (aref a i j) (/ 1d0 (length neighbours)))))
	     (let ((walls (ch15-maze-walls cell)))
	       (loop for s in symbols for o from 0
		     do (let ((wrong (count nil (mapcar #'eq walls s))))
			  (setf (aref b i o)
				(* (expt epsilon wrong)
				   (expt (- 1 epsilon) (- 4 wrong))))))))
    (values cells a b
	    (mapcar #'(lambda (cell)
			(position (ch15-maze-walls cell) symbols :test #'equal))
		    cells))))

(defun ch15-maze-final-filter (epsilon path)
  "The filtered distribution after the true readings along PATH (cells)."
  (multiple-value-bind (cells a b true-symbol) (ch15-maze-hmm epsilon)
    (let ((observations
	    (mapcar #'(lambda (cell)
			(nth (position cell cells :test #'equal) true-symbol))
		    path))
	  (prior (make-list (length cells)
			    :initial-element (/ 1d0 (length cells)))))
      (car (last (ch15-matrix-filter a b prior observations))))))

;;; An n x m grid robot with state (x y heading): it keeps its heading with
;;; probability KEEP, otherwise (or at a wall) it picks a new one at random;
;;; the sensor reports the true cell with probability .1, each of the 8
;;; around it with .05, each of the 16 around those with .025, and nothing
;;; otherwise (readings off the grid are also nothing).

(defparameter *ch15-headings* '((0 1) (1 0) (0 -1) (-1 0)))

(defun ch15-heading-index (n m x y h)
  (declare (ignore n))
  (+ (* x m 4) (* y 4) h))

(defun ch15-grid-heading-hmm (n m keep)
  "Return A and B; the evidence symbols are the n*m cells, x-major, and
  then nothing."
  (let* ((size (* n m 4))
	 (a (make-array (list size size) :initial-element 0d0))
	 (b (make-array (list size (+ (* n m) 1)) :initial-element 0d0)))
    (dotimes (x n)
      (dotimes (y m)
	(dotimes (h 4)
	  (flet ((inside (d)
		   (let ((step (nth d *ch15-headings*)))
		     (and (< -1 (+ x (first step)) n)
			  (< -1 (+ y (second step)) m)))))
	    (let* ((i (ch15-heading-index n m x y h))
		   (options (remove-if-not #'inside '(0 1 2 3)))
		   (weights (if (inside h)
				(mapcar #'(lambda (d)
					    (+ (/ (- 1d0 keep) (length options))
					       (if (= d h) keep 0d0)))
					options)
			      (mapcar #'(lambda (d) (declare (ignore d))
					  (/ 1d0 (length options)))
				      options))))
	      (loop for d in options for w in weights
		    do (let ((step (nth d *ch15-headings*)))
			 (incf (aref a i (ch15-heading-index
					  n m (+ x (first step)) (+ y (second step)) d))
			       w)))
	      (let ((total 0d0))
		(dotimes (cx n)
		  (dotimes (cy m)
		    (let ((p (case (max (abs (- cx x)) (abs (- cy y)))
			       (0 0.1d0) (1 0.05d0) (2 0.025d0) (t 0d0))))
		      (setf (aref b i (+ (* cx m) cy)) p)
		      (incf total p))))
		(setf (aref b i (* n m)) (- 1d0 total))))))))
    (values a b)))

(defun ch15-track-error (n m a b steps)
  "Simulate STEPS moves and readings of the grid robot from a random state,
  filter them, and return the mean Manhattan distance between the true cell
  and the mode of the filtered location, after the first 5 steps."
  (let* ((size (* n m 4))
	 (prior (make-list size :initial-element (/ 1d0 size)))
	 (state (random size))
	 (cells nil)
	 (observations nil))
    (dotimes (k steps)
      (setf state (ch15-sample-index a state))
      (push (list (floor state (* m 4)) (floor (mod state (* m 4)) 4)) cells)
      (push (ch15-sample-index b state) observations))
    (setf cells (nreverse cells) observations (nreverse observations))
    (let ((errors
	    (loop for f in (ch15-matrix-filter a b prior observations)
		  for (x y) in cells
		  collect (let ((location (make-array (* n m) :initial-element 0d0)))
			    (dotimes (s size)
			      (incf (aref location (floor s 4)) (aref f s)))
			    (let ((mode (ch15-vector-argmax location)))
			      (+ (abs (- (floor mode m) x))
				 (abs (- (mod mode m) y))))))))
      (/ (reduce #'+ (nthcdr 5 errors)) (- steps 5)))))

(defun ch15-mean-track-error (keep runs seed)
  "The mean of CH15-TRACK-ERROR over RUNS seeded runs of 40 steps on 6x6."
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl (declare (ignore seed))
  (multiple-value-bind (a b) (ch15-grid-heading-hmm 6 6 keep)
    (/ (loop repeat runs sum (ch15-track-error 6 6 a b 40)) runs)))

;;; The vacuum robot in a room (MAZE-HMM): the room of the exercises, the
;;; square of a state (a cell, or a (cell heading) list), and the error of
;;; a path of states against the true one.

(defparameter *ch15-room* '("##################"
			    "#....#.....##....#"
			    "#.##...#.#....#..#"
			    "#..#.#...#.##...##"
			    "#....#.#......#..#"
			    "##################"))

(defun ch15-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl (declare (ignore seed))
  seed)

(defun ch15-cell (state)
  (if (consp (first state)) (first state) state))

(defun ch15-mean (numbers)
  (/ (reduce #'+ numbers) (length numbers)))

(defun ch15-path-error (path path-states true true-states)
  "Mean Manhattan distance between the squares of the state indices PATH
  (of a model with states PATH-STATES) and TRUE (with TRUE-STATES)."
  (ch15-mean (mapcar #'(lambda (i j)
			 (let ((a (ch15-cell (nth i path-states)))
			       (b (ch15-cell (nth j true-states))))
			   (+ (abs (- (first a) (first b)))
			      (abs (- (second a) (second b))))))
		     path true)))

(defun ch15-localisation-error (hmm states true evidence)
  "Mean error of the most likely square of the filtered distribution."
  (let ((f (hmm-prior hmm)))
    (ch15-mean (mapcar #'(lambda (x e)
			   (setf f (hmm-forward hmm f e))
			   (ch15-path-error (list (ch15-argmax f)) states
					    (list x) states))
		       true evidence))))

(defun ch15-excess-localisation-error (bias seeds &optional (epsilon 0.2d0)
						     (steps 30))
  "Mean localisation error of the fixed HMM (uniform prior, random walk)
  minus that of the true model, for a robot that starts in the northwest
  of the room and moves southeast with probability BIAS, over SEEDS."
  (multiple-value-bind (fixed states) (maze-hmm *ch15-room* epsilon)
    (let* ((robot (maze-hmm *ch15-room* epsilon :policy :southeast :bias bias))
	   (northwest (mapcar #'(lambda (cell)
				  (if (and (<= (first cell) 2) (<= (second cell) 8))
				      1d0 0d0))
			      states))
	   (true-model (make-hmm :transition (hmm-transition robot)
				 :sensor (hmm-sensor robot)
				 :prior (normalize-vector northwest))))
      (ch15-mean
       (mapcar #'(lambda (seed)
		   (ch15-seed seed)
		   (multiple-value-bind (true evidence)
		       (hmm-sample robot steps northwest)
		     (- (ch15-localisation-error fixed states true evidence)
			(ch15-localisation-error true-model states true evidence))))
	       seeds)))))

(defun ch15-heading-errors (seeds)
  "For the bump-and-turn robot, the Viterbi path errors with the model that
  knows the heading and with the random-walk model, over SEEDS."
  (multiple-value-bind (bump bump-states) (maze-hmm *ch15-room* 0.2d0 :policy :bump)
    (multiple-value-bind (walk walk-states) (maze-hmm *ch15-room* 0.2d0)
      (let ((with-heading nil) (without nil))
	(dolist (seed seeds (list (ch15-mean with-heading) (ch15-mean without)))
	  (ch15-seed seed)
	  (multiple-value-bind (true evidence) (hmm-sample bump 30)
	    (push (ch15-path-error (hmm-viterbi bump evidence) bump-states
				   true bump-states)
		  with-heading)
	    (push (ch15-path-error (hmm-viterbi walk evidence) walk-states
				   true bump-states)
		  without)))))))

(defun ch15-policy-observer (seeds &optional (steps 40))
  "For each of the three policies (random walk, southeast with bias .9,
  bump and turn), sample runs over SEEDS, identify the policy as the block of
  largest posterior in the filtered mixture, and track the robot with
  Viterbi on the true policy and on the identified one.  Return the number
  of runs identified right for each policy, and the mean errors of the
  tracking with the known and with the identified policy."
  (let* ((policies (list (multiple-value-list (maze-hmm *ch15-room* 0.2d0))
			 (multiple-value-list
			  (maze-hmm *ch15-room* 0.2d0 :policy :southeast :bias 0.9d0))
			 (multiple-value-list
			  (maze-hmm *ch15-room* 0.2d0 :policy :bump))))
	 (identified nil) (known nil) (guessed nil))
    (multiple-value-bind (observer blocks) (hmm-mixture (mapcar #'first policies))
      (loop for (robot robot-states) in policies
	    for k from 0
	    do (push (loop for seed in seeds
			   count (progn
				   (ch15-seed seed)
				   (multiple-value-bind (true evidence)
				       (hmm-sample robot steps)
				     (let* ((f (hmm-filter observer evidence))
					    (posterior
					      (loop for j below 3
						    collect (loop for p in f
								  for b in blocks
								  when (= (car b) j) sum p)))
					    (best (ch15-argmax posterior))
					    (model (nth best policies)))
				       (push (ch15-path-error (hmm-viterbi robot evidence)
							      robot-states true robot-states)
					     known)
				       (push (ch15-path-error (hmm-viterbi (first model) evidence)
							      (second model) true robot-states)
					     guessed)
				       (= best k)))))
		     identified)))
    (list (nreverse identified) (ch15-mean known) (ch15-mean guessed))))

;;;; Helpers for the values of the community answers

(defparameter *ch15-answer-forbidden-hmm*
  (make-hmm :transition '((0 2/5 3/5 0 0) (0 1 0 0 0) (0 0 0 1/2 1/2) (0 0 0 1 0) (0 0 0 0 1))
            :sensor '((o 1 1 1 1 1))
            :prior '(1 0 0 0 0))
  "The chain of the community answer of exercise 15.4, states S, A, B, C,
  D: from S to A (0.4), which stays, or to B (0.6), which splits evenly
  between C and D; the sensor tells nothing.")

(defun ch15-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

(defun ch15-sleep-matrices (stay change)
  "The transition matrix and the sensor matrix (rows enough sleep and not,
  columns the symbols TT, TF, FT, FF of (red eyes, sleeps in class))."
  (list (list (list stay (- 1 stay)) (list change (- 1 change)))
	(loop for state in '(0 1)
	      collect (mapcar #'(lambda (o) (ch15-sleep-likelihood o state))
			      '((t t) (t nil) (nil t) (nil nil))))))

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
  "As in the community answer: the filtered values, the fixed point and the"
  "forecasts from P(R2 | u1, u2)"
  ((loop for n from 1 to 3
	 collect (ch15-round (first (hmm-filter *umbrella-hmm* (make-list n :initial-element t))) 3))
   '(818/1000 883/1000 895/1000))
  ((list (ch15-round ch15-fixed-point 4) (/ (+ -0.05d0 (sqrt 0.3049d0)) 0.56d0))
   (and (= (first *) 8967/10000) (approximately-equal (second *) ch15-fixed-point 1e-9)))
  ((let ((f (hmm-filter *umbrella-hmm* '(t t))))
     (cons (ch15-round (first f) 4)
	   (loop repeat 8 collect (ch15-round (first (setf f (hmm-predict *umbrella-hmm* f))) 4))))
   '(8834/10000 6533/10000 5613/10000 5245/10000 5098/10000 5039/10000 5016/10000 5006/10000
     5003/10000))
  ((let ((f (hmm-filter *umbrella-hmm* '(t t))))
     (loop for k from 1 to 20
	   always (approximately-equal (first (setf f (hmm-predict *umbrella-hmm* f)))
				       (+ 0.5 (* 0.38336 (expt 0.4 k))) 1e-5)))
   t)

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
  "The chain of the community answer: the smoothed distributions, the"
  "impossible path B, A of their modes, and the Viterbi path A, A of"
  "probability 0.4"
  ((forward-backward *ch15-answer-forbidden-hmm* '(o o))
   '((0 2/5 3/5 0 0) (0 2/5 0 3/10 3/10)))
  ((mapcar #'ch15-argmax (forward-backward *ch15-answer-forbidden-hmm* '(o o))) '(2 1))
  ((ch15-path-probability *ch15-answer-forbidden-hmm* '(2 1)) 0)
  ((let ((path (hmm-viterbi *ch15-answer-forbidden-hmm* '(o o))))
     (list path (ch15-path-probability *ch15-answer-forbidden-hmm* path)))
   '((1 1) 2/5))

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
  "As in the community answer: L(u1) = 0.55, L(u1, u2) = 0.3515"
  ((list (ch15-likelihood *umbrella-hmm* '(t)) (ch15-likelihood *umbrella-hmm* '(t t)))
   (approximately-equal * '(0.55 0.3515) 1e-6))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_15
  "ch15-ex15: the sleep DBN and its four-symbol HMM filter alike"
  ((every #'(lambda (observations)
              (= (ch15-sleep-filter #'enumeration-ask observations)
                 (first (hmm-filter *ch15-sleep-hmm* observations))))
          '(((t t)) ((nil nil) (t nil)) ((nil nil) (t nil) (t t))
            ((t nil) (nil t) (nil t) (t t))))
   t)
  "As in the community answer: the matrices, with the symbols (red, class)"
  "= TT, TF, FT, FF"
  ((ch15-sleep-matrices 4/5 3/10)
   '(((4/5 1/5) (3/10 7/10)) ((1/50 9/50 2/25 18/25) (21/100 49/100 9/100 21/100))))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_16
  "ch15-ex16: the sleep DBN and its four-symbol HMM filter alike"
  ((every #'(lambda (observations)
              (= (ch15-sleep-filter #'elimination-ask observations)
                 (first (hmm-filter *ch15-sleep-hmm* observations))))
          '(((nil t)) ((t t) (t t)) ((nil nil) (t nil) (t t))))
   t)
  "As in the community answer"
  ((ch15-sleep-matrices 4/5 1/5)
   '(((4/5 1/5) (1/5 4/5)) ((1/50 9/50 2/25 18/25) (21/100 49/100 9/100 21/100))))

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
  "As in the community answer: the filtered and the smoothed values"
  ((list (loop for k from 1 to 3
	       collect (ch15-round (ch15-sleep-filter #'enumeration-ask
						      (subseq *ch15-sleep-observations* 0 k))
				   4))
	 (mapcar #'(lambda (p) (ch15-round p 4)) ch15-smoothed))
   '((8643/10000 5010/10000 1045/10000) (7277/10000 2757/10000 1045/10000)))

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
  "As in the community answer: the filtered values from P(es_0) = 0.7, and"
  "the fixed point (0.143 - sqrt(0.018169)) / 0.19"
  ((loop for n from 1 to 4
	 collect (ch15-round (first (hmm-filter *ch15-sleep-hmm* (make-list n :initial-element '(t t))))
			     4))
   '(1503/10000 541/10000 442/10000 433/10000))
  ((list (ch15-round ch15-sleep-fixed-point 4)
	 (/ (- 0.143d0 (sqrt 0.018169d0)) 0.19d0))
   (and (= (first *) 432/10000)
	(approximately-equal (second *) ch15-sleep-fixed-point 1e-9)))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_14
  "ch15-ex14: the Kalman variance converges to the root of its fixed-point equation"
  ((every #'(lambda (noises)
              (destructuring-bind (sx sz) noises
                (approximately-equal (car (last (ch15-kalman-variances sx sz 200)))
                                     (ch15-variance-fixed-point sx sz)
                                     1e-6)))
          '((1d0 1d0) (2d0 1d0) (1d0 4d0) (0.5d0 3d0) (0.01d0 1d0)))
   t)
  "As in the community answer: sigma_t^2 from sigma_0^2 = 1 at t = 1, 2,"
  "3, 5, 10, and the limit"
  ((mapcar #'(lambda (entry)
	       (destructuring-bind (sx sz digits) entry
		 (let ((v (ch15-kalman-variances sx sz 10)))
		   (mapcar #'(lambda (x) (ch15-round x digits))
			   (list (nth 0 v) (nth 1 v) (nth 2 v) (nth 4 v) (nth 9 v)
				 (ch15-variance-fixed-point sx sz))))))
	   '((1d0 1d0 3) (4d0 1d0 3) (1d0 4d0 3) (0.01d0 1d0 3) (1d0 0.01d0 5)))
   '((667/1000 625/1000 619/1000 618/1000 618/1000 618/1000)
     (833/1000 829/1000 828/1000 828/1000 828/1000 828/1000)
     (1333/1000 1474/1000 1528/1000 1557/1000 1562/1000 1562/1000)
     (502/1000 339/1000 259/1000 181/1000 120/1000 95/1000)
     (995/100000 990/100000 990/100000 990/100000 990/100000 990/100000)))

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
  "As in the community answer: P(r3 | u1, u2, u3) = 0.8945, and in the"
  "forward order products of at most 2 variables; the answer counts the"
  "factors left after each step, which have at most 2 variables in both"
  "orders, while here the size is that of the product formed before summing"
  "out, 3 in the backward order"
  ((ch15-umbrella-orders 3)
   (and (approximately-equal (first *) 0.8945 1e-4) (= (fourth *) 2) (= (fifth *) 3)))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_6
  "ch15-ex06: perfect sensing singles out one cell, and small noise keeps"
  "it as the posterior mode"
  ((setq ch15-maze-path '((1 1) (1 2) (1 3) (2 3))))
  ((ch15-maze-final-filter 0d0 ch15-maze-path)
   (= 1 (count-if #'plusp *)))
  ((let ((exact (ch15-vector-argmax (ch15-maze-final-filter 0d0 ch15-maze-path))))
     (loop for epsilon in '(0.01d0 0.001d0)
	   always (= (ch15-vector-argmax (ch15-maze-final-filter epsilon ch15-maze-path))
		     exact)))
   t)
  "As in the community answer: P((2, 3) | e) for epsilon = 0.2, 0.1, 0.01,"
  "0.001"
  ((mapcar #'(lambda (epsilon)
	       (aref (ch15-maze-final-filter epsilon ch15-maze-path)
		     (position '(2 3) (ch15-maze-cells) :test #'equal)))
	   '(0.2d0 0.1d0 0.01d0 0.001d0))
   (approximately-equal * '(0.7207 0.8569 0.9851 0.9985) 1e-4))
  ((every #'(lambda (row) (approximately-equal (reduce #'+ row) 1 1e-9))
	  (multiple-value-bind (cells a) (ch15-maze-hmm 0.01d0)
	    (loop for i below (length cells)
		  collect (loop for j below (length cells) collect (aref a i j)))))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_10
  "ch15-ex10: filtering the grid robot with heading (keep .8) stays near the"
  "true cell, mean error over 8 seeded runs well below a fixed guess (3)"
  ((multiple-value-bind (a b) (ch15-grid-heading-hmm 6 6 0.8d0)
     (and (loop for i below 144
		always (approximately-equal
			(loop for j below 144 sum (aref a i j)) 1 1e-9))
	  (loop for i below 144
		always (approximately-equal
			(loop for o below 37 sum (aref b i o)) 1 1e-9))))
   t)
  ((ch15-mean-track-error 0.8d0 8 10) (<= * 2.5))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_11
  "ch15-ex11: the same with keep .7"
  ((ch15-mean-track-error 0.7d0 8 11) (<= * 2.5))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_7
  "ch15-ex07: the fixed HMM loses more against the true model when the"
  "robot moves southeast with bias .9 than when it walks at random"
  "(400 seeded runs each; the difference stays positive on any 400 runs)"
  ((> (ch15-excess-localisation-error 0.9d0 (iota 400))
      (ch15-excess-localisation-error 0d0 (iota 400)))
   t)

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_8
  "ch15-ex08: with the heading in the state, Viterbi tracks the bump-and-turn"
  "robot with less than half the error of the random-walk model (100 runs)"
  ((ch15-heading-errors (iota 100))
   (< (first *) (* 0.5 (second *))))

  ;; 15-Probabilistic-Reasoning-Over-Time/ex_9
  "ch15-ex09: the observer of the mixture of the three policies identifies"
  "the policy in most of 30 runs each, and tracking with the identified"
  "policy costs little more than knowing it"
  ((ch15-policy-observer (iota 30))
   (and (every #'(lambda (n) (>= n 21)) (first *))
	(<= (third *) (+ (second *) 0.5))))
  )

