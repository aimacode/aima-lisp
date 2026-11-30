;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/algorithms/random-variables.lisp

;;;; Sampling from Common Distributions, and Discrete Distributions

;;; A discrete distribution is an alist of (value . probability) pairs.
;;; These functions are shared by the inference, filtering, generative
;;; and learning code of Parts IV and V.

(defun normalize-distribution (distribution)
  "Scale the probabilities of an alist distribution so that they sum to 1."
  (let ((total (reduce #'+ distribution :key #'cdr)))
    (mapcar #'(lambda (pair)
                (cons (car pair)
                      (if (zerop total) 0 (/ (cdr pair) total))))
            distribution)))

(defun normalize-vector (numbers)
  "Scale a list of non-negative numbers so that they sum to 1."
  (let ((total (reduce #'+ numbers)))
    (mapcar #'(lambda (x) (if (zerop total) 0 (/ x total))) numbers)))

(defun probability-of (value distribution)
  "The probability of VALUE in an alist distribution (0 if absent)."
  (or (cdr (assoc value distribution :test #'equal)) 0))

(defun sample-categorical (distribution)
  "Sample a value from an alist distribution, whose probabilities need
  not be normalized."
  (let ((total (reduce #'+ distribution :key #'cdr)))
    (if (<= total 0)
        (car (random-element distribution))
      (let ((r (random (float total 1.0d0))))
        (dolist (pair distribution (car (last distribution)))
          (when (< r (cdr pair))
            (return (car pair)))
          (decf r (cdr pair)))))))

(defun sample-boolean (p)
  "Return T with probability P, and NIL otherwise."
  (< (random 1.0d0) p))

(defun random-real (low high)
  "A sample of the uniform distribution on [LOW, HIGH)."
  (+ low (random (float (- high low) 1.0d0))))

(defun sample-gaussian (&optional (mean 0) (sd 1))
  "A sample of the normal distribution, by the Box-Muller transform."
  (let ((u1 (- 1 (random 1.0d0)))        ; in (0, 1], so its log is finite
        (u2 (random 1.0d0)))
    (+ mean (* sd (sqrt (* -2 (log u1))) (cos (* 2 pi u2))))))

(defun sample-exponential (rate)
  "A sample of the exponential distribution with the given rate."
  (/ (- (log (- 1 (random 1.0d0)))) rate))

(defun sample-laplace (&optional (mean 0) (scale 1))
  "A sample of the Laplace (double exponential) distribution."
  (let ((u (- (random 1.0d0) 0.5d0)))
    (- mean (* scale (signum u) (log (- 1 (* 2 (abs u))))))))

(defun sample-poisson (mean)
  "A sample of the Poisson distribution with the given MEAN (Knuth's
  method, for moderate values of the mean)."
  (let ((limit (exp (- mean)))
        (k 0)
        (p (random 1.0d0)))
    (loop while (> p limit)
          do (incf k)
             (setf p (* p (random 1.0d0))))
    k))

(defun weighted-sample-with-replacement (n samples weights)
  "Draw N elements of the list SAMPLES, each chosen with probability
  proportional to its weight in the list WEIGHTS; a binary search on the
  cumulative weights makes each draw take O(log N) time."
  (let* ((items (coerce samples 'vector))
         (m (length items))
         (cumulative (make-array m))
         (total 0))
    (loop for w in weights for i from 0
          do (incf total w)
             (setf (aref cumulative i) total))
    (loop repeat n
          collect (if (<= total 0)
                      (aref items (random m))
                    (let ((r (random (float total 1.0d0)))
                          (low 0)
                          (high (- m 1)))
                      ;; find the first index whose cumulative weight exceeds r
                      (loop while (< low high)
                            do (let ((mid (floor (+ low high) 2)))
                                 (if (> (aref cumulative mid) r)
                                     (setf high mid)
                                   (setf low (+ mid 1)))))
                      (aref items low))))))

(defun gaussian-density (x mean sd)
  "The density of the normal distribution N(MEAN, SD^2) at X."
  (/ (exp (- (/ (square (- x mean)) (* 2 (square sd)))))
     (* sd (sqrt (* 2 pi)))))

(defun approximately-equal (x y &optional (tolerance 1e-3))
  "Are X and Y equal, up to TOLERANCE on every number?  X and Y may be
  numbers or trees (e.g., alists or lists of vectors) with numbers as leaves."
  (cond ((and (numberp x) (numberp y)) (<= (abs (- x y)) tolerance))
        ((and (consp x) (consp y))
         (and (approximately-equal (car x) (car y) tolerance)
              (approximately-equal (cdr x) (cdr y) tolerance)))
        (t (equal x y))))
