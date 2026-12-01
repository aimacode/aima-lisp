;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: robotics/test-exercises-ch25.lisp

;;;; Tests of the exercises of chapter 25

(defun ch25-seed (seed)
  #+sbcl (setf *random-state* (sb-ext:seed-random-state seed))
  #-sbcl seed)

;;; One resampling step: N particles drawn uniformly from the states A and
;;; B, weighted by the likelihoods 0.8 and 0.2 of the evidence, and one
;;; particle resampled; the true posterior of A is 0.8.

(defun ch25-binomial (n k)
  (let ((c 1))
    (loop for i from 1 to k
	  do (setf c (/ (* c (+ (- n k) i)) i)))
    c))

(defun ch25-resampled-a-probability (n)
  "P(the resampled particle is A), exactly, summing over the number k of
  particles in A."
  (loop for k from 1 to n
	sum (* (/ (ch25-binomial n k) (expt 2 n))
	       (/ (* 4/5 k) (+ (* 4/5 k) (* 1/5 (- n k)))))))

(defun ch25-resample-once (n)
  (let ((particles (loop repeat n collect (if (< (random 1.0) 0.5) 'a 'b))))
    (first (weighted-sample-with-replacement
	    1 particles (mapcar #'(lambda (p) (if (eq p 'a) 0.8 0.2)) particles)))))

;;; A small map, with the motion and sensor models of the robotics tests

(defparameter *ch25-map*
  (make-array '(6 7) :initial-contents '((0 0 0 0 0 0 0)
					 (0 1 1 0 0 1 0)
					 (0 0 0 0 0 1 0)
					 (0 1 0 0 0 0 0)
					 (0 1 0 1 1 0 0)
					 (0 0 0 0 0 0 1))))

(defun ch25-motion (state v w)
  "Turn W quarter turns clockwise, then move by V, relative to the new
  orientation."
  (let ((orientation (mod (+ (third state) w) 4)))
    (let ((step (rotate-clockwise v orientation)))
      (list (+ (first state) (first step)) (+ (second state) (second step))
	    orientation))))

(defun ch25-sensor (z z*)
  (cond ((= z z*) 0.8) ((<= (abs (- z z*)) 2) 0.05) (t 0)))

(defun ch25-scan (state)
  (loop for j below 4 collect (grid-ray-cast j state *ch25-map*)))

(defun ch25-localize (pose moves n)
  "Run Monte Carlo localization with N particles while the robot, starting
  at POSE, makes the MOVES ((v w) ...), sensing exactly after each; return
  the true final pose and the particles."
  (let ((particles nil))
    (dolist (a moves (values pose particles))
      (setf pose (ch25-motion pose (first a) (second a))
	    particles (monte-carlo-localization a (ch25-scan pose) n #'ch25-motion
						#'ch25-sensor *ch25-map* particles)))))

(deftest exercises-ch25
  "Test the exercises of chapter 25"

  ;; 25-Robotics/ex_1
  "ch25-ex01: the resampled particle follows the exact distribution, which"
  "approaches the posterior as N grows"
  ((mapcar #'ch25-resampled-a-probability '(1 2 3 10 50))
   (and (= (first *) 1/2)
	(loop for (p q) on * while q always (< p q))
	(< (abs (- (car (last *)) 4/5)) 0.01)))
  ((progn
     (ch25-seed 1)
     (loop for n in '(1 2 3 5)
	   always (< (abs (- (/ (loop repeat 4000 count (eq (ch25-resample-once n) 'a)) 4000)
			     (ch25-resampled-a-probability n)))
		     0.03)))
   t)

  ;; 25-Robotics/ex_2
  "ch25-ex02: Monte Carlo localization concentrates the particles at the pose"
  ((progn
     (ch25-seed 2)
     (multiple-value-list
      (ch25-localize '(5 0 0) '(((0 0) 0) ((-1 0) 0) ((-1 0) 0) ((-1 0) 0) ((-1 0) 1))
		     2000)))
   (destructuring-bind (pose particles) *
     (and (equal pose '(2 1 1))
	  (> (/ (count-if #'(lambda (s) (and (= (first s) (first pose))
					     (= (second s) (second pose))))
			  particles)
		(length particles))
	     0.5))))
  )
