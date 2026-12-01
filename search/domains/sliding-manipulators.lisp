;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/domains/sliding-manipulators.lisp

;;;; The Configuration Space of Two Sliding Blocks [Exercises 25.3 and 25.4]

;;; Two square blocks of side 2: A slides along the x-axis and B along the
;;; y-axis, both between -LIMIT and LIMIT, and a configuration (x y) gives the
;;; centres of A, at (x, 0), and of B, at (0, y).  The blocks may touch but
;;; not overlap.  The space is discretised with STEP (exact rationals keep
;;; the positions exact), and the h-cost is a potential, which hill climbing
;;; descends.  The default potential is that of exercise 25.4:
;;; D(A, Goal)^2 + D(B, Goal)^2 + 1 / D(A, B)^2.

(defstructure (sliding-manipulators-problem
	       (:include problem)
	       (:constructor create-sliding-manipulators-problem))
  (step 1/2)
  (limit 10)
  (potential nil))        ; a function of the state, or nil for the default

(defun make-sliding-manipulators-problem (initial goal &key (step 1/2)
						  (limit 10) potential)
  "The problem of moving the blocks from INITIAL to GOAL, (x y) each."
  (create-sliding-manipulators-problem
   :initial-state initial :goal goal :step step :limit limit
   :potential potential))

(defun sliding-manipulators-free-p (state)
  "Do the blocks not overlap (touching is allowed)?"
  (or (>= (abs (first state)) 2) (>= (abs (second state)) 2)))

(defun sliding-manipulators-distance-squared (state)
  "The square of the distance between the closest points of A and B."
  (+ (square (max 0 (- (abs (first state)) 2)))
     (square (max 0 (- (abs (second state)) 2)))))

(defun sliding-manipulators-default-potential (problem state)
  "D(A, Goal)^2 + D(B, Goal)^2 + 1 / D(A, B)^2, infinite when the blocks
  touch."
  (let ((d2 (sliding-manipulators-distance-squared state))
	(goal (problem-goal problem)))
    (if (zerop d2)
	infinity
      (+ (square (- (first state) (first goal)))
	 (square (- (second state) (second goal)))
	 (/ 1 d2)))))

(defun sliding-manipulators-potential (problem state)
  "The potential of the problem at the state."
  (let ((potential (sliding-manipulators-problem-potential problem)))
    (if potential
	(funcall potential state)
      (sliding-manipulators-default-potential problem state))))

(defmethod successors ((problem sliding-manipulators-problem) state)
  "Move A or B by one step, staying on the rods and in free space."
  (let ((step (sliding-manipulators-problem-step problem))
	(limit (sliding-manipulators-problem-limit problem)))
    (loop for move in (list (list step 0) (list (- step) 0)
			    (list 0 step) (list 0 (- step)))
	  for next = (mapcar #'+ state move)
	  when (and (every #'(lambda (c) (<= (abs c) limit)) next)
		    (sliding-manipulators-free-p next))
	  collect (cons move next))))

(defmethod h-cost ((problem sliding-manipulators-problem) state)
  (sliding-manipulators-potential problem state))
