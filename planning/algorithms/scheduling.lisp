;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/algorithms/scheduling.lisp

;;;; Scheduling with Time and Resources: the Critical Path Method

;;; A job-shop scheduling problem has a set of jobs, each a sequence of
;;; actions that must be done in order, and a set of resources.  An action
;;; has a duration, the resources it USEs while it runs (and gives back) and
;;; those it CONSUMEs [Sec. 11.6].  A schedule is a list of (action start end).

(defstructure job-shop-action
  "An action with a duration and resource requirements; USE and CONSUME are
  alists of (resource . amount)."
  name
  (duration 0)
  (use nil)
  (consume nil))

(defstructure job-shop-problem
  "Jobs (lists of action names in their required order), the actions, and
  the resources as an alist of (resource . capacity) [Fig. 11.13]."
  (jobs nil)
  (actions nil)
  (resources nil))

(defun job-shop-find (name problem)
  (find name (job-shop-problem-actions problem)
	:key #'job-shop-action-name :test #'equal))

(defun job-shop-duration (name problem)
  (job-shop-action-duration (job-shop-find name problem)))

(defun job-shop-predecessor (name problem)
  "The action that must immediately precede NAME in its job, or nil."
  (dolist (job (job-shop-problem-jobs problem) nil)
    (let ((tail (member name job :test #'equal)))
      (when tail
	(return (let ((i (position name job :test #'equal)))
		  (if (> i 0) (elt job (1- i)) nil)))))))

;;;; The Critical Path Method (ignoring resources)

(defun critical-path (problem)
  "Compute the earliest and latest start times of each action, ignoring the
  resources [Sec. 11.6.1].  Return the length of the critical path and an
  alist of (action earliest-start latest-start); the slack of an action is
  its latest start minus its earliest start."
  (let ((es nil) (makespan 0) (result nil))
    (dolist (job (job-shop-problem-jobs problem))
      (let ((time 0))
	(dolist (name job)
	  (push (cons name time) es)
	  (incf time (job-shop-duration name problem)))
	(setf makespan (max makespan time))))
    (dolist (job (job-shop-problem-jobs problem))
      (let ((time makespan))
	(dolist (name (reverse job))
	  (decf time (job-shop-duration name problem))
	  (push (list name (cdr (assoc name es :test #'equal)) time) result))))
    (values makespan result)))

;;;; Scheduling with Resource Constraints

(defun job-shop-usage (resource time schedule problem)
  "How much of RESOURCE the actions of SCHEDULE use at TIME."
  (let ((total 0))
    (dolist (entry schedule total)
      (destructuring-bind (name start end) entry
	(when (and (<= start time) (< time end))
	  (incf total (or (cdr (assoc resource
				      (job-shop-action-use (job-shop-find name problem))))
			  0)))))))

(defun job-shop-fits-p (action start schedule problem)
  "Can ACTION start at START without exceeding the reusable resources?"
  (let ((end (+ start (job-shop-action-duration action))))
    (every #'(lambda (need)
	       (let ((capacity (or (cdr (assoc (car need)
					       (job-shop-problem-resources problem)))
				   0))
		     ;; usage only grows when an action starts
		     (times (cons start
				  (remove-if-not #'(lambda (s) (and (< start s) (< s end)))
						 (mapcar #'second schedule)))))
		 (every #'(lambda (time)
			    (<= (+ (cdr need)
				   (job-shop-usage (car need) time schedule problem))
				capacity))
			times)))
	   (job-shop-action-use action))))

(defun job-shop-list-schedule (problem order)
  "Schedule the actions in ORDER (which must respect the jobs), each at the
  earliest time at which its predecessor is done and the resources it uses
  are free.  Return the schedule and its makespan, or :FAIL if a consumable
  resource runs out."
  (let ((schedule nil)
	(consumed nil))
    (dolist (name order)
      (let* ((action (job-shop-find name problem))
	     (previous (job-shop-predecessor name problem))
	     (ready (if previous
			(third (assoc previous schedule :test #'equal))
		      0))
	     (candidates (sort (remove-duplicates
				(cons ready
				      (remove-if #'(lambda (time) (< time ready))
						 (mapcar #'third schedule))))
			       #'<)))
	;; Consumable resources
	(dolist (need (job-shop-action-consume action))
	  (let ((entry (assoc (car need) consumed)))
	    (if entry
		(incf (cdr entry) (cdr need))
	      (push (cons (car need) (cdr need)) consumed))
	    (when (> (cdr (assoc (car need) consumed))
		     (or (cdr (assoc (car need) (job-shop-problem-resources problem)))
			 0))
	      (return-from job-shop-list-schedule :fail))))
	(let ((start (find-if #'(lambda (time)
				  (job-shop-fits-p action time schedule problem))
			      candidates)))
	  (unless start (return-from job-shop-list-schedule :fail))
	  (setf schedule
		(append schedule
			(list (list name start
				    (+ start (job-shop-action-duration action)))))))))
    (values schedule (reduce #'max (mapcar #'third schedule) :initial-value 0))))

(defun minimum-slack-schedule (problem)
  "The greedy minimum slack algorithm [Sec. 11.6.2]: repeatedly schedule,
  among the actions whose predecessors are scheduled, the one with the
  least slack.  Return the schedule and its makespan, or :FAIL."
  (multiple-value-bind (makespan times) (critical-path problem)
    (declare (ignore makespan))
    (let ((order nil)
	  (pending (mapcar #'copy-list (job-shop-problem-jobs problem))))
      (loop while (some #'identity pending) do
	(let ((best nil) (best-slack nil))
	  (dolist (job pending)
	    (when job
	      (let* ((entry (assoc (first job) times :test #'equal))
		     (slack (- (third entry) (second entry))))
		(when (or (null best) (< slack best-slack))
		  (setf best job best-slack slack)))))
	  (push (pop (first (member best pending :test #'eq))) order)))
      (job-shop-list-schedule problem (nreverse order)))))

(defun job-shop-orders (jobs)
  "All the interleavings of the JOBS that keep the order within each job."
  (if (every #'null jobs)
      (list nil)
    (let ((result nil))
      (loop for job in jobs
	    for i from 0
	    when job
	      do (let ((rest (copy-list jobs)))
		   (setf (elt rest i) (rest job))
		   (dolist (order (job-shop-orders rest))
		     (push (cons (first job) order) result))))
      (nreverse result))))

(defun optimal-schedule (problem)
  "The best of the schedules built from every interleaving of the jobs.
  Return the schedule and its makespan, or :FAIL if no interleaving can be
  scheduled; this is practical only for small problems."
  (let ((best nil) (best-makespan nil))
    (dolist (order (job-shop-orders (job-shop-problem-jobs problem)))
      (multiple-value-bind (schedule makespan) (job-shop-list-schedule problem order)
	(unless (eq schedule :fail)
	  (when (or (null best) (< makespan best-makespan))
	    (setf best schedule best-makespan makespan)))))
    (if best-makespan (values best best-makespan) :fail)))
