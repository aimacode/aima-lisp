;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/agents/one-cnf-wumpus-agent.lisp

;;;; A Hybrid Wumpus Agent with a 1-CNF Belief State [Ex. 7.35]

;;; The agent keeps as its belief state a conjunction of literals over the
;;; pits Pxy and the wumpus Wxy (the symbols of hybrid-wumpus-agent.lisp),
;;; represented as an alist ((symbol . value) ...), where a missing symbol
;;; is unknown.  After each percept it keeps exactly the literals that the
;;; old belief state, the percept and the atemporal physics of the cave
;;; entail [Section 7.7.3]: Bxy iff a pit is next to [x,y], Sxy iff the
;;; wumpus is next to [x,y], and there is exactly one wumpus.  Such a belief
;;; state cannot hold a disjunction like P31 v P22; with EXTRA-SYMBOLS the
;;; agent also keeps the literals Bxy and Sxy of what it perceived, which
;;; stand for the disjunctions of the physics, and then knows all that the
;;; percepts entail.  The entailed literals are computed by model checking
;;; on the pits next to a breeze and on the squares of the wumpus.

(defun wumpus-cave-squares (n)
  "The squares (x y) of an N x N cave."
  (loop for x from 1 to n
	nconc (loop for y from 1 to n collect (list x y))))

(defun wumpus-cave-neighbors (square n)
  "The squares next to SQUARE in an N x N cave."
  (destructuring-bind (x y) square
    (remove-if-not #'(lambda (sq) (and (<= 1 (first sq) n)
				       (<= 1 (second sq) n)))
		   (list (list (1- x) y) (list (1+ x) y)
			 (list x (1- y)) (list x (1+ y))))))

(defun wumpus-literal (literals name square)
  "The value of the literal NAMExy in LITERALS, and whether it is there."
  (let ((pair (assoc (wumpus-symbol name (first square) (second square))
		     literals)))
    (values (cdr pair) (not (null pair)))))

(defun wumpus-set-literal (literals name square value)
  "LITERALS with NAMExy set to VALUE."
  (let ((symbol (wumpus-symbol name (first square) (second square))))
    (acons symbol value (remove symbol literals :key #'car))))

(defun wumpus-square< (a b)
  (or (< (first a) (first b))
      (and (= (first a) (first b)) (< (second a) (second b)))))

(defun wumpus-models (n literals)
  "The models of the LITERALS (an alist over Pxy, Wxy, Bxy and Sxy) together
  with the physics of an N x N cave.  Return four values: PITS, the unknown
  squares next to a breeze; PIT-MODELS, the lists of truth values of PITS
  that agree with the breezes, every other pit being false if a literal says
  so and unconstrained otherwise; WUMPUS-SQUARES, the squares where the
  wumpus can be; and whether the literals are consistent."
  (let ((squares (wumpus-cave-squares n))
	(known nil)			; alist square -> value of its pit
	(constraints nil)		; the neighbors of each breeze
	(consistent t))
    (dolist (s squares)
      (multiple-value-bind (value present) (wumpus-literal literals "P" s)
	(when present (push (cons s value) known))))
    (dolist (s squares)
      (multiple-value-bind (breeze present) (wumpus-literal literals "B" s)
	(when present
	  (if breeze
	      (push (wumpus-cave-neighbors s n) constraints)
	    (dolist (nb (wumpus-cave-neighbors s n))
	      (let ((entry (assoc nb known :test #'equal)))
		(cond ((null entry) (push (cons nb nil) known))
		      ((cdr entry) (setf consistent nil)))))))))
    (let* ((pits (sort (remove-duplicates
			(remove-if #'(lambda (sq) (assoc sq known :test #'equal))
				   (apply #'append constraints))
			:test #'equal)
		       #'wumpus-square<))
	   (k (length pits))
	   (models
	    (loop for code from 0 below (expt 2 k)
		  for values = (loop for i from 0 below k
				     collect (logbitp i code))
		  when (every #'(lambda (c)
				  (some #'(lambda (sq)
					    (let ((i (position sq pits
							       :test #'equal)))
					      (if i
						  (nth i values)
						(cdr (assoc sq known
							    :test #'equal)))))
					c))
			      constraints)
		  collect values))
	   (wumpus-squares
	    (remove-if-not
	     #'(lambda (s)
		 (multiple-value-bind (value present)
		     (wumpus-literal literals "W" s)
		   (and (not (and present (null value)))
			(notany #'(lambda (other)
				    (and (not (equal other s))
					 (wumpus-literal literals "W" other)))
				squares))))
	     squares)))
      (dolist (s squares)
	(multiple-value-bind (stench present) (wumpus-literal literals "S" s)
	  (when present
	    (let ((neighbors (wumpus-cave-neighbors s n)))
	      (setf wumpus-squares
		    (remove-if-not
		     #'(lambda (w)
			 (eq (not (member w neighbors :test #'equal))
			     (not stench)))
		     wumpus-squares))))))
      (values pits models wumpus-squares
	      (and consistent models wumpus-squares t)))))

(defun wumpus-entailed-literals (n literals)
  "[Section 7.7.3] The literals over Pxy and Wxy that the LITERALS (over P,
  W, B and S) entail together with the physics of an N x N cave: the 1-CNF
  belief state that follows from them.  The second value is NIL when the
  literals are inconsistent (and then the first is NIL too)."
  (multiple-value-bind (pits models wumpus-squares consistent)
      (wumpus-models n literals)
    (unless consistent
      (return-from wumpus-entailed-literals (values nil nil)))
    (let ((result (remove-if-not #'(lambda (pair)
				     (char= (char (symbol-name (car pair)) 0)
					    #\P))
				 literals))
	  (squares (wumpus-cave-squares n)))
      (dolist (s squares)
	(multiple-value-bind (breeze present) (wumpus-literal literals "B" s)
	  (when (and present (not breeze))
	    (dolist (nb (wumpus-cave-neighbors s n))
	      (setf result (wumpus-set-literal result "P" nb nil))))))
      (loop for s in pits
	    for i from 0
	    do (let ((values (remove-duplicates
			      (mapcar #'(lambda (m) (nth i m)) models))))
		 (when (length=1 values)
		   (setf result (wumpus-set-literal result "P" s
						    (first values))))))
      (dolist (s squares)
	(cond ((not (member s wumpus-squares :test #'equal))
	       (setf result (wumpus-set-literal result "W" s nil)))
	      ((length=1 wumpus-squares)
	       (setf result (wumpus-set-literal result "W" s t)))))
      (values result t))))

;;;; The Agent

(defstructure one-cnf-wumpus-state
  "The state of a hybrid wumpus agent (Fig. 7.20) with a 1-CNF belief state
  [Ex. 7.35], for the wumpus world of agents/environments/wumpus.lisp.  The
  agent knows where it is by dead reckoning, grabs the gold when it sees
  it, explores the unvisited squares it proves safe, otherwise takes a risk
  on an unvisited square next to a visited one that it cannot prove unsafe
  (chosen by WUMPUS-CHOOSE-RISK), and otherwise climbs out; it never shoots.
  OBSERVATIONS maps each square to what was perceived there, (breeze
  stench), and RISKS lists the (target candidates) of each risk taken."
  (n 4)
  (extra-symbols nil)
  (belief nil)
  (location (list 1 1))
  (heading 0)		 ; index into *one-cnf-wumpus-headings*
  (visited (list (list 1 1)))
  (observations nil)
  (risks nil)
  (plan nil))

(defparameter *one-cnf-wumpus-headings* '((1 0) (0 1) (-1 0) (0 -1))
  "The headings of the grid environment, in the order of left turns.")

(defun one-cnf-wumpus-safe? (state square)
  "Does the belief state entail no pit and no wumpus in SQUARE?"
  (let ((belief (one-cnf-wumpus-state-belief state)))
    (and (multiple-value-bind (v present) (wumpus-literal belief "P" square)
	   (and present (null v)))
	 (multiple-value-bind (v present) (wumpus-literal belief "W" square)
	   (and present (null v))))))

(defun one-cnf-wumpus-unsafe? (state square)
  "Does the belief state entail a pit or the wumpus in SQUARE?"
  (let ((belief (one-cnf-wumpus-state-belief state)))
    (or (wumpus-literal belief "P" square)
	(wumpus-literal belief "W" square))))

(defun one-cnf-wumpus-tell (state percept)
  "Update the belief state with the PERCEPT (stench breeze glitter bump
  sound) in the current square, and return whether there is a glitter.  If
  the percept contradicts the belief state, which happens only when the
  agent is in a pit or with the wumpus (it dies at its next action), the
  belief state stays as it was."
  (destructuring-bind (stench breeze glitter &rest others) percept
    (declare (ignore others))
    (let* ((n (one-cnf-wumpus-state-n state))
	   (here (one-cnf-wumpus-state-location state))
	   (b (not (null breeze)))
	   (s (not (null stench)))
	   (literals (one-cnf-wumpus-state-belief state)))
      (setf literals (wumpus-set-literal literals "B" here b))
      (setf literals (wumpus-set-literal literals "S" here s))
      (setf literals (wumpus-set-literal literals "P" here nil))
      (setf literals (wumpus-set-literal literals "W" here nil))
      (multiple-value-bind (entailed consistent)
	  (wumpus-entailed-literals n literals)
	(when consistent
	  (setf (one-cnf-wumpus-state-belief state)
		(if (one-cnf-wumpus-state-extra-symbols state)
		    (append entailed
			    (remove-if-not
			     #'(lambda (pair)
				 (member (char (symbol-name (car pair)) 0)
					 '(#\B #\S)))
			     literals))
		  entailed))
	  (setf (one-cnf-wumpus-state-observations state)
		(cons (list here b s)
		      (remove here (one-cnf-wumpus-state-observations state)
			      :key #'first :test #'equal))))
	(and consistent glitter t)))))

(defun one-cnf-wumpus-route (state goals allowed)
  "The actions along a shortest path (by breadth-first search) from the
  current square to one of the GOALS through the ALLOWED squares."
  (let* ((n (one-cnf-wumpus-state-n state))
	 (start (one-cnf-wumpus-state-location state))
	 (frontier (list start))
	 (parents (list (cons start nil))))
    (loop while frontier
	  do (let ((square (pop frontier)))
	       (when (member square goals :test #'equal)
		 (let ((path nil))
		   (loop until (equal square start)
			 do (push square path)
			    (setf square (cdr (assoc square parents
						     :test #'equal))))
		   (return-from one-cnf-wumpus-route
		     (one-cnf-wumpus-actions-along state path))))
	       (dolist (nb (wumpus-cave-neighbors square n))
		 (when (and (not (assoc nb parents :test #'equal))
			    (or (member nb allowed :test #'equal)
				(member nb goals :test #'equal)))
		   (push (cons nb square) parents)
		   (setf frontier (append frontier (list nb)))))))
    nil))

(defun one-cnf-wumpus-actions-along (state path)
  "The (TURN LEFT), (TURN RIGHT) and FORWARD actions along PATH."
  (let ((actions nil)
	(square (one-cnf-wumpus-state-location state))
	(heading (one-cnf-wumpus-state-heading state)))
    (dolist (next path)
      (let* ((target (position (mapcar #'- next square)
			       *one-cnf-wumpus-headings* :test #'equal))
	     (turns (mod (- target heading) 4)))
	(if (< turns 3)
	    (dotimes (i turns) (push '(turn left) actions))
	  (push '(turn right) actions))
	(push 'forward actions)
	(setf square next heading target)))
    (nreverse actions)))

(defgeneric wumpus-choose-risk (state candidates)
  (:documentation "The square to take a risk on among the CANDIDATES."))

(defmethod wumpus-choose-risk ((state one-cnf-wumpus-state) candidates)
  "The first candidate."
  (first candidates))

(defun one-cnf-wumpus-execute (state percept)
  "Update the STATE with the PERCEPT and return the next action."
  (let* ((glitter (one-cnf-wumpus-tell state percept))
	 (n (one-cnf-wumpus-state-n state))
	 (squares (wumpus-cave-squares n))
	 (visited (one-cnf-wumpus-state-visited state))
	 (safe (union (remove-if-not #'(lambda (sq) (one-cnf-wumpus-safe? state sq))
				     squares)
		      visited :test #'equal)))
    (macrolet ((plan () '(one-cnf-wumpus-state-plan state)))
      (when glitter
	(setf (plan) (append '(grab)
			     (one-cnf-wumpus-route state '((1 1)) safe)
			     '(climb))))
      (unless (plan)
	(setf (plan) (one-cnf-wumpus-route
		      state (set-difference safe visited :test #'equal) safe)))
      (unless (plan)
	(let ((candidates
	       (remove-if-not
		#'(lambda (sq)
		    (and (not (member sq visited :test #'equal))
			 (not (one-cnf-wumpus-unsafe? state sq))
			 (some #'(lambda (nb) (member nb visited :test #'equal))
			       (wumpus-cave-neighbors sq n))))
		squares)))
	  (when candidates
	    (let ((target (wumpus-choose-risk state candidates)))
	      (setf (one-cnf-wumpus-state-risks state)
		    (append (one-cnf-wumpus-state-risks state)
			    (list (list target candidates))))
	      (setf (plan) (one-cnf-wumpus-route state (list target) safe))))))
      (unless (plan)
	(setf (plan) (append (one-cnf-wumpus-route state '((1 1)) safe)
			     '(climb))))
      (let ((action (pop (plan))))
	(cond ((eq action 'forward)
	       (let ((next (mapcar #'+ (one-cnf-wumpus-state-location state)
				   (nth (one-cnf-wumpus-state-heading state)
					*one-cnf-wumpus-headings*))))
		 (when (every #'(lambda (c) (<= 1 c n)) next)
		   (setf (one-cnf-wumpus-state-location state) next)
		   (pushnew next (one-cnf-wumpus-state-visited state)
			    :test #'equal))))
	      ((equal action '(turn left))
	       (setf (one-cnf-wumpus-state-heading state)
		     (mod (1+ (one-cnf-wumpus-state-heading state)) 4)))
	      ((equal action '(turn right))
	       (setf (one-cnf-wumpus-state-heading state)
		     (mod (1- (one-cnf-wumpus-state-heading state)) 4))))
	action))))

(defun make-one-cnf-wumpus-agent-program (state)
  "The agent program of a hybrid wumpus agent whose belief state is STATE,
  a ONE-CNF-WUMPUS-STATE (or a PROBABILISTIC-WUMPUS-STATE). [Ex. 7.35]"
  #'(lambda (percept) (one-cnf-wumpus-execute state percept)))

(defun make-wumpus-world-with-program (program &rest args)
  "An initialized wumpus world, made with ARGS (as MAKE-WUMPUS-WORLD, with
  no display by default), whose one agent runs PROGRAM."
  (let ((env (apply #'make-wumpus-world
		    (append args (list :stream nil :aspec '(wumpus-agent))))))
    (initialize env)
    (setf (agent-program (first (environment-agents env))) program)
    env))
