;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: agents/agents/reflex-agents.lisp

;;;; Table-Driven, Simple Reflex and Model-Based Reflex Agents

;;; Each function below returns an agent program (a closure from percept
;;; to action) that can fill the PROGRAM slot of an agent.  After the
;;; generic versions come instances for the two-square vacuum world.

;;;; Generic agent programs

(defun make-random-agent-program (actions)
  "Return a program that ignores the percept and chooses one of ACTIONS at
  random (no action, i.e., nil, when ACTIONS is empty). [Section 2.4]"
  #'(lambda (percept)
      (declare (ignore percept))
      (when actions (random-element actions))))

(defun make-table-driven-agent-program (table)
  "Return a program that appends each percept to the percept sequence and
  looks the sequence up in TABLE, an alist from percept sequences (oldest
  percept first) to actions. [Fig. 2.7]"
  (let ((percepts nil))
    #'(lambda (percept)
	(setf percepts (append percepts (list percept)))
	(cdr (assoc percepts table :test #'equal)))))

;;; A rule is a (condition . action) pair, where condition is a predicate
;;; on the state built by INTERPRET-INPUT or UPDATE-STATE.

(defun rule-match (state rules)
  "Return the first rule whose condition holds in STATE."
  (find-if #'(lambda (rule) (funcall (car rule) state)) rules))

(defun make-simple-reflex-agent-program (rules
					 &optional (interpret-input #'identity))
  "Return a program that acts on the current percept only. [Fig. 2.10]"
  #'(lambda (percept)
      (let* ((state (funcall interpret-input percept))
	     (rule (rule-match state rules)))
	(cdr rule))))

(defun make-model-based-reflex-agent-program (rules update-state
					      &optional state model)
  "Return a program that keeps STATE, the agent's current conception of the
  world, updated by UPDATE-STATE (a function of state, last action,
  percept and MODEL), and acts by the first matching rule. [Fig. 2.12]"
  (let ((action nil))
    #'(lambda (percept)
	(setf state (funcall update-state state action percept model))
	(setf action (cdr (rule-match state rules)))
	action)))

;;;; Agents for the two-square vacuum world

(defparameter *two-square-vacuum-table*
  '((((A clean)) . right)
    (((A dirty)) . suck)
    (((B clean)) . left)
    (((B dirty)) . suck)
    (((A clean) (A clean)) . right)
    (((A clean) (A dirty)) . suck)
    (((A dirty) (A clean)) . right)
    (((B clean) (B dirty)) . suck)
    (((B dirty) (B clean)) . left)
    (((A clean) (B clean)) . left)
    (((A clean) (B dirty)) . suck)
    (((B clean) (A clean)) . right)
    (((B clean) (A dirty)) . suck)
    (((A dirty) (A clean) (B clean)) . left)
    (((A dirty) (A clean) (B dirty)) . suck)
    (((B dirty) (B clean) (A clean)) . right)
    (((B dirty) (B clean) (A dirty)) . suck))
  "A partial tabulation of the vacuum agent function of [Fig. 2.3], indexed
  by percept sequences.  Sequences not in the table give no action.")

(defparameter *two-square-vacuum-rules*
  (list (cons #'(lambda (percept) (eq (second percept) 'dirty)) 'suck)
	(cons #'(lambda (percept) (eq (first percept) 'A)) 'right)
	(cons #'(lambda (percept) (eq (first percept) 'B)) 'left))
  "The rules of the reflex vacuum agent of [Fig. 2.8].")

(defstructure (random-two-square-vacuum-agent
   (:include agent
    (program (make-random-agent-program '(left right suck no-op)))))
  "An agent that acts at random in the two-square vacuum world.")

(defstructure (table-driven-vacuum-agent
   (:include agent
    (program (make-table-driven-agent-program *two-square-vacuum-table*))))
  "A table-driven agent for the two-square vacuum world. [Fig. 2.7]")

(defstructure (simple-reflex-vacuum-agent
   (:include agent
    (program (make-simple-reflex-agent-program *two-square-vacuum-rules*))))
  "A simple reflex agent for the two-square vacuum world. [Fig. 2.10]")

;;; The model of the model-based vacuum agent is the status of both
;;; squares (an alist); once both are known to be clean it does NO-OP.

(defun two-square-vacuum-update-state (state action percept model)
  "Record the perceived status, and that SUCK cleans the current square."
  (declare (ignore action model))
  (destructuring-bind (loc status) percept
    (let ((new (cons (cons loc status) (remove loc state :key #'car))))
      (cons (cons 'location loc) (remove 'location new :key #'car)))))

(defparameter *two-square-vacuum-model-rules*
  (list (cons #'(lambda (state)
		  (and (eq (cdr (assoc 'A state)) 'clean)
		       (eq (cdr (assoc 'B state)) 'clean)))
	      'no-op)
	(cons #'(lambda (state)
		  (eq (cdr (assoc (cdr (assoc 'location state)) state)) 'dirty))
	      'suck)
	(cons #'(lambda (state) (eq (cdr (assoc 'location state)) 'A)) 'right)
	(cons #'(lambda (state) (eq (cdr (assoc 'location state)) 'B)) 'left))
  "Rules of the model-based vacuum agent; the state is an alist.")

(defun make-model-based-vacuum-program ()
  "A model-based reflex program for the two-square vacuum world."
  (make-model-based-reflex-agent-program *two-square-vacuum-model-rules*
					 #'two-square-vacuum-update-state))

(defstructure (model-based-vacuum-agent
   (:include agent (program (make-model-based-vacuum-program))))
  "A model-based reflex agent for the two-square vacuum world, which stops
  once it knows both squares are clean. [Fig. 2.12]")
