;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: multiagent/algorithms/joint-plans.lisp

;;;; Multiactor Planning: Joint Actions and Joint Plans (Section 18.1)

;;; A state is a list of ground literals.  A multiactor planning problem
;;; gives the actors, the initial state, a goal test, the actions that an
;;; actor may try in a state, their preconditions and effects, and a test
;;; on joint actions for the constraints between concurrent actions.  A
;;; joint action is a list of actions, one for each actor, in the order of
;;; ACTORS; a joint plan is a list of joint actions.

(defstruct multiactor-problem
  actors
  initial-state
  goal-test           ; (goal-test state)
  actions             ; (actions actor state): the candidate actions
  applicable          ; (applicable action state): are the preconditions true?
  effects             ; (effects action state): the (add-list . delete-list)
  (concurrent-ok #'true))  ; (concurrent-ok joint-action): no forbidden overlap

(defun joint-action-result (problem joint-action state)
  "The state after the actors execute JOINT-ACTION concurrently in STATE, or
  :FAIL if some precondition is false or the actions may not overlap."
  (if (and (funcall (multiactor-problem-concurrent-ok problem) joint-action)
           (every #'(lambda (a) (funcall (multiactor-problem-applicable problem) a state))
                  joint-action))
      (let ((adds nil) (deletes nil))
        (dolist (a joint-action)
          (let ((effects (funcall (multiactor-problem-effects problem) a state)))
            (setf adds (append (car effects) adds)
                  deletes (append (cdr effects) deletes))))
        (union (set-difference state deletes :test #'equal) adds :test #'equal))
    :fail))

(defun joint-plan-result (problem plan &optional (state (multiactor-problem-initial-state problem)))
  "The state after executing the joint PLAN, or :FAIL."
  (dolist (joint-action plan state)
    (setf state (joint-action-result problem joint-action state))
    (when (eq state :fail) (return :fail))))

(defun joint-plan-solves? (problem plan)
  (let ((state (joint-plan-result problem plan)))
    (and (not (eq state :fail))
         (funcall (multiactor-problem-goal-test problem) state))))

(defun merge-actor-plans (plans)
  "The joint plan made of one plan (a list of actions) for each actor."
  (apply #'mapcar #'list plans))

(defun joint-actions (action-lists)
  "All the joint actions made of one action of each of ACTION-LISTS."
  (if (null action-lists)
      (list nil)
    (let ((rest (joint-actions (rest action-lists))))
      (mapcan #'(lambda (a) (mapcar #'(lambda (r) (cons a r)) rest))
              (first action-lists)))))

(defun find-joint-plan (problem max-length)
  "A shortest joint plan of at most MAX-LENGTH steps, found by breadth-first
  search over the joint actions, as if one central planner decided for all
  the actors (nil when the initial state is a goal), or :FAIL."
  (let ((frontier (list (cons (multiactor-problem-initial-state problem) nil))))
    (dotimes (depth (+ max-length 1))
      (dolist (node frontier)
        (when (funcall (multiactor-problem-goal-test problem) (car node))
          (return-from find-joint-plan (reverse (cdr node)))))
      (setf frontier
            (mapcan #'(lambda (node)
                        (let ((state (car node)))
                          (mapcan #'(lambda (joint-action)
                                      (let ((next (joint-action-result problem joint-action state)))
                                        (unless (eq next :fail)
                                          (list (cons next (cons joint-action (cdr node)))))))
                                  (joint-actions
                                   (mapcar #'(lambda (actor)
                                               (funcall (multiactor-problem-actions problem)
                                                        actor state))
                                           (multiactor-problem-actors problem))))))
                    frontier)))
    :fail))
