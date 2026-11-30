;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: multiagent/test-multiagent.lisp

;;;; Test cases for multiagent decision making

(deftest multiagent
  "The doubles tennis problem (Figure 18.1): the two joint plans of"
  "Section 18.1 both return the ball and leave an actor at the net."
  ((setq tennis (make-doubles-tennis-problem)))
  ((joint-plan-solves? tennis (merge-actor-plans '(((go a right-baseline) (hit a ball))
                                                   ((noop b) (noop b)))))
   *)
  ((joint-plan-solves? tennis (merge-actor-plans '(((go a left-net) (noop a))
                                                   ((go b right-baseline) (hit b ball)))))
   *)
  "If A follows the first plan and B the second, both hit the ball at once."
  ((joint-plan-result tennis (merge-actor-plans '(((go a right-baseline) (hit a ball))
                                                  ((go b right-baseline) (hit b ball)))))
   :fail)
  "A central planner finds a joint plan of two steps."
  ((find-joint-plan tennis 2)
   (and (= (length *) 2) (joint-plan-solves? tennis *)))
  )
