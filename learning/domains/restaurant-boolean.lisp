;;; learning/domains/restaurant-boolean.lisp
;;; Restaurant learning problem encoded using boolean attributes only,
;;; as appropriate for decision-list learning.
;;; Target is encoded as a decision list.

(defvar *restaurant-boolean* 
  '(		 (0 ((patrons 1 0) . 0))
		 (1 ((full 1 0) . 0))
		 (0 ((>30 1 0) . 1))
		 (1 ((wait 1 0) . 0))
		 (1 ((>10 1 0) . 0) ((hungry 1 0) . 0))
		 (1 ((>10 1 0) . 0) ((hungry 1 0) . 1) ((alternate 1 0) . 0))
		 (0 ((>10 1 0) . 0) ((hungry 1 0) . 1) ((alternate 1 0) . 1) ((raining 1 0) . 0))
		 (1 ((>10 1 0) . 0) ((hungry 1 0) . 1) ((alternate 1 0) . 1) ((raining 1 0) . 1))
		 (0 ((>10 1 0) . 1) ((alternate 1 0) . 1) ((fri/sat 1 0) . 0))
		 (1 ((>10 1 0) . 1) ((alternate 1 0) . 1) ((fri/sat 1 0) . 1))
		 (0 ((>10 1 0) . 1) ((alternate 1 0) . 0) ((reservation 1 0) . 0) ((bar 1 0) . 0))
		 (1 ((>10 1 0) . 1) ((alternate 1 0) . 0) ((reservation 1 0) . 0) ((bar 1 0) . 1))
		 (1)))



;;; The examples of restaurant.csv in the boolean coding of the attributes
;;; below: patrons is 1 unless there are none, full is 1 when it is full,
;;; cheap and expensive code the prices $ and $$$, the four types are one
;;; attribute each, and wait, >10 and >30 are 1 when the wait estimate is
;;; beyond 0-10, beyond 10-30 and beyond 30-60, as in the target above.

(defun restaurant-real->boolean (example)
  "The boolean coding of an EXAMPLE coded by restaurant-real-value."
  (flet ((v (attribute) (cdr (assoc attribute example)))
         (b (test) (if test 1 0)))
    (list (assoc 'willwait example)
          (cons 'alternate (v 'alternate))
          (cons 'bar (v 'bar))
          (cons 'fri/sat (v 'fri/sat))
          (cons 'hungry (v 'hungry))
          (cons 'patrons (b (> (v 'patrons) 0)))
          (cons 'full (b (= (v 'patrons) 1)))
          (cons 'cheap (b (= (v 'price) 0)))
          (cons 'expensive (b (= (v 'price) 1)))
          (cons 'raining (v 'raining))
          (cons 'reservation (v 'reservation))
          (cons 'french (b (= (v 'type) 1)))
          (cons 'italian (b (= (v 'type) 0.67)))
          (cons 'thai (b (= (v 'type) 0.33)))
          (cons 'burger (b (= (v 'type) 0)))
          (cons 'wait (b (> (v 'waitestimate) 0)))
          (cons '>10 (b (>= (v 'waitestimate) 0.5)))
          (cons '>30 (b (= (v 'waitestimate) 1))))))

(defvar *restaurant-boolean-problem*)

(setq *restaurant-boolean-problem*
      (make-learning-problem
       :attributes '((alternate 1 0)
		     (bar 1 0)
		     (fri/sat 1 0)
		     (hungry 1 0)
		     (patrons 1 0) ;; none some full 0 0.5 1
		     (full 1 0)
		     (cheap 1 0)
		     (expensive 1 0)
		     (raining 1 0)
		     (reservation 1 0)
		     (french 1 0)
		     (italian 1 0)
		     (thai 1 0)
		     (burger 1 0)
		     (wait 1 0)
		     (>10 1 0)
		     (>30 1 0))
       :goals      '((willwait 1 0))
       :examples   (mapcar #'restaurant-real->boolean
                           (read-restaurant-examples #'restaurant-real-value))))

