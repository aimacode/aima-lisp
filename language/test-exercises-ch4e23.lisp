;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/test-exercises-ch4e23.lisp

;;;; Tests of the exercises new in the 4th edition, chapter 23

(defparameter *ch4e23-corpus*
  '(the cat sat on the mat and the dog sat on the log))

(defun ch4e23-vocabulary ()
  (append (remove-duplicates *ch4e23-corpus*) '(bird tree)))

(defun ch4e23-estimate (w alpha)
  "(x_w + alpha) / (N + alpha d), the add-alpha estimate of P(W)."
  (/ (+ (count w *ch4e23-corpus*) alpha)
     (+ (length *ch4e23-corpus*) (* alpha (length (ch4e23-vocabulary))))))

(deftest exercises-ch4e23
  "Test the exercises new in the 4th edition, chapter 23"

  ;; 4e23-Natural-Language-Processing/ex_1
  ;; 4e/23/LPCS
  "ch4e23-ex01: a counting distribution with default count alpha gives"
  "(x_w + alpha) / (N + alpha d)"
  ((loop for alpha in '(0 1 2 5)
	 always (let ((dist (make-counting-distribution nil alpha)))
		  (dolist (w (ch4e23-vocabulary))
		    (counting-distribution-smooth-for dist w))
		  (dolist (w *ch4e23-corpus*)
		    (counting-distribution-add dist w))
		  (every #'(lambda (w) (= (counting-probability dist w) (ch4e23-estimate w alpha)))
			 (ch4e23-vocabulary))))
   t)
  "a larger alpha moves every estimate towards the uniform 1 / d"
  ((let ((d (length (ch4e23-vocabulary))))
     (every #'(lambda (w)
		(let ((gaps (mapcar #'(lambda (alpha) (abs (- (ch4e23-estimate w alpha) (/ 1 d))))
				    '(0 1 2 5 100))))
		  (loop for (x y) on gaps while y always (>= x y))))
	    (ch4e23-vocabulary)))
   t)
  )
