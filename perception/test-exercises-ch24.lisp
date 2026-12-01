;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: perception/test-exercises-ch24.lisp

;;;; Tests of the exercises of chapter 24

(defun ch24-round (x digits)
  (/ (round (* x (expt 10 digits))) (expt 10 digits)))

;;; Exercise 24.8: positions measured on the top view of the figure
;;; (bottle-stereo.svg); the image coordinate of a point, for a camera
;;; looking along the x axis with f = 1, is positive toward the top of the
;;; figure.

(defparameter *ch24-cameras* '((X 50.8d0 895.6d0) (Y 50.8d0 520.8d0)))

(defparameter *ch24-points*
  '((A 1024.8d0 862.2d0) (B 945.5d0 704.5d0) (C 1026.9d0 539.6d0)
    (D 2356.9d0 1020.8d0) (E 2356.9d0 367.3d0)))

(defparameter *ch24-bottle* '(1149.5d0 699.8d0 204d0)
  "The center and the radius of the bottle.")

(defun ch24-u (camera point)
  (destructuring-bind (cx cy) (rest (assoc camera *ch24-cameras*))
    (destructuring-bind (x y) (rest (assoc point *ch24-points*))
      (/ (- y cy) (- x cx)))))

(defun ch24-hidden-p (camera point)
  "Is POINT, one of the far points D and E, behind the bottle seen from
  CAMERA?"
  (destructuring-bind (cx cy) (rest (assoc camera *ch24-cameras*))
    (destructuring-bind (bx by r) *ch24-bottle*
      (let* ((a (atan (- by cy) (- bx cx)))
	     (h (asin (/ r (sqrt (+ (square (- bx cx)) (square (- by cy))))))))
	(and (member point '(D E))
	     (< (tan (- a h)) (ch24-u camera point) (tan (+ a h))))))))

(deftest exercises-ch24
  "Test the exercises of chapter 24"

  ;; 24-Perception/ex_5
  "ch24-ex5: as in the community answer, with pixels of 0.1/512 m, f = 0.16"
  "m and a baseline of 1 m: the disparity of a point at 16 m, the depth"
  "resolution there, the depth for one pixel less, and the depth of a"
  "disparity of one pixel"
  ((let* ((pixel (/ 0.1d0 512)) (f 0.16d0) (b 1d0))
     (flet ((disparity (z) (/ (* f b) z pixel))
	    (depth (d) (/ (* f b) (* d pixel))))
       (list (ch24-round (disparity 16) 1) (ch24-round (/ (* 16 16 pixel) (* f b)) 2)
	     (ch24-round (depth (- 51.2d0 1)) 2) (ch24-round (depth 1) 1))))
   '(512/10 31/100 1632/100 8192/10))

  ;; 24-Perception/ex_8
  "ch24-ex8: as in the community answer, E is hidden from X and D from Y,"
  "the image coordinates of the visible points, the disparities of A, B"
  "and C (B the nearest, 9% nearer than A), and the baseline 0.34 of the"
  "distance to the bottle"
  ((list (remove-if-not #'(lambda (p) (ch24-hidden-p 'X p)) '(A B C D E))
	 (remove-if-not #'(lambda (p) (ch24-hidden-p 'Y p)) '(A B C D E)))
   '((E) (D)))
  ((list (mapcar #'(lambda (p) (ch24-round (ch24-u 'X p) 2)) '(D A B C))
	 (mapcar #'(lambda (p) (ch24-round (ch24-u 'Y p) 2)) '(A B C E)))
   '((5/100 -3/100 -21/100 -36/100) (35/100 21/100 2/100 -7/100)))
  ((let ((d (mapcar #'(lambda (p) (cons p (- (ch24-u 'Y p) (ch24-u 'X p)))) '(A B C))))
     (list (ch24-round (cdr (assoc 'A d)) 3) (ch24-round (cdr (assoc 'C d)) 3)
	   (ch24-round (cdr (assoc 'B d)) 2) (car (the-biggest #'cdr d))
	   (ch24-round (- (/ (cdr (assoc 'B d)) (cdr (assoc 'A d))) 1) 2)))
   '(385/1000 384/1000 42/100 B 9/100))
  ((ch24-round (/ (- 895.6d0 520.8d0) (- 1149.5d0 50.8d0)) 2) 34/100)
  )
