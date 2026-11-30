;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/algorithms/matrices.lisp

;;;; Small Matrix Utilities

;;; A matrix is a list of rows, each a list of numbers; a vector is a list
;;; of numbers.  These are enough for the temporal models of Chapter 14
;;; (HMM matrices, the Kalman filter); TRANSPOSE comes from the utilities.

(defun matrix-multiply (a b)
  "The product of the matrices A and B."
  (let ((columns (transpose b)))
    (mapcar #'(lambda (row)
                (mapcar #'(lambda (column) (dot-product row column)) columns))
            a)))

(defun matrix-vector-multiply (a v)
  "The product of the matrix A and the (column) vector V."
  (mapcar #'(lambda (row) (dot-product row v)) a))

(defun matrix-add (a b)
  (mapcar #'(lambda (r s) (mapcar #'+ r s)) a b))

(defun matrix-subtract (a b)
  (mapcar #'(lambda (r s) (mapcar #'- r s)) a b))

(defun matrix-scale (k a)
  (mapcar #'(lambda (row) (mapcar #'(lambda (x) (* k x)) row)) a))

(defun identity-matrix (n)
  (loop for i below n
        collect (loop for j below n collect (if (= i j) 1 0))))

(defun diagonal-matrix (v)
  "The square matrix with the vector V on the diagonal."
  (let ((n (length v)))
    (loop for i below n
          collect (loop for j below n collect (if (= i j) (nth i v) 0)))))

(defun matrix-inverse (a)
  "The inverse of the square matrix A, by Gauss-Jordan elimination with
  partial pivoting.  Signals an error if A is singular."
  (let* ((n (length a))
         (m (make-array (list n (* 2 n)))))
    ;; m is the augmented matrix [A | I]
    (loop for row in a for i from 0
          do (loop for x in row for j from 0
                   do (setf (aref m i j) x
                            (aref m i (+ n j)) (if (= i j) 1 0))))
    (dotimes (col n)
      (let ((pivot (loop with best = col
                         for i from col below n
                         when (> (abs (aref m i col)) (abs (aref m best col)))
                           do (setf best i)
                         finally (return best))))
        (when (zerop (aref m pivot col))
          (error "MATRIX-INVERSE: singular matrix ~S" a))
        (dotimes (j (* 2 n))
          (rotatef (aref m col j) (aref m pivot j)))
        (let ((p (aref m col col)))
          (dotimes (j (* 2 n))
            (setf (aref m col j) (/ (aref m col j) p))))
        (dotimes (i n)
          (unless (= i col)
            (let ((factor (aref m i col)))
              (dotimes (j (* 2 n))
                (decf (aref m i j) (* factor (aref m col j)))))))))
    (loop for i below n
          collect (loop for j from n below (* 2 n) collect (aref m i j)))))
