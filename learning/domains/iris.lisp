;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: learning/domains/iris.lisp

;;;; The Iris Data Set (Fisher, 1936)

;;; 150 iris flowers of three species, with four real-valued attributes
;;; in centimeters, read from iris.csv of the aima-data submodule.

(defvar *iris-problem*)

(setq *iris-problem*
      (make-learning-problem
       :attributes '((sepal-length) (sepal-width) (petal-length) (petal-width))
       :goals      '((class setosa versicolor virginica))
       :examples
       (mapcar #'(lambda (row)
                   (destructuring-bind (sl sw pl pw class) row
                     (list (cons 'class (intern (string-upcase class)))
                           (cons 'sepal-length (csv-number sl))
                           (cons 'sepal-width (csv-number sw))
                           (cons 'petal-length (csv-number pl))
                           (cons 'petal-width (csv-number pw)))))
               (read-aima-data-csv "iris.csv"))))
