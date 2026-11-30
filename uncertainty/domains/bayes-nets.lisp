;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/domains/bayes-nets.lisp

;;;; Example Bayesian Networks: Burglary and Sprinkler

(defparameter *burglary-net*
  (bayes-net
   '((burglary () 0.001)
     (earthquake () 0.002)
     (alarm (burglary earthquake) (((t t) . 0.95) ((t nil) . 0.94)
                                   ((nil t) . 0.29) ((nil nil) . 0.001)))
     (johncalls (alarm) (((t) . 0.90) ((nil) . 0.05)))
     (marycalls (alarm) (((t) . 0.70) ((nil) . 0.01)))))
  "The burglary network of Figure 13.2.")

(defparameter *sprinkler-net*
  (bayes-net
   '((cloudy () 0.5)
     (sprinkler (cloudy) (((t) . 0.10) ((nil) . 0.50)))
     (rain (cloudy) (((t) . 0.80) ((nil) . 0.20)))
     (wetgrass (sprinkler rain) (((t t) . 0.99) ((t nil) . 0.90)
                                 ((nil t) . 0.90) ((nil nil) . 0.00)))))
  "The sprinkler network of Figure 13.15.")

(defun insurance-net ()
  "The car insurance network of Binder, Koller, Russell and Kanazawa (1997),
  with 27 multi-valued variables, read from aima-data/insurance.bif."
  (read-bif (aima-file "insurance" :type "bif" :path "aima-data")))
