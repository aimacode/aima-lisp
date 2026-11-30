;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/domains/umbrella.lisp

;;;; The Umbrella World as a Hidden Markov Model (Chapter 14)

;;; State 0 is Rain and state 1 is not Rain; the evidence is T when the
;;; director comes in with an umbrella, and NIL otherwise.

(defparameter *umbrella-hmm*
  (make-hmm :transition '((0.7 0.3) (0.3 0.7))
            :sensor '((t 0.9 0.2) (nil 0.1 0.8))
            :prior '(0.5 0.5))
  "The umbrella world of Figure 14.2.")
