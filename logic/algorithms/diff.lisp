;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: logic/algorithms/diff.lisp

;;;; Symbolic Differentiation (Section 9.4.5 and Exercise 9.21)

;;; An expression is a number, a symbol, or a prefix list: (+ u v), (- u v),
;;; (- u), (* u v), (/ u v), (^ u v) for u to the power v, and (log u).  As
;;; in the logic module of aima-python, DIFF applies the rules of
;;; differentiation without simplifying, except that an operation on two
;;; numbers is computed; SIMP simplifies an expression once, bottom up; and
;;; D differentiates and then simplifies.

(defun expr-equal (a b)
  "Are the expressions A and B the same, numbers compared with =?"
  (cond ((and (numberp a) (numberp b)) (= a b))
        ((and (consp a) (consp b))
         (and (= (length a) (length b)) (every #'expr-equal a b)))
        (t (eq a b))))

(defun make-expr (op &rest args)
  "The expression (OP . ARGS), or its value when every argument is a number."
  (if (every #'numberp args)
      (ecase op
        (+ (+ (first args) (second args)))
        (- (if (rest args) (- (first args) (second args)) (- (first args))))
        (* (* (first args) (second args)))
        (/ (/ (first args) (second args)))
        (^ (expt (first args) (second args)))
        (log (log (first args))))
    (cons op args)))

(defun expr-negate (u)
  (make-expr '- u))

(defun diff (y x)
  "The derivative dy/dx of the expression Y, not simplified."
  (cond ((expr-equal y x) 1)
        ((atom y) 0)
        (t (let ((op (first y)) (u (second y)) (v (car (last y))))
             (case op
               (+ (make-expr '+ (diff u x) (diff v x)))
               (- (if (null (cddr y))
                      (expr-negate (diff u x))
                    (make-expr '- (diff u x) (diff v x))))
               (* (make-expr '+ (make-expr '* u (diff v x)) (make-expr '* v (diff u x))))
               (/ (make-expr '/ (make-expr '- (make-expr '* v (diff u x))
                                           (make-expr '* u (diff v x)))
                             (make-expr '* v v)))
               (^ (if (numberp v)
                      (make-expr '* (make-expr '* v (make-expr '^ u (- v 1))) (diff u x))
                    (make-expr '+ (make-expr '* (make-expr '* v (make-expr '^ u (make-expr '- v 1)))
                                             (diff u x))
                               (make-expr '* (make-expr '* (make-expr '^ u v) (make-expr 'log u))
                                          (diff v x)))))
               (log (make-expr '/ (diff u x) u))
               (t (error "Unknown operator ~A in (diff ~A ~A)" op y x)))))))

(defun simp (e)
  "Simplify the expression E: x + 0 = x, x * 1 = x, x - x = 0, x / x = 1,
  x ^ 1 = x, and the like, once from the leaves up."
  (if (atom e)
      e
    (let* ((op (first e))
           (args (mapcar #'simp (rest e)))
           (u (first args))
           (v (car (last args))))
      (labels ((is (a b) (expr-equal a b))
               (opposite (a b) (or (is a (expr-negate b)) (is b (expr-negate a)))))
        (or (case op
              (+ (cond ((is v 0) u) ((is u 0) v) ((is u v) (make-expr '* 2 u))
                       ((opposite u v) 0)))
              (- (if (null (rest args))
                     (cond ((numberp u) (- u))
                           ((and (consp u) (eq (first u) '-) (null (cddr u))) (second u)))
                   (cond ((is v 0) u) ((is u 0) (expr-negate v)) ((is u v) 0)
                         ((opposite u v) (make-expr '* 2 u)))))
              (* (cond ((or (is u 0) (is v 0)) 0) ((is u 1) v) ((is v 1) u)
                       ((is u v) (make-expr '^ u 2))))
              (/ (cond ((is u 0) 0) ((is v 0) 'undefined) ((is u v) 1) ((opposite u v) -1)))
              (^ (cond ((is u 0) 0) ((is v 0) 1) ((is u 1) 1) ((is v 1) u)))
              (log (cond ((is u 1) 0)))
              (t (error "Unknown operator ~A in (simp ~A)" op e)))
            (cons op args))))))

(defun d (y x)
  "Differentiate Y with respect to X, and simplify."
  (simp (diff y x)))

(defun expr-value (e bindings)
  "The numeric value of the expression E, with the values of its symbols
  in the alist BINDINGS."
  (cond ((numberp e) e)
        ((symbolp e) (cdr (assoc e bindings)))
        (t (let ((args (mapcar #'(lambda (a) (expr-value a bindings)) (rest e))))
             (apply #'make-expr (first e) args)))))
