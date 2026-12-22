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
  "The prisoner's dilemma (Section 18.2.1): testify (0) is a dominant"
  "strategy for both Ali and Bo, and (testify, testify) the only equilibrium."
  ((setq ali '((-5 0) (-10 -1)) bo '((-5 -10) (0 -1))))
  ((dominant-strategy ali) 0)
  ((dominant-strategy (transpose bo)) 0)
  ((dominates? '(-5 0) '(-10 -1)) *)
  ((dominates? '(1 1) '(1 0)) 'nil)
  ((dominates? '(1 1) '(1 0) nil) *)
  ((iterated-dominance ali bo) '((0) (0)))
  ((pure-nash-equilibria ali bo) '((0 0)))
  "Iterated dominance needs two rounds when no strategy is dominant at first."
  ((iterated-dominance '((3 1) (2 0) (4 -1)) '((1 2) (3 1) (0 1)))
   '((0) (1)))
  "Matching pennies has no pure equilibrium; its value is 0, played 1/2-1/2."
  ((pure-nash-equilibria '((1 -1) (-1 1)) '((-1 1) (1 -1))) 'nil)
  ((multiple-value-list (solve-zero-sum-game '((1 -1) (-1 1))))
   '(0 (1/2 1/2) (1/2 1/2)))
  "Two-finger Morra: E plays one with probability 7/12, and the value is -1/12."
  ((multiple-value-list (solve-zero-sum-game '((2 -3) (-3 4))))
   '(-1/12 (7/12 5/12) (7/12 5/12)))
  "Mixed equilibria by support enumeration: the prisoner's dilemma has"
  "only (testify, testify); two-finger Morra, as a general-sum game with"
  "the payoffs of O the negation of those of E, has only the maximin one."
  ((mixed-nash-equilibria ali bo) '(((1 0) (1 0))))
  ((mixed-nash-equilibria '((2 -3) (-3 4)) '((-2 3) (3 -4)))
   '(((7/12 5/12) (7/12 5/12))))
  ((mixed-nash-equilibria '((1 -1) (-1 1)) '((-1 1) (1 -1)))
   '(((1/2 1/2) (1/2 1/2))))
  "The coordination game: the two pure equilibria and a mixed one, in"
  "which each player is indifferent, 2 y_0 = y_1 and 2 x_0 = x_1; no pure"
  "deviation from any of them pays."
  ((setq coordination '((2 0) (0 1))))
  ((mixed-nash-equilibria coordination coordination)
   '(((1 0) (1 0)) ((0 1) (0 1)) ((1/3 2/3) (1/3 2/3))))
  ((every #'(lambda (xy)
              (destructuring-bind (x y) xy
                (let ((value (dot-product x (mapcar #'(lambda (row) (dot-product row y))
                                                    coordination))))
                  (and (every #'(lambda (row) (<= (dot-product row y) value)) coordination)
                       (every #'(lambda (column) (<= (dot-product x column) value))
                              (transpose coordination))))))
          (mixed-nash-equilibria coordination coordination))
   *)
  "Backward induction [Section 18.2.4]: on the zero-sum tree of Fig. 5.2"
  "it is minimax, MAX plays a1 for the value 3 and MIN answers b1, c1 and"
  "d3; in the prisoner's dilemma played in turn, Ali first, refusing never"
  "pays; a leaf is its own solution."
  ((multiple-value-list
    (backward-induction '(0 (a1 1 (b1 3 -3) (b2 12 -12) (b3 8 -8))
                            (a2 1 (c1 2 -2) (c2 4 -4) (c3 6 -6))
                            (a3 1 (d1 14 -14) (d2 5 -5) (d3 2 -2)))))
   '((3 -3) ((nil . a1) ((a1) . b1) ((a2) . c1) ((a3) . d3))))
  ((multiple-value-list
    (backward-induction '(0 (testify 1 (testify -5 -5) (refuse 0 -10))
                            (refuse 1 (testify -10 0) (refuse -1 -1)))))
   '((-5 -5) ((nil . testify) ((testify) . testify) ((refuse) . testify))))
  ((multiple-value-list (backward-induction '(1 2))) '((1 2) nil))
  "A glove game: a has a left glove, b and c a right glove each."
  ((setq gloves #'(lambda (c) (if (and (member 'a c) (or (member 'b c) (member 'c c))) 1 0))))
  ((shapley-value '(a b c) gloves) '((a . 2/3) (b . 1/6) (c . 1/6)))
  ((in-core? '(a b c) gloves '((a . 1) (b . 0) (c . 0))) *)
  ((in-core? '(a b c) gloves '((a . 1/3) (b . 1/3) (c . 1/3))) 'nil)
  ((in-core? '(a b c) gloves '((a . 1) (b . 1) (c . 0))) 'nil)
  "A point of the core [Section 18.3.2]: in the glove game it is the single"
  "point that gives everything to a, the owner of the scarce glove; in the"
  "majority game some pair always gets less than 1, so the core is empty;"
  "in a superadditive game with a large core the point found is in it."
  ((core-point '(a b c) gloves) '((a . 1) (b . 0) (c . 0)))
  ((in-core? '(a b c) gloves (core-point '(a b c) gloves)) *)
  ((core-empty? '(a b c) gloves) nil)
  ((setq majority #'(lambda (c) (if (>= (length c) 2) 1 0))))
  ((core-point '(a b c) majority) nil)
  ((core-empty? '(a b c) majority) t)
  ((in-core? '(a b c) #'(lambda (c) (expt (length c) 2))
             (core-point '(a b c) #'(lambda (c) (expt (length c) 2))))
   *)
  ((core-point '(a) #'(lambda (c) (if c 7 0))) '((a . 7)))
  "With 6 players, a weighted voting game with no player in every winning"
  "coalition has an empty core, and one with a veto player gives it all."
  ((core-empty? '(0 1 2 3 4 5)
                #'(lambda (c) (if (>= (loop for i in c sum (nth i '(3 3 3 3 1 1))) 10) 1 0)))
   t)
  ((core-point '(0 1 2 3 4 5)
               #'(lambda (c) (if (and (member 0 c) (>= (length c) 3)) 1 0)))
   '((0 . 1) (1 . 0) (2 . 0) (3 . 0) (4 . 0) (5 . 0)))
  "Voting: 4 voters prefer A > B > C, 3 prefer B > C > A and 2 C > B > A."
  ((setq ballots (append (make-list 4 :initial-element '(a b c))
                         (make-list 3 :initial-element '(b c a))
                         (make-list 2 :initial-element '(c b a)))))
  ((plurality-winner ballots) 'a)
  ((borda-winner ballots) 'b)
  ((condorcet-winner ballots) 'b)
  ((condorcet-winner '((a b c) (b c a) (c a b))) 'nil)
  "The Vickrey auction: the highest bidder pays the second highest bid."
  ((multiple-value-list (vickrey-auction '((ann . 10) (bob . 7) (cy . 12)))) '(cy 10))
  "A single bidder pays the reserve price, 0 by default, and a bid below"
  "the reserve price is not taken."
  ((multiple-value-list (vickrey-auction '((ann . 10)))) '(ann 0))
  ((multiple-value-list (vickrey-auction '((ann . 10)) :reserve 4)) '(ann 4))
  ((multiple-value-list (vickrey-auction '((ann . 10) (bob . 3)) :reserve 4)) '(ann 4))
  ((multiple-value-list (vickrey-auction '((ann . 10)) :reserve 11)) '(nil nil))
  "The contract net awards each task to the cheapest bidder."
  ((contract-net '(paint wire) '(r1 r2)
                 #'(lambda (agent task)
                     (cdr (assoc (list agent task)
                                 '(((r1 paint) . 5) ((r2 paint) . 3) ((r1 wire) . 4))
                                 :test #'equal))))
   '((paint r2 . 3) (wire r1 . 4)))
  ((contract-net '(fly) '(r1) #'(lambda (agent task) (declare (ignore agent task)) nil))
   '((fly)))
  "Alternating offers with equal discount factors 1/2: the first gets 2/3."
  ((multiple-value-list (alternating-offers-bargaining 1/2 1/2)) '(2/3 1/3))
  ((multiple-value-list (alternating-offers-bargaining 0 9/10)) '(1/10 9/10))

  "Edge cases: a one-strategy game, equal payoffs and a constant game."
  ((dominant-strategy '((5))) 0)
  ((iterated-dominance '((5)) '((3))) '((0) (0)))
  ((pure-nash-equilibria '((5)) '((3))) '((0 0)))
  ((multiple-value-list (solve-zero-sum-game '((4)))) '(4 (1) (1)))
  ((solve-zero-sum-game '((2 2) (2 2))) 2)
  ((dominates? '(1 1) '(1 1)) nil)
  ((dominates? '(1 1) '(1 1) nil) nil)
  ((pure-nash-equilibria '((1 1) (1 1)) '((1 1) (1 1))) '((0 0) (0 1) (1 0) (1 1)))
  "Edge cases: a single player, and an additive game."
  ((shapley-value '(a) #'(lambda (c) (if c 7 0))) '((a . 7)))
  ((in-core? '(a) #'(lambda (c) (if c 7 0)) '((a . 7))) *)
  ((shapley-value '(a b c) #'length) '((a . 1) (b . 1) (c . 1)))
  "Edge cases: tied bids, no tasks, a single ballot, a patient-less B."
  ((contract-net '(t1) '(r1 r2) #'(lambda (agent task) (declare (ignore agent task)) 5))
   '((t1 r1 . 5)))
  ((contract-net nil '(r1) #'(lambda (agent task) (declare (ignore agent task)) 5)) nil)
  ((multiple-value-list (vickrey-auction '((ann . 10) (bob . 10)))) '(ann 10))
  ((list (plurality-winner '((b a c))) (borda-winner '((b a c)))
         (condorcet-winner '((b a c))))
   '(b b b))
  ((multiple-value-list (alternating-offers-bargaining 1/2 0)) '(1 0))
  "Edge cases: a joint plan from a goal is empty, and too short a horizon"
  "has none; no dominant strategy, nothing to eliminate, a saddle point."
  ((let ((p (make-doubles-tennis-problem)))
     (setf (multiactor-problem-initial-state p)
	   '((at a left-net) (at b right-net) (returned ball)
	     (partner a b) (partner b a)))
     (find-joint-plan p 2))
   nil)
  ((find-joint-plan tennis 1) :fail)
  ((dominant-strategy '((3 0) (0 3))) nil)
  ((iterated-dominance '((3 0) (0 3)) '((0 3) (3 0))) '((0 1) (0 1)))
  ((iterated-dominance '((1 1) (1 1)) '((1 1) (1 1))) '((0 1) (0 1)))
  ((multiple-value-list (solve-zero-sum-game '((3 1) (4 2)))) '(2 (0 1) (0 1)))
  "A game worth nothing gives nothing to anyone; the majority game of three"
  "players has an empty core, so even the equal split is not in it."
  ((shapley-value '(a b) #'(lambda (c) (declare (ignore c)) 0)) '((a . 0) (b . 0)))
  ((let ((v #'(lambda (c) (if (>= (length c) 2) 1 0))))
     (list (in-core? '(a b c) v '((a . 1/3) (b . 1/3) (c . 1/3)))
	   (in-core? '(a b c) v '((a . 1/2) (b . 1/2) (c . 0)))))
   '(nil nil))
  "No bids sell nothing; no ballots elect nobody; a tie between two"
  "candidates goes to the first one, and has no Condorcet winner."
  ((multiple-value-list (vickrey-auction nil)) '(nil nil))
  ((list (plurality-winner nil) (borda-winner nil) (condorcet-winner nil))
   '(nil nil nil))
  ((list (plurality-winner '((a b) (b a))) (borda-winner '((a b) (b a)))
	 (condorcet-winner '((a b) (b a))))
   '(a a nil))
  )
