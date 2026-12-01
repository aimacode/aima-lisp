;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: planning/test-exercises-ch11.lisp

;;;; Tests of the exercises of chapter 11

(defun ch11-swap-problem ()
  "Swap the values of the variables A and B, with a temporary variable."
  (make-planning-problem
   :initial '((Value A VA) (Value B VB) (Value Temp V0)
	      (Var A) (Var B) (Var Temp))
   :goal '((Value A VB) (Value B VA))
   :schemas
   (list (make-action-schema
	  :name '(Assign $x $y $vx $vy)
	  :precond '((Value $x $vx) (Value $y $vy) (Var $x) (Var $y)
		     (/= $x $y))
	  :effect '((not (Value $x $vx)) (Value $x $vy))))))

(defun ch11-reach-subset-p (problem descriptions state plan)
  "Is the pessimistic reachable set of PLAN from STATE a subset of the
  optimistic one?"
  (subsetp (angelic-reach problem descriptions state plan nil)
	   (angelic-reach problem descriptions state plan t)
	   :test #'equal))

;;;; Summarising a sequence of STRIPS steps as one HLA (exercise 11.3).
;;;; A step is (precond add delete), three lists of atoms.

(defun ch11-apply (state step)
  "STATE after a ground STRIPS STEP, or :NONE if its precondition fails."
  (destructuring-bind (pre add del) step
    (if (and (listp state) (subsetp pre state))
	(union (set-difference state del) add)
      :none)))

(defun ch11-summarise (steps)
  "Precondition, add and delete lists of STEPS taken as one action: a
  precondition is needed unless an earlier step provides it."
  (let ((pre nil) (add nil) (del nil))
    (dolist (step steps (list pre add del))
      (destructuring-bind (p a d) step
	(setf pre (union pre (set-difference p add))
	      add (union (set-difference add d) a)
	      del (union (set-difference del a) d))))))

(defun ch11-subsets (xs)
  (if (null xs)
      (list nil)
    (let ((rest (ch11-subsets (rest xs))))
      (append rest (mapcar #'(lambda (s) (cons (first xs) s)) rest)))))

(defun ch11-same-state-p (a b)
  (if (or (eq a :none) (eq b :none))
      (eq a b)
    (and (subsetp a b) (subsetp b a))))

(defparameter *ch11-steps*
  '(((AtHome HaveCar) (AtParking) (AtHome))
    ((AtParking) (AtSFO) (AtParking))
    ((AtSFO HaveCash) (HaveTicket) (HaveCash))))

;;;; The blocks world with one Move schema with conditional effects
;;;; (exercise 11.10): Clear(x) holds afterwards when x is not the table,
;;;; and Clear(y) stops holding when y is not.

(defun ch11-conditional-moves (state blocks)
  "The states reachable from STATE (a list of On and Clear atoms) by one
  conditional Move."
  (let ((places (append blocks '(Table))) (result nil))
    (dolist (b blocks result)
      (dolist (x places)
	(dolist (y places)
	  (when (and (not (eq b x)) (not (eq b y)) (not (eq x y))
		     (member `(On ,b ,x) state :test #'equal)
		     (member `(Clear ,b) state :test #'equal)
		     (or (eq y 'Table)
			 (member `(Clear ,y) state :test #'equal)))
	    (let ((new (cons `(On ,b ,y)
			     (remove `(On ,b ,x) state :test #'equal))))
	      (unless (eq x 'Table) (push `(Clear ,x) new))
	      (unless (eq y 'Table)
		(setf new (remove `(Clear ,y) new :test #'equal)))
	      (push (planning-canonical new) result))))))))

(defun ch11-conditional-plan-length (initial goal blocks)
  "The length of a shortest plan of conditional Moves, by breadth-first
  search."
  (let* ((start (planning-canonical
		 (remove-if-not #'(lambda (a) (member (first a) '(On Clear)))
				initial)))
	 (frontier (list (cons start 0)))
	 (seen (make-hash-table :test #'equal)))
    (setf (gethash start seen) t)
    (loop while frontier
	  do (destructuring-bind (state . depth) (pop frontier)
	       (when (subsetp goal state :test #'equal)
		 (return depth))
	       (dolist (child (ch11-conditional-moves state blocks))
		 (unless (gethash child seen)
		   (setf (gethash child seen) t)
		   (setf frontier
			 (append frontier (list (cons child (+ depth 1)))))))))))

(defun ch11-two-schema-plan-length (problem)
  (length (forward-planning problem 'no-duplicates-breadth-first-search)))

(defun ch11-ab-problem ()
  "A on B on the table; the goal is B on A."
  (make-planning-problem
   :initial '((On A B) (On B Table) (Block A) (Block B) (Clear A)
	      (Clear Table))
   :goal '((On B A))
   :schemas (make-blocks-world-schemas)))

;;;; The medication problem (exercises 11.14 and 11.15).  A world is
;;;; (dehydrated disease side-effect); a belief state is a sorted list of
;;;; worlds.

(defun ch11-belief (worlds)
  (planning-canonical worlds))

(defun ch11-drink (w) (list nil (second w) (third w)))

(defun ch11-medicate (w) (list (first w) nil (or (third w) (first w))))

(defun ch11-cured-p (belief)
  (every #'(lambda (w) (notany #'identity w)) belief))

(defparameter *ch11-patient*
  (ch11-belief '((t nil nil) (nil t nil))))

(defstructure (ch11-medication-problem (:include nondeterministic-problem))
  "Belief states of the patient; Test splits them by the culture.")

(defmethod nondeterministic-actions ((problem ch11-medication-problem) b)
  (declare-ignore b)
  '(Test Medicate Drink))

(defmethod nondeterministic-results ((problem ch11-medication-problem) b
				     action)
  (case action
    (Test (remove nil (list (remove-if-not #'second b)
			    (remove-if #'second b))))
    (Medicate (list (ch11-belief (mapcar #'ch11-medicate b))))
    (Drink (list (ch11-belief (mapcar #'ch11-drink b))))))

(defmethod goal-test ((problem ch11-medication-problem) b)
  (ch11-cured-p b))

(defun ch11-branch-actions (problem belief plan used)
  "The actions used along each branch of the conditional PLAN."
  (if (ch11-cured-p belief)
      (list (reverse used))
    (let ((action (first plan)))
      (loop for b in (nondeterministic-results problem belief action)
	    append (ch11-branch-actions
		    problem b (cdr (assoc b (second plan) :test #'equal))
		    (cons action used))))))

;;;; Helpers for the values of the community answers

(defun ch11-swap-without-temp ()
  "The swap of exercise 11.7 with only the two variables."
  (make-planning-problem
   :initial '((Value A VA) (Value B VB) (Var A) (Var B))
   :goal '((Value A VB) (Value B VA))
   :schemas (planning-problem-schemas (ch11-swap-problem))))

(defun ch11-flip-possible (belief)
  "The pairs (L1 M1) consistent with BELIEF at time 0 and the action Flip
  (when L: ~L, when ~L: L), whose successor-state axioms are below."
  (let ((kb `(and (<=> L1 (not L0)) (<=> M1 M0) ,belief)))
    (loop for l in '(t nil)
	  nconc (loop for m in '(t nil)
		      unless (eq (validity `(=> ,kb (not (and ,(if l 'L1 '(not L1))
							      ,(if m 'M1 '(not M1))))))
				 'valid)
		      collect (list l m)))))

(deftest exercises-ch11
  "Test the exercises of chapter 11"

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_5
  "ch11-ex05: the pessimistic reachable set of each HLA sequence is a"
  "subset of the optimistic one"
  ((setf ch11-sfo (make-go-to-sfo-problem)))
  ((setf ch11-s0 (planning-canonical (planning-problem-initial ch11-sfo))))
  ((every #'(lambda (plan)
	      (ch11-reach-subset-p ch11-sfo *go-to-sfo-descriptions* ch11-s0
				   plan))
	  '(((Go Home SFO))
	    ((Drive Home SFOLongTermParking) (Shuttle SFOLongTermParking SFO))
	    ((Taxi Home SFO))
	    ((Bus Home MetroStop) (Go Home SFO))
	    ((Go Home SFO) (Go Home SFO))
	    ((Go Home SFO) (Shuttle SFOLongTermParking SFO))))
   t)
  "The pessimistic set of Go(Home,SFO) is not empty, and is strictly smaller:"
  ((length (angelic-reach ch11-sfo *go-to-sfo-descriptions* ch11-s0
			  '((Go Home SFO)) nil))
   (and (> * 0)
	(< * (length (angelic-reach ch11-sfo *go-to-sfo-descriptions* ch11-s0
				    '((Go Home SFO)) t)))))
  "From At(Home) & Have(Cash), as in the community answer: 4 optimistic and"
  "2 pessimistic states after the HLA, and the pessimistic set contains a"
  "goal state"
  ((let* ((p (make-planning-problem :initial '((At Home) (Have Cash))
				    :goal '((At SFO)) :schemas nil))
	  (s (planning-canonical (planning-problem-initial p)))
	  (opt (angelic-reach p *go-to-sfo-descriptions* s '((Go Home SFO)) t))
	  (pes (angelic-reach p *go-to-sfo-descriptions* s '((Go Home SFO)) nil)))
     (list (length opt) (length pes)
	   (not (null (some #'(lambda (state) (planning-goal-test p state)) pes)))))
   '(4 2 t))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_7
  "ch11-ex07: a planner swaps two values with three assignments"
  ((setf ch11-swap (ch11-swap-problem)))
  ((setf ch11-swap-plan (forward-planning ch11-swap 'breadth-first-search)))
  ((length ch11-swap-plan) 3)
  ((planning-plan-works-p ch11-swap ch11-swap-plan) t)
  ((some #'(lambda (a) (member 'Temp a)) ch11-swap-plan) *)
  "As in the community answer: no plan with only the two variables, and"
  "T = X; X = Y; Y = T works"
  ((forward-planning (ch11-swap-without-temp) 'no-duplicates-breadth-first-search)
   :fail)
  ((planning-plan-works-p ch11-swap '((Assign Temp A V0 VA) (Assign A B VA VB)
				      (Assign B Temp VB VA)))
   t)

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_3
  "ch11-ex03: the summary of a refinement acts as the refinement itself"
  ((setq ch11-hla (ch11-summarise *ch11-steps*)))
  ((every #'(lambda (state)
	      (ch11-same-state-p
	       (ch11-apply state ch11-hla)
	       (reduce #'ch11-apply *ch11-steps* :initial-value state)))
	  (ch11-subsets (remove-duplicates
			 (apply #'append (apply #'append *ch11-steps*)))))
   t)
  "As in the community answer: Pre collects the preconditions no earlier"
  "step supplies, Eff the net effect"
  ((mapcar #'(lambda (part expected) (ch11-same-state-p part expected))
	   ch11-hla '((AtHome HaveCar HaveCash) (AtSFO HaveTicket)
		      (AtHome AtParking HaveCash)))
   '(t t t))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_10
  "ch11-ex10: one Move with conditional effects needs plans as long as"
  "Move plus MoveToTable"
  ((ch11-conditional-plan-length
    (planning-problem-initial (make-blocks-world-problem))
    '((On A B) (On B C)) '(A B C))
   (= * (ch11-two-schema-plan-length (make-blocks-world-problem))))
  ((ch11-conditional-plan-length
    (planning-problem-initial (ch11-ab-problem)) '((On B A)) '(A B))
   (= * (ch11-two-schema-plan-length (ch11-ab-problem))))
  "As in the community answer: 3 and 2 steps"
  ((list (ch11-two-schema-plan-length (make-blocks-world-problem))
	 (ch11-two-schema-plan-length (ch11-ab-problem)))
   '(3 2))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_14
  "ch11-ex14: Drink then Medicate cures in both worlds, the other order"
  "gives the dehydrated patient the side effect"
  ((ch11-cured-p (mapcar #'(lambda (w) (ch11-medicate (ch11-drink w)))
			 *ch11-patient*))
   t)
  ((ch11-cured-p (mapcar #'(lambda (w) (ch11-drink (ch11-medicate w)))
			 *ch11-patient*))
   nil)
  "As in the community answer: Drink gives the two worlds (~Dehydrated,"
  "~Disease) and (~Dehydrated, Disease), and neither action alone cures"
  ((ch11-belief (mapcar #'ch11-drink *ch11-patient*))
   (equal * (ch11-belief '((nil nil nil) (nil t nil)))))
  ((list (ch11-cured-p (mapcar #'ch11-drink *ch11-patient*))
	 (ch11-cured-p (mapcar #'ch11-medicate *ch11-patient*)))
   '(nil nil))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_15
  "ch11-ex15: with Test, AND-OR search finds a conditional plan that"
  "medicates only in the disease branch"
  ((setq ch11-med (make-ch11-medication-problem
		   :initial-state *ch11-patient*)))
  ((setq ch11-med-plan (and-or-graph-search ch11-med)) (not (eq * :failure)))
  ((first ch11-med-plan) 'Test)
  ((and-or-plan-succeeds? ch11-med *ch11-patient* ch11-med-plan) t)
  ((ch11-branch-actions ch11-med *ch11-patient* ch11-med-plan nil)
   (and (= (length *) 2)
	(member 'Medicate (first *))
	(not (member 'Medicate (second *)))))
  "As in the community answer: Test, then Medicate or Drink"
  ((ch11-branch-actions ch11-med *ch11-patient* ch11-med-plan nil)
   '((Test Medicate) (Test Drink)))

  ;; 11-Planning-And-Acting-In-The-Real-World/ex_9
  "ch11-ex9: as in the community answer, Flip (when L: ~L, when ~L: L) maps"
  "a 1-CNF belief state to a 1-CNF one, with L negated if it is known and"
  "the belief state unchanged if it is not"
  ((mapcar #'ch11-flip-possible '((and L0 M0) (and (not L0) M0) M0 (not M0)))
   '(((nil t)) ((t t)) ((t t) (nil t)) ((t nil) (nil nil))))
  )

