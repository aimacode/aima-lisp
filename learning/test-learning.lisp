(deftest learning
  ((setq p *restaurant-boolean-problem*))
  ((setq e (learning-problem-examples p) 
         g (learning-problem-goals p)))
  ((setq h (decision-list-learning 4 p)))
  ((accuracy h #'dlpredict e g)
   (= * 1.0))
  ((setq p *restaurant-multivalued-problem*))
  ((setq e (learning-problem-examples p) 
         g (learning-problem-goals p)))
  ((setq h (decision-tree-learning p)))
  ((accuracy h #'dtpredict e g)
   (= * 1.0))
  ((setq p *majority-boolean-problem*))
  ((setq e (learning-problem-examples p) 
         a (learning-problem-attributes p) 
         g (learning-problem-goals p)))
  ((setq h (nn-learning p (make-perceptron 11 1) #'perceptron-update)))
  ((accuracy h #'(lambda (e1 h1) (nn-output e1 h1 a g)) e g)
   (> * 0.8))
  ((setq p *restaurant-real12-problem*))
  ((setq e (learning-problem-examples p) 
         a (learning-problem-attributes p) 
         g (learning-problem-goals p)))
  ((setq h (nn-learning p (make-connected-nn '(10 4 1)) #'backprop-update)))
  ((accuracy h #'(lambda (e1 h1) (nn-output e1 h1 a g)) e g #'rms-error)
   (> * 0.8))
  ((setq a (make-mdp-agent
	     :name 'LM :program (make-passive-lms-learner))))
  ((setq e (make-mdp-environment :mdp *4x3-passive-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs
  ((setq a (make-mdp-agent
	     :name 'TD :program (make-passive-td-learner))))
  ((setq e (make-mdp-environment :mdp *4x3-passive-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs
  ((setq a (make-mdp-agent :name 'MA 
	     :program (make-maximizing-adp-learner '(left right up down)))))
  ((setq e (make-mdp-environment :mdp *4x3-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs
  ((setq a (make-mdp-agent :name 'QI
	     :program (make-maximizing-qi-learner '(left right up down)))))
  ((setq e (make-mdp-environment :mdp *4x3-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs
  ((setq a (make-mdp-agent :name 'EA
	     :program (make-exploring-adp-learner '(left right up down)))))
  ((setq e (make-mdp-environment :mdp *4x3-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs
  ((setq a (make-mdp-agent :name 'TQ
	     :program (make-exploring-tdq-learner '(left right up down)))))
  ((setq e (make-mdp-environment :mdp *4x3-mdp* :agents (list a)
				 :epochs-left 2)))
  ((run-environment e))  ;;; for now just make sure it runs

  "Nonparametric models: k-nearest neighbors on the iris data."
  ((setq iris-h (nearest-neighbors-learning *iris-problem* :k 3)))
  ((knn-predict iris-h '((sepal-length . 5) (sepal-width . 3)
                         (petal-length . 1) (petal-width . 0.1)))
   '(setosa))
  ((knn-predict iris-h '((sepal-length . 6) (sepal-width . 5)
                         (petal-length . 3) (petal-width . 1.5)))
   '(versicolor))
  ((knn-predict iris-h '((sepal-length . 7.5) (sepal-width . 4)
                         (petal-length . 6) (petal-width . 2)))
   '(virginica))
  "Naive Bayes: Gaussian on the iris data, discrete on the restaurant data."
  ((setq iris-h (naive-bayes-learning *iris-problem*)))
  ((nb-predict iris-h '((sepal-length . 5) (sepal-width . 3)
                        (petal-length . 1) (petal-width . 0.1)))
   '(setosa))
  ((nb-predict iris-h '((sepal-length . 6) (sepal-width . 5)
                        (petal-length . 3) (petal-width . 1.5)))
   '(versicolor))
  ((nb-predict iris-h '((sepal-length . 7) (sepal-width . 3)
                        (petal-length . 6.5) (petal-width . 2)))
   '(virginica))
  ((accuracy (naive-bayes-learning *restaurant-multivalued-problem*) #'nb-predict
             (learning-problem-examples *restaurant-multivalued-problem*)
             (learning-problem-goals *restaurant-multivalued-problem*))
   (approximately-equal * 5/6))
  "Linear regression: in closed form, and by gradient descent on the points"
  "of the plane y = 3 + 2a - b."
  ((multiple-value-list (univariate-linear-regression '(1 2 3 4) '(3 5 7 9)))
   '(1 2))
  ((linear-regression-learning
    (make-learning-problem
     :attributes '((a) (b)) :goals '((y))
     :examples (loop for a from 0 to 2
                     nconc (loop for b from 0 to 2
                                 collect (list (cons 'y (+ 3 (* 2 a) (- b)))
                                               (cons 'a a) (cons 'b b))))))
   (approximately-equal * '(3 2 -1) 0.01))
  "Model selection (Figure 19.8) of the k of k-NN by cross-validation."
  ((setq knn-learner
         #'(lambda (size examples)
             (nearest-neighbors-learning
              (make-learning-problem
               :examples examples
               :attributes (learning-problem-attributes *iris-problem*)
               :goals (learning-problem-goals *iris-problem*))
              :k size))))
  ((cross-validation knn-learner 3 (learning-problem-examples *iris-problem*) 5
                     #'knn-predict (learning-problem-goals *iris-problem*))
   (< * 0.15))
  ((multiple-value-list
    (model-selection knn-learner (learning-problem-examples *iris-problem*) 5
                     #'knn-predict (learning-problem-goals *iris-problem*)))
   (destructuring-bind (h err size) *
     (and (knn-hypothesis-p h) (< err 0.2) (>= size 1))))
  "Ensembles: a random forest, and AdaBoost (Figure 19.25) with decision"
  "stumps, on the majority function of 11 Boolean inputs."
  ((accuracy (random-forest-learning *majority-boolean-problem* :n-trees 25)
             #'random-forest-predict
             (learning-problem-examples *majority-boolean-problem*)
             (learning-problem-goals *majority-boolean-problem*))
   (> * 0.7))
  ((accuracy (adaboost *majority-boolean-problem* #'stump-learning #'stump-predict 20)
             #'boosted-predict
             (learning-problem-examples *majority-boolean-problem*)
             (learning-problem-goals *majority-boolean-problem*))
   (> * 0.9))
  "The weighted-majority algorithm, with one expert per input, makes at"
  "most (m* log(1/beta) + log K) / log(2/(1 + beta)) mistakes."
  ((multiple-value-list
    (weighted-majority
     (mapcar #'(lambda (a) #'(lambda (e) (attribute-value a e)))
             (learning-problem-attributes *majority-boolean-problem*))
     (learning-problem-examples *majority-boolean-problem*)
     (first (learning-problem-goals *majority-boolean-problem*))))
   (destructuring-bind (mistakes weights expert-mistakes) *
     (declare (ignore weights))
     (<= mistakes (/ (+ (* (reduce #'min expert-mistakes) (log 2)) (log 11))
                     (log (/ 2 1.5))))))
  "Clustering two blobs of points around (0 0) and (10 10)."
  ((setq blobs (loop for (cx cy) in '((0 0) (10 10))
                     nconc (loop for i from -2 to 2
                                 nconc (loop for j from -2 to 2
                                             collect (list (+ cx (* 0.4 i))
                                                           (+ cy (* 0.4 j))))))))
  ((multiple-value-list (k-means blobs 2))
   (destructuring-bind (centers assignment) *
     (and (approximately-equal (sort (copy-list centers) #'< :key #'first)
                               '((0 0) (10 10)))
          (= 1 (length (remove-duplicates (subseq assignment 0 25))))
          (= 1 (length (remove-duplicates (subseq assignment 25))))
          (/= (first assignment) (car (last assignment))))))
  ((multiple-value-list (em-gaussian-mixture blobs 2))
   (destructuring-bind (weights means variances responsibilities) *
     (declare (ignore variances responsibilities))
     (and (approximately-equal weights '(0.5 0.5) 0.01)
          (approximately-equal (sort (copy-list means) #'< :key #'first)
                               '((0 0) (10 10)) 0.01))))
  "Current-best-hypothesis search on the restaurant examples, starting from"
  "Alternate = Yes, and version spaces."
  ((current-best-learning (learning-problem-examples *restaurant-multivalued-problem*)
                          '(((alternate . yes)))
                          (learning-problem-attributes *restaurant-multivalued-problem*)
                          (first (learning-problem-goals *restaurant-multivalued-problem*)))
   (hypothesis-consistent? * (learning-problem-examples *restaurant-multivalued-problem*)
                           (first (learning-problem-goals *restaurant-multivalued-problem*))))
  ((version-space-learning (learning-problem-examples *party-problem*)
                           (learning-problem-attributes *party-problem*)
                           (first (learning-problem-goals *party-problem*)))
   '(((pizza . yes))))
  ((version-space-learning (learning-problem-examples *animals-umbrellas-problem*)
                           (learning-problem-attributes *animals-umbrellas-problem*)
                           (first (learning-problem-goals *animals-umbrellas-problem*)))
   'nil)
  "Minimal consistent determinations."
  ((minimal-consistent-det (learning-problem-examples *party-problem*) '(pizza soda)
                           (first (learning-problem-goals *party-problem*)))
   '(pizza))
  ((minimal-consistent-det (subseq (learning-problem-examples *party-problem*) 0 2)
                           '(pizza soda) (first (learning-problem-goals *party-problem*)))
   'nil)
  ((minimal-consistent-det (learning-problem-examples *animals-umbrellas-problem*)
                           '(species rain coat)
                           (first (learning-problem-goals *animals-umbrellas-problem*)))
   '(species rain coat))
  ((minimal-consistent-det (learning-problem-examples *conductance-problem*)
                           '(mass temperature material size)
                           (first (learning-problem-goals *conductance-problem*)))
   '(temperature material))
  ((minimal-consistent-det (learning-problem-examples *conductance-problem*)
                           '(mass temperature size)
                           (first (learning-problem-goals *conductance-problem*)))
   '(mass temperature size))
  "FOIL learns Parent from Father and Mother, and then Grandparent."
  ((setq parent-clauses
         (foil (xy-bindings '((elizabeth anne) (elizabeth andrew) (philip anne)
                              (philip andrew) (anne peter) (anne zara) (mark peter)
                              (mark zara) (andrew beatrice) (andrew eugenie)
                              (sarah beatrice) (sarah eugenie)))
               (xy-bindings '((anne eugenie) (beatrice eugenie) (mark elizabeth)
                              (beatrice philip)))
               '(parent ?x ?y) *family-facts*)))
  ((mapcar #'rest parent-clauses)
   (and (= (length *) 2)
        (subsetp * '(((father ?x ?y)) ((mother ?x ?y))) :test #'equal)))
  ((foil (xy-bindings '((elizabeth peter) (elizabeth zara) (elizabeth beatrice)
                        (elizabeth eugenie) (philip peter) (philip zara)
                        (philip beatrice) (philip eugenie)))
         (xy-bindings '((anne eugenie) (beatrice eugenie) (elizabeth andrew)
                        (elizabeth anne) (elizabeth mark) (elizabeth sarah)
                        (philip anne) (philip andrew) (anne peter) (anne zara)
                        (mark peter) (mark zara) (andrew beatrice) (andrew eugenie)
                        (sarah beatrice) (mark elizabeth) (beatrice philip)
                        (peter andrew) (zara mark) (peter anne) (zara eugenie)))
         '(grandparent ?x ?y)
         (append *family-facts*
                 (mapcan #'(lambda (clause) (clause-facts clause *family-facts*))
                         parent-clauses)))
   '(((grandparent ?x ?y) (parent ?x ?v3) (parent ?v3 ?y))))
  "A SARSA agent in the 4x3 world: the Q-values stay below the best return."
  ((setq sarsa-q (make-hash-table :test #'equal)))
  ((setq a (make-mdp-agent :name 'SA
                           :program (make-exploring-sarsa-learner '(left right up down)
                                                                  sarsa-q))))
  ((setq e (make-mdp-environment :mdp *4x3-mdp* :agents (list a) :epochs-left 5)))
  ((run-environment e))
  ((gethash '(1 1) sarsa-q)
   (and * (every #'(lambda (pair) (<= (cdr pair) 1.0001)) *)))
  )
