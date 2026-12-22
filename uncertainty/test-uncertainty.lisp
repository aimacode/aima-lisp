(deftest uncertainty
  "Test code for reasoning with uncertainty.  Currently, just MDPs."
  "Given the MDP (Markov Decision Process) for the 4x3 grid from Ch.s 17, 20,"
  "create an agent, and an environment corresponding to the MDP."
  ((setq agent (make-mdp-agent :mdp *4x3-mdp*
			       :algorithm 'value-iteration-policy)))
  ((setq env (make-mdp-environment :mdp *4x3-mdp* 
				   :agents (list agent))))
  "Now run the agent in the environment."
  "If all goes well, we get to the (4 3) terminal square."
  ((run-environment env))

  "Decision-theoretic agent (Figure 12.1) in the umbrella world: the belief"
  "in rain after seeing the umbrella makes it take one, and leave it after"
  "seeing none.  The utility is -1 when carrying it in the dry, or not in the rain."
  ((setq dt-program
         (make-dt-agent-program
          :prior '((rain . 0.5) (dry . 0.5))
          :actions '(take-umbrella leave-umbrella)
          :transition #'(lambda (s a s2) (declare (ignore a))
                          (if (eq s s2) 0.7 0.3))
          :sensor #'(lambda (umbrella s)
                      (let ((p (if (eq s 'rain) 0.9 0.2))) (if umbrella p (- 1 p))))
          :utility #'(lambda (a s)
                       (cond ((eq a 'take-umbrella) (if (eq s 'rain) 0 -1))
                             (t (if (eq s 'rain) -1 0)))))))
  ((mapcar dt-program '(t nil)) '(take-umbrella leave-umbrella))

  "Bayesian networks (Chapter 13): exact inference by enumeration and by"
  "variable elimination on the burglary network of Figure 13.2."
  ((enumeration-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
   (approximately-equal * '((t . 0.2842) (nil . 0.7158)) 1e-4))
  ((enumeration-ask 'burglary '((johncalls . t) (marycalls . nil)) *burglary-net*)
   (approximately-equal * '((t . 0.00513) (nil . 0.99487)) 1e-5))
  ((enumeration-ask 'burglary '((marycalls . t)) *burglary-net*)
   (approximately-equal * '((t . 0.0561) (nil . 0.9439)) 1e-4))
  ((elimination-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*)
   (approximately-equal * '((t . 0.2842) (nil . 0.7158)) 1e-4))
  ((elimination-ask 'burglary '((johncalls . t) (marycalls . nil)) *burglary-net*)
   (approximately-equal * '((t . 0.00513) (nil . 0.99487)) 1e-5))
  ((elimination-ask 'rain '((wetgrass . t)) *sprinkler-net*)
   (approximately-equal * '((t . 0.7079) (nil . 0.2921)) 1e-4))
  ((elimination-ask 'cloudy '((rain . t) (sprinkler . t)) *sprinkler-net*)
   (approximately-equal * '((t . 0.4444) (nil . 0.5556)) 1e-4))
  "The elimination order [Section 13.3.2]: by default Alarm is summed out"
  "first, which makes f(B, E), and then Earthquake, which makes f(B);"
  "summing out Earthquake first makes f(B, A) instead, with the same answer."
  ((multiple-value-list
    (elimination-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*))
   (and (approximately-equal (first *) '((t . 0.2842) (nil . 0.7158)) 1e-4)
        (equal (second *) '((alarm burglary earthquake) (earthquake burglary)))))
  ((multiple-value-list
    (elimination-ask 'burglary '((johncalls . t) (marycalls . t)) *burglary-net*
                     :order '(earthquake alarm)))
   (and (approximately-equal (first *) '((t . 0.2842) (nil . 0.7158)) 1e-4)
        (equal (second *) '((earthquake burglary alarm) (alarm burglary)))))
  "With no evidence the calls are hidden too: summed out first they leave"
  "factors of Alarm alone, and every order gives the prior."
  ((labels ((permutations (list)
              (if (null list)
                  (list nil)
                (mapcan #'(lambda (x)
                            (mapcar #'(lambda (p) (cons x p))
                                    (permutations (remove x list))))
                        list))))
     (every #'(lambda (order)
                (multiple-value-bind (distribution steps)
                    (elimination-ask 'burglary nil *burglary-net* :order order)
                  (and (approximately-equal (event-value t distribution) 0.001 1e-6)
                       (equal (mapcar #'car steps) order))))
            (permutations '(earthquake alarm johncalls marycalls))))
   *)
  ((mapcar #'cdr (nth-value 1 (elimination-ask 'burglary nil *burglary-net*
                                               :order '(johncalls marycalls alarm earthquake))))
   '((alarm) (alarm) (burglary earthquake) (burglary)))
  ((handler-case (elimination-ask 'burglary '((johncalls . t)) *burglary-net*
                                  :order '(alarm))
     (error () :error))
   :error)
  "Approximate inference by sampling, with tolerances of several standard"
  "deviations; the exact values are 0.5, 0.8, 0.7079 and 0.1667."
  ((prior-sample *sprinkler-net*)
   (equal (mapcar #'car *) '(cloudy sprinkler rain wetgrass)))
  ((/ (count-if #'(lambda (x) (event-value 'cloudy x))
                (loop repeat 2000 collect (prior-sample *sprinkler-net*)))
      2000.0)
   (approximately-equal * 0.5 0.06))
  ((rejection-sampling 'cloudy '((rain . t)) *sprinkler-net* 10000)
   (approximately-equal * '((t . 0.8) (nil . 0.2)) 0.03))
  ((likelihood-weighting 'rain '((wetgrass . t)) *sprinkler-net* 10000)
   (approximately-equal * '((t . 0.7079) (nil . 0.2921)) 0.03))
  ((likelihood-weighting 'cloudy '((sprinkler . t)) *sprinkler-net* 10000)
   (approximately-equal * '((t . 0.1667) (nil . 0.8333)) 0.03))
  ((gibbs-ask 'cloudy '((rain . t)) *sprinkler-net* 10000)
   (approximately-equal * '((t . 0.8) (nil . 0.2)) 0.05))

  "The Markov blanket [Section 13.2.1]: the alarm screens the burglary from"
  "the calls, and Rain is in the blanket of Sprinkler as the other parent"
  "of WetGrass."
  ((markov-blanket 'alarm *burglary-net*) '(burglary earthquake johncalls marycalls))
  ((markov-blanket 'burglary *burglary-net*) '(earthquake alarm))
  ((markov-blanket 'johncalls *burglary-net*) '(alarm))
  ((markov-blanket 'sprinkler *sprinkler-net*) '(cloudy rain wetgrass))
  "D-separation: the causes of the alarm are independent until it, or a"
  "call it makes, is observed; Sprinkler and Rain have the common cause"
  "Cloudy and the common effect WetGrass."
  ((d-separated? 'burglary 'earthquake nil *burglary-net*) t)
  ((d-separated? 'burglary 'earthquake 'alarm *burglary-net*) nil)
  ((d-separated? 'burglary 'earthquake '(marycalls) *burglary-net*) nil)
  ((d-separated? 'johncalls 'marycalls nil *burglary-net*) nil)
  ((d-separated? 'johncalls 'marycalls 'alarm *burglary-net*) t)
  ((d-separated? '(burglary earthquake) '(johncalls marycalls) 'alarm *burglary-net*) t)
  ((d-separated? 'sprinkler 'rain nil *sprinkler-net*) nil)
  ((d-separated? 'sprinkler 'rain 'cloudy *sprinkler-net*) t)
  ((d-separated? 'sprinkler 'rain '(cloudy wetgrass) *sprinkler-net*) nil)
  ((d-separated? 'cloudy 'wetgrass '(sprinkler rain) *sprinkler-net*) t)
  "Whenever X and Y are d-separated by Z, P(X | y, z) = P(X | z) for all"
  "the values of positive probability, on both networks."
  ((every
    #'(lambda (bn)
        (let ((variables (bn-variables bn)))
          (loop for (x . later) on variables
                always
                (loop for y in later
                      always
                      (let ((others (remove-if #'(lambda (v) (member v (list x y)))
                                               variables)))
                        (loop for mask below (expt 2 (length others))
                              always
                              (let ((z (loop for v in others for i from 0
                                             when (logbitp i mask) collect v)))
                                (or (not (d-separated? x y z bn))
                                    (loop for vals in (all-assignments (cons y z))
                                          always
                                          (let* ((ez (mapcar #'cons z (rest vals)))
                                                 (eyz (extend-event ez y (first vals))))
                                            (or (zerop (enumerate-all (bayes-net-nodes bn) eyz))
                                                (approximately-equal
                                                 (enumeration-ask x eyz bn)
                                                 (enumeration-ask x ez bn)
                                                 1e-5))))))))))))
    (list *burglary-net* *sprinkler-net*))
   *)

  "Temporal models (Chapter 14) on the umbrella world: filtering and"
  "smoothing (Figure 14.4) with the values of Section 14.2."
  ((hmm-filter *umbrella-hmm* '(t t))
   (approximately-equal * '(0.8834 0.1166) 1e-4))
  ((forward-backward *umbrella-hmm* '(t t))
   (approximately-equal * '((0.8834 0.1166) (0.8834 0.1166)) 1e-4))
  ((forward-backward *umbrella-hmm* '(t t nil t t))
   (approximately-equal * '((0.8673 0.1327) (0.8204 0.1796) (0.3075 0.6925)
                            (0.8204 0.1796) (0.8673 0.1327)) 1e-4))
  ((forward-backward *umbrella-hmm* '(t nil t nil t))
   (approximately-equal * '((0.7177 0.2823) (0.2324 0.7676) (0.6072 0.3928)
                            (0.2324 0.7676) (0.7177 0.2823)) 1e-4))
  "The likelihood of the evidence (Section 14.2.1): the unnormalized"
  "message after day 1 is <0.45, 0.1>, its prediction <0.345, 0.205>, and"
  "the umbrella of day 2 weights it to <0.3105, 0.041>."
  ((forward-likelihood *umbrella-hmm* nil) (approximately-equal * 1 1e-6))
  ((forward-likelihood *umbrella-hmm* '(t)) (approximately-equal * 0.55 1e-6))
  ((forward-likelihood *umbrella-hmm* '(t t)) (approximately-equal * 0.3515 1e-6))
  "The likelihoods of all the evidence lists of a given length sum to 1,"
  "and each is the sum over the hidden sequences of the joint probability."
  ((labels ((sequences (domain n)
              (if (= n 0)
                  (list nil)
                (mapcan #'(lambda (s) (mapcar #'(lambda (v) (cons v s)) domain))
                        (sequences domain (- n 1))))))
     (and (loop for n from 1 to 4
                always (approximately-equal
                        (reduce #'+ (mapcar #'(lambda (ev) (forward-likelihood *umbrella-hmm* ev))
                                            (sequences '(t nil) n)))
                        1 1e-5))
          (let ((ev '(t t nil t)))
            (approximately-equal
             (forward-likelihood *umbrella-hmm* ev)
             (loop for x in (sequences '(0 1) (+ (length ev) 1))
                   sum (let ((p (nth (first x) (hmm-prior *umbrella-hmm*))))
                         (loop for e in ev
                               for (i j) on x
                               do (setf p (* p (nth j (nth i (hmm-transition *umbrella-hmm*)))
                                             (nth j (hmm-sensor-vector *umbrella-hmm* e)))))
                         p))
             1e-6))))
   *)
  "Fixed-lag smoothing (Figure 14.6) with lag 2 gives P(X_t-2 | e_1:t)."
  ((mapcar (make-fixed-lag-smoother *umbrella-hmm* 2) '(t nil t nil t))
   (approximately-equal * '(nil nil (0.7251 0.2749) (0.2259 0.7741)
                            (0.6072 0.3928)) 1e-4))
  ((mapcar (make-fixed-lag-smoother *umbrella-hmm* 0) '(t t))
   (approximately-equal * '((0.8182 0.1818) (0.8834 0.1166)) 1e-4))
  "The most likely sequence (Viterbi): rain is state 0."
  ((multiple-value-list (hmm-viterbi *umbrella-hmm* '(t t nil t t)))
   (approximately-equal * '((0 0 1 0 0) (0.8182 0.5155 0.1237 0.0334 0.0210)) 1e-4))
  ((hmm-viterbi *umbrella-hmm* '(t nil t nil t)) '(0 1 1 1 0))
  "Particle filtering (Figure 14.17): 1000 particles after one umbrella."
  ((particle-filtering t 1000 *umbrella-hmm*)
   (and (= (length *) 1000)
        (approximately-equal (/ (count 0 *) 1000.0) 0.8182 0.06)))
  "The Kalman filter on a one-dimensional random walk: the posterior after"
  "z = 2.5 is N(1.875, 0.75), and the variance with unit noises converges"
  "to (sqrt(5) - 1) / 2."
  ((kalman-filter (make-kalman-model :transition '((1)) :sensor '((1))
                                     :transition-noise '((2)) :sensor-noise '((1)))
                  '(0) '((1)) '(2.5))
   (approximately-equal * '(((1.875) . ((0.75)))) 1e-6))
  ((car (last (kalman-filter (make-kalman-model :transition '((1)) :sensor '((1))
                                                :transition-noise '((1))
                                                :sensor-noise '((1)))
                             '(0) '((1)) (make-list 60 :initial-element 0))))
   (approximately-equal (first (first (cdr *))) (/ (- (sqrt 5d0) 1) 2) 1e-6))
  "With a constant-velocity model, rising positions give a positive velocity."
  ((car (last (kalman-filter (make-kalman-model
                              :transition '((1 1) (0 1)) :sensor '((1 0))
                              :transition-noise '((0.01 0) (0 0.01))
                              :sensor-noise '((1)))
                             '(0 0) '((1 0) (0 1)) '(1 2 3 4 5))))
   (> (second (car *)) 0))

  "Generative programs of open-universe models (Chapter 15)."
  "(with 30 researchers: the sampled number can run to millions, and the"
  "papers with it)"
  ((multiple-value-list (generate-citation-world 20 30))
   (destructuring-bind (researchers papers citations) *
     (and (= (length citations) 20)
          (every #'(lambda (c) (member (citation-cited-paper c) papers)) citations)
          (every #'(lambda (c) (member (paper-author (citation-cited-paper c))
                                       researchers))
                 citations))))
  ((multiple-value-list (generate-seismic-world '((0 0) (45 90)) :duration 36000))
   (destructuring-bind (events detections) *
     (and events detections
          (some #'(lambda (d) (null (detection-event d))) detections)
          (every #'(lambda (d)
                     (or (null (detection-event d))
                         (> (detection-onset-time d)
                            (- (seismic-event-time (detection-event d)) 20))))
                 detections))))
  ((multiple-value-list (generate-radar-world 30))
   (destructuring-bind (aircraft blips) *
     (and aircraft blips
          (every #'(lambda (b) (<= 0 (blip-time b) 29)) blips)
          (some #'(lambda (b) (null (blip-source b))) blips)
          (some #'blip-source blips)
          (every #'(lambda (a)
                     (let ((times (sort (mapcar #'car (aircraft-track a)) #'<)))
                       (and (= (first times) (aircraft-entry-time a))
                            (equal times (iota (length times) (first times))))))
                 aircraft))))
  ((render '(#\l) 32 128)
   (and (equal (array-dimensions *) '(32 128))
        (= (loop for i below (array-total-size *) sum (row-major-aref * i))
           (count #\1 (cdr (assoc #\l *font*))))))
  ((multiple-value-list (generate-image))
   (destructuring-bind (image letters) *
     (let ((clean (render letters 32 128)))
       (approximately-equal
        (/ (loop for i below (array-total-size image)
                 sum (- (row-major-aref image i) (row-major-aref clean i)))
           (array-total-size image))
        0 0.08))))
  ((multiple-value-list (letter-bigram-model '("ab" "ab")))
   '(((#\a . 1)) ((#\a (#\b . 1)))))
  ((multiple-value-bind (initial transition) (letter-bigram-model '("ab" "ab"))
     (generate-markov-letters 20 initial transition))
   (every #'char= * (loop for i below (length *) collect (if (evenp i) #\a #\b))))

  "Value of information and an information-gathering agent (Figure 16.9):"
  "one of 4 blocks has oil worth 1000, each block costs 250, and a survey"
  "tells whether block 3 has oil; its value of information is 1000/4."
  ((setq survey (make-evidence-variable
                 :name 'survey-3 :values '(yes no) :cost 100
                 :likelihood #'(lambda (v s) (if (eq (eql s 3) (eq v 'yes)) 1 0)))))
  ((setq oil-utility #'(lambda (a s) (if (eq a 'none) 0 (- (if (eql a s) 1000 0) 250)))))
  ((value-of-perfect-information survey '((1 . 1/4) (2 . 1/4) (3 . 1/4) (4 . 1/4))
                                 '(1 2 3 4 none) oil-utility)
   (= * 250))
  ((setq oil-agent (make-information-gathering-agent
                    :belief '((1 . 1/4) (2 . 1/4) (3 . 1/4) (4 . 1/4))
                    :actions '(1 2 3 4 none) :utility oil-utility
                    :evidence (list survey))))
  ((funcall oil-agent nil) '(request survey-3))
  ((funcall oil-agent '(survey-3 . yes)) 3)
  ((funcall (make-information-gathering-agent
             :belief '((1 . 1/4) (2 . 1/4) (3 . 1/4) (4 . 1/4))
             :actions '(1 2 3 4 none) :utility oil-utility
             :evidence (list (make-evidence-variable
                              :name 'survey-3 :values '(yes no) :cost 300
                              :likelihood (evidence-variable-likelihood survey))))
            nil)
   (not (consp *)))

  "POMDP value iteration (Figure 17.16) on the two-state world of Section"
  "17.4: Go switches state and Stay stays, with probability 0.9; the sensor"
  "is right with probability 0.6; R(0) = 0 and R(1) = 1."
  ((setq two-state-pomdp
         (make-pomdp :states '(0 1) :actions '(stay go) :percepts '(0 1)
                     :transition #'(lambda (s a s2)
                                     (if (eq (= s s2) (eq a 'stay)) 0.9 0.1))
                     :sensor #'(lambda (e s) (if (= e s) 0.6 0.4))
                     :reward #'(lambda (s) s)
                     :gamma 1)))
  "With gamma = 1, the one-step plans [Stay] and [Go] of the book."
  ((mapcar #'car (pomdp-plans-backup two-state-pomdp (list (cons '(0 1) nil))))
   (approximately-equal * '((0.1 1.9) (0.9 1.1)) 1e-6))
  ((setf (pomdp-gamma two-state-pomdp) 0.9))
  ((setq pomdp-u (pomdp-value-iteration two-state-pomdp 0.1)))
  ((every #'(lambda (b)
              (approximately-equal (utility-of-belief pomdp-u b)
                                   (pomdp-bellman-backup two-state-pomdp pomdp-u b)
                                   0.02))
          (belief-grid 2 20))
   *)
  ((> (utility-of-belief pomdp-u '(0 1)) (utility-of-belief pomdp-u '(1 0))) *)
  ((pomdp-update-belief two-state-pomdp '(0.5 0.5) 'stay 0)
   (approximately-equal * '(0.6 0.4) 1e-6))

  "Value iteration [Fig. 17.6] gives the utilities of Fig. 17.3 for the"
  "4x3 world, and the policy of Fig. 17.2."
  ((setq U4x3 (value-iteration *4x3-mdp*)))
  ((mapcar #'(lambda (s) (gethash s U4x3))
           '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1)))
   (approximately-equal * '(0.705 0.762 0.812 0.655 0.868 0.611 0.660 0.918
                            0.388)
                        0.001))
  ((setq P4x3 (optimal-policy U4x3 (mdp-model *4x3-mdp*) (mdp-rewards *4x3-mdp*))))
  ((mapcar #'(lambda (s) (caar (gethash s P4x3)))
           '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1)))
   '(up up right left right left up right left))
  "The steps V_0 .. V_k of value iteration: V_1 is the reward of each"
  "state, and with gamma = 0.9 V_2(3,3) = -0.04 + 0.9 (0.8 * 1 - 0.1 * 0.04"
  "- 0.1 * 0.04); with the default reward the steps tend to the result of"
  "value iteration."
  ((setq V4x3 (value-iteration-sequence *4x3-mdp* 3)))
  ((length V4x3) 4)
  ((loop for s being the hash-keys of (mdp-rewards *4x3-mdp*)
         always (and (eql (gethash s (first V4x3)) 0)
                     (= (gethash s (second V4x3)) (gethash s (mdp-rewards *4x3-mdp*)))))
   *)
  ((gethash '(3 3) (third (value-iteration-sequence *4x3-mdp* 2 :gamma 0.9)))
   (approximately-equal * (+ -0.04 (* 0.9 (- 0.8 0.008))) 1e-6))
  ((let ((V (car (last (value-iteration-sequence *4x3-mdp* 300)))))
     (loop for s being the hash-keys of U4x3
           always (approximately-equal (gethash s V) (gethash s U4x3) 1e-4)))
   *)
  "With the rewards on the transitions (-0.04 for each step, and +1 or -1"
  "for the one into a terminal state) and gamma = 1, the terminal states"
  "are worth 0 and the others have the utilities of Fig. 17.3."
  ((let* ((R (mdp-rewards *4x3-mdp*))
          (terminals (mdp-terminal-states *4x3-mdp*))
          (V (car (last (value-iteration-sequence
                         *4x3-mdp* 200
                         :reward #'(lambda (s a s1) (declare (ignore a))
                                     (+ (gethash s R)
                                        (if (member s1 terminals :test #'equal)
                                            (gethash s1 R)
                                          0))))))))
     (list (gethash '(4 2) V) (gethash '(4 3) V)
           (mapcar #'(lambda (s) (gethash s V))
                   '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1)))))
   (and (eql (first *) 0) (eql (second *) 0)
        (approximately-equal (third *) '(0.705 0.762 0.812 0.655 0.868 0.611 0.660
                                         0.918 0.388)
                             0.0006)))
  "Policy evaluation [Section 17.2.2] of the optimal policy gives the same"
  "utilities, and policy iteration [Fig. 17.9] keeps that policy."
  ((value-determination P4x3 (copy-hash-table (mdp-rewards *4x3-mdp*) #'identity)
                        (mdp-model *4x3-mdp*) (mdp-rewards *4x3-mdp*))
   (approximately-equal (gethash '(1 1) *) 0.705 0.001))
  ((policy-iteration *4x3-mdp* U4x3)
   (equal (mapcar #'(lambda (s) (caar (gethash s *))) '((1 1) (3 1) (3 3)))
          '(up left right)))
  "A small MDP in which every policy ends: from A, Safe leads to B, whence"
  "Go wins with probability 0.8; Risky wins or loses with even odds."
  ((setq small-mdp (alists->mdp '((A (safe ((B 1.0)))
                                     (risky ((win 0.5) (lose 0.5))))
                                  (B (go ((win 0.8) (lose 0.2)))))
                                '((A -0.1) (B -0.1) (win 1) (lose -1))
                                :initial-state 'A :terminal-states '(win lose))))
  ((setq U (value-iteration small-mdp)))
  ((list (gethash 'A U) (gethash 'B U)) (approximately-equal * '(0.4 0.5) 1e-4))
  ((setq P (make-hash-table :test #'equal)))
  ((progn (setf (gethash 'A P) '((risky 1.0)) (gethash 'B P) '((go 1.0)))
          (setq U (value-determination P (copy-hash-table (mdp-rewards small-mdp)
                                                          #'identity)
                                       (mdp-model small-mdp)
                                       (mdp-rewards small-mdp)))
          (list (gethash 'A U) (gethash 'B U)))
   (approximately-equal * '(-0.1 0.5) 1e-4))
  "Policy iteration starts from Risky (the best move on the rewards alone)"
  "and switches to Safe."
  ((caar (gethash 'A (policy-iteration small-mdp))) 'safe)

  "Dynamic decision networks (Section 17.4.3): lookahead in the two-state"
  "POMDP goes to state 1, and then stays there."
  ((setq ddn-pomdp
         (make-pomdp :states '(0 1) :actions '(stay go) :percepts '(0 1)
                     :transition #'(lambda (s a s2)
                                     (if (eq (= s s2) (eq a 'stay)) 0.9 0.1))
                     :sensor #'(lambda (e s) (if (= e s) 0.6 0.4))
                     :reward #'(lambda (s) s)
                     :gamma 0.9)))
  ((multiple-value-list (ddn-lookahead ddn-pomdp '(1 0) 2))
   (and (eq (first *) 'go) (approximately-equal (second *) 0.81 1e-6)))
  ((ddn-lookahead ddn-pomdp '(0 1) 2) 'stay)
  ((ddn-lookahead ddn-pomdp '(0.9 0.1) 3) 'go)
  "An action-dependent POMDP, with P(e | s2, a) and R(s, a): written so,"
  "the same model gives the same lookahead, and a cost of 1 for going"
  "makes the one-step lookahead stay."
  ((setq ddn-pomdp-2
         (make-pomdp :states '(0 1) :actions '(stay go) :percepts '(0 1)
                     :transition (pomdp-transition ddn-pomdp)
                     :sensor #'(lambda (e s a) (declare (ignore a)) (if (= e s) 0.6 0.4))
                     :reward #'(lambda (s a) (declare (ignore a)) s)
                     :gamma 0.9 :action-dependent t)))
  ((mapcar #'(lambda (b) (multiple-value-list (ddn-lookahead ddn-pomdp-2 b 3)))
           '((1 0) (0 1) (0.9 0.1)))
   (equal * (mapcar #'(lambda (b) (multiple-value-list (ddn-lookahead ddn-pomdp b 3)))
                    '((1 0) (0 1) (0.9 0.1)))))
  ((progn (setf (pomdp-reward ddn-pomdp-2)
                #'(lambda (s a) (if (eq a 'go) (- s 1) s)))
          (multiple-value-list (ddn-lookahead ddn-pomdp-2 '(1 0) 1)))
   (and (eq (first *) 'stay) (= (second *) 0)))

  "Probability distributions [Section 12.3] and inference by enumeration of"
  "the full joint distribution of Fig. 12.3: P(Cavity | toothache) = 0.6."
  ((setq coin (make-prob-dist 'flip '((heads . 1) (tails . 1)))))
  ((typep coin 'prob-dist) t)
  ((prob-dist-probability coin 'heads) 1/2)
  ((prob-dist-probability (prob-dist-normalize (prob-dist-set coin 'edge 1))
                          'edge)
   1/2)
  ((prob-dist-values coin) '(heads tails edge))
  ((prob-dist-table (enumerate-joint-ask 'cavity '((toothache . t))
                                         *dentist-joint*))
   (approximately-equal * '((t . 0.6) (nil . 0.4)) 1e-6))
  ((prob-dist-table (enumerate-joint-ask 'cavity nil *dentist-joint*))
   (approximately-equal * '((t . 0.2) (nil . 0.8)) 1e-6))
  ((prob-dist-probability (enumerate-joint-ask 'toothache
                                               '((cavity . t) (catch . nil))
                                               *dentist-joint*)
                          t)
   (approximately-equal * 0.6 1e-6))
  "Independence on the joint: Toothache and Cavity are dependent, and a"
  "joint that is the product of its marginals is independent, exactly on"
  "rationals."
  ((independent? '(toothache cavity) *dentist-joint*) nil)
  ((independent? '(x y) (make-joint-prob-dist
                         :variables '(x y)
                         :table '(((t t) . 3/16) ((t nil) . 1/16)
                                  ((nil t) . 9/16) ((nil nil) . 3/16)))
                 0)
   t)
  ((independent? '(x y) (make-joint-prob-dist
                         :variables '(x y)
                         :table '(((0 0) . 0.25) ((0 1) . 0.5)
                                  ((1 1) . 0.125) ((1 0) . 0.125))))
   nil)

  "A Bayes net built by BAYES-NET, with a three-valued variable: the"
  "weather is sunny, rainy or cloudy, and the grass is wet."
  ((setq weather-net (bayes-net '((weather () ((sunny . 0.7) (rainy . 0.2)
                                               (cloudy . 0.1))
                                   (sunny rainy cloudy))
                                  (wet (weather) (((sunny) . 0.1)
                                                  ((rainy) . 0.9)
                                                  ((cloudy) . 0.3)))))))
  ((bn-variables weather-net) '(weather wet))
  ((enumeration-ask 'weather '((wet . t)) weather-net)
   (approximately-equal * '((sunny . 0.25) (rainy . 0.6429) (cloudy . 0.1071))
                        1e-4))
  ((enumeration-ask 'wet nil weather-net)
   (approximately-equal * '((t . 0.28) (nil . 0.72)) 1e-6))
  "Variable elimination sums the three values of the weather out, or keeps"
  "them for a query on it, as enumeration does."
  ((list (elimination-ask 'weather '((wet . t)) weather-net)
         (elimination-ask 'wet nil weather-net)
         (elimination-ask 'wet nil weather-net :order '(weather)))
   (approximately-equal * (list (enumeration-ask 'weather '((wet . t)) weather-net)
                                (enumeration-ask 'wet nil weather-net)
                                (enumeration-ask 'wet nil weather-net))
                        1e-6))
  "The burglary network in BIF gives the same answer as Figure 13.2:"
  ((setq bif-net (read-bif "network burglary { }
variable Burglary { type discrete [ 2 ] { True, False }; }
variable Earthquake { type discrete [ 2 ] { True, False }; }
variable Alarm { type discrete [ 2 ] { True, False }; }
variable JohnCalls { type discrete [ 2 ] { True, False }; }
variable MaryCalls { type discrete [ 2 ] { True, False }; }
probability ( JohnCalls | Alarm ) { (True) 0.90, 0.10; (False) 0.05, 0.95; }
probability ( MaryCalls | Alarm ) { (True) 0.70, 0.30; (False) 0.01, 0.99; }
probability ( Alarm | Burglary, Earthquake ) {
  (True, True) 0.95, 0.05; (True, False) 0.94, 0.06;
  (False, True) 0.29, 0.71; (False, False) 0.001, 0.999; }
probability ( Burglary ) { table 0.001, 0.999; }
probability ( Earthquake ) { table 0.002, 0.998; }")))
  ((length (bn-variables bif-net)) 5)
  ((enumeration-ask 'burglary '((johncalls . true) (marycalls . true)) bif-net)
   (approximately-equal * '((true . 0.2842) (false . 0.7158)) 1e-4))
  "The car insurance network, read from aima-data: only adolescents can be"
  "good students."
  ((setq insurance (insurance-net)))
  ((length (bn-variables insurance)) 27)
  ((enumeration-ask 'socioecon nil insurance)
   (approximately-equal * '((prole . 0.42) (middle . 0.36) (uppermiddle . 0.21)
                            (wealthy . 0.01))
                        1e-6))
  ((enumeration-ask 'age '((goodstudent . true)) insurance)
   (approximately-equal * '((adolescent . 1) (adult . 0) (senior . 0)) 1e-6))

  "A hybrid network (Fig. 13.5): the density of the linear Gaussian Cost,"
  "the probit of Buys, and P(buys | subsidy) = Phi(1 / sqrt(3)) = 0.7181"
  "by likelihood weighting."
  ((hybrid-bn-probability (third *crop-net*) 5 '((subsidy . t) (harvest . 10)))
   (approximately-equal * 0.398942 1e-5))
  ((hybrid-bn-probability (fourth *crop-net*) t '((cost . 6)))
   (approximately-equal * 0.5 1e-6))
  ((normal-cdf 1.96) (approximately-equal * 0.975 1e-4))
  ((setq tiny-hybrid (hybrid-bayes-net '((x :gaussian () () ((() . (() 0 1))))
                                         (y :probit () (x) ((() . (0 1))))))))
  ((hybrid-likelihood-weighting 'y nil tiny-hybrid 10000)
   (approximately-equal * '((t . 0.5) (nil . 0.5)) 0.03))
  ((hybrid-likelihood-weighting 'buys '((subsidy . t)) *crop-net* 10000)
   (approximately-equal * '((t . 0.7181) (nil . 0.2819)) 0.03))
  ((hybrid-likelihood-weighting 'subsidy '((buys . t)) *crop-net* 10000)
   (approximately-equal * '((t . 0.7181) (nil . 0.2819)) 0.03))

  "The umbrella DBN unrolled for 2 slices: exact inference gives the"
  "filtered and smoothed values of Section 14.2."
  ((setq umbrella-net (dbn-unroll *umbrella-dbn* 2)))
  ((typep *umbrella-dbn* 'dynamic-bayes-net) t)
  ((bn-variables umbrella-net) '(rain_0 rain_1 umbrella_1 rain_2 umbrella_2))
  ((enumeration-ask 'rain_2 '((umbrella_1 . t) (umbrella_2 . t)) umbrella-net)
   (approximately-equal * '((t . 0.8834) (nil . 0.1166)) 1e-4))
  ((enumeration-ask 'rain_1 '((umbrella_1 . t) (umbrella_2 . t)) umbrella-net)
   (approximately-equal * '((t . 0.8834) (nil . 0.1166)) 1e-4))
  "The structure of the umbrella HMM:"
  ((typep *umbrella-hmm* 'hmm) t)
  ((length (hmm-transition *umbrella-hmm*)) 2)

  "A decision network (Section 16.5): with no forecast leave the umbrella"
  "(expected utility 70), with a forecast of rain take it (58.71)."
  ((typep *umbrella-decision-network* 'decision-network) t)
  ((multiple-value-list
    (decision-network-best-action *umbrella-decision-network* nil))
   (and (eq (first *) 'leave) (approximately-equal (second *) 70 0.01)))
  ((decision-network-expected-utility *umbrella-decision-network* 'take nil)
   (approximately-equal * 35 0.01))
  ((multiple-value-list
    (decision-network-best-action *umbrella-decision-network* '((forecast . t))))
   (and (eq (first *) 'take) (approximately-equal (second *) 58.71 0.01)))
  "Evidence on a utility variable: knowing that it rains, take the umbrella"
  "(utility 70); knowing that it does not, leave it (100)."
  ((mapcar #'(lambda (rain)
	       (multiple-value-list
		(decision-network-best-action *umbrella-decision-network*
					      (list (cons 'rain rain)))))
	   '(t nil))
   (and (eq (first (first *)) 'take) (approximately-equal (second (first *)) 70 0.01)
	(eq (first (second *)) 'leave) (approximately-equal (second (second *)) 100 0.01)))

  "Edge cases: inference in Bayes nets.  Evidence on the query variable"
  "puts all the probability on its observed value."
  ((enumeration-ask 'burglary '((burglary . t)) *burglary-net*) '((t . 1) (nil . 0)))
  ((elimination-ask 'burglary '((burglary . nil) (johncalls . t)) *burglary-net*)
   '((t . 0) (nil . 1)))
  ((enumeration-ask 'weather '((weather . rainy)) weather-net)
   '((sunny . 0) (rainy . 1) (cloudy . 0)))
  "A single variable without evidence keeps its prior:"
  ((setq one-node-net (bayes-net '((a () 3/10)))))
  ((enumeration-ask 'a nil one-node-net) '((t . 3/10) (nil . 7/10)))
  ((elimination-ask 'a nil one-node-net) '((t . 3/10) (nil . 7/10)))
  "Probabilities 0 and 1: B is a copy of A, observed true."
  ((setq copy-net (bayes-net '((a () 1/2) (b (a) (((t) . 1) ((nil) . 0)))))))
  ((enumeration-ask 'a '((b . t)) copy-net) '((t . 1) (nil . 0)))
  ((elimination-ask 'a '((b . t)) copy-net) '((t . 1) (nil . 0)))
  ((rejection-sampling 'a '((b . t)) copy-net 100) '((t . 1) (nil . 0)))
  ((likelihood-weighting 'a '((b . t)) copy-net 100) '((t . 1) (nil . 0)))
  ((gibbs-ask 'a '((b . t)) copy-net 50) '((t . 1) (nil . 0)))
  "A certain root and a child that is never true; its observation is"
  "impossible, so rejection sampling keeps no sample."
  ((setq certain-net (bayes-net '((a () 1) (b (a) (((t) . 0) ((nil) . 1)))))))
  ((loop repeat 20 collect (prior-sample certain-net))
   (every #'(lambda (event) (equal event '((a . t) (b . nil)))) *))
  ((rejection-sampling 'a '((b . t)) certain-net 100) '((t . 0) (nil . 0)))
  ((prob-dist-table (enumerate-joint-ask 'cavity '((cavity . t)) *dentist-joint*))
   (approximately-equal * '((t . 1) (nil . 0)) 1e-6))
  ((prob-dist-probability (make-prob-dist 'x) 'a) 0)

  "Edge cases: temporal models.  No evidence leaves the prior; one"
  "observation makes smoothing equal to filtering."
  ((hmm-filter *umbrella-hmm* nil) '(0.5 0.5))
  ((forward-backward *umbrella-hmm* nil) nil)
  ((forward-backward *umbrella-hmm* '(t))
   (approximately-equal * (list (hmm-filter *umbrella-hmm* '(t))) 1e-6))
  ((hmm-viterbi *umbrella-hmm* '(t)) '(0))
  ((hmm-viterbi *umbrella-hmm* '(nil)) '(1))
  ((multiple-value-list (hmm-viterbi *umbrella-hmm* nil)) '(nil nil))
  ((mapcar (make-fixed-lag-smoother *umbrella-hmm* 3) '(t t)) '(nil nil))
  ((particle-filtering t 1 *umbrella-hmm*)
   (and (= (length *) 1) (member (first *) '(0 1))))
  ((kalman-filter (make-kalman-model :transition '((1)) :sensor '((1))
                                     :transition-noise '((1)) :sensor-noise '((1)))
                  '(0) '((1)) nil)
   nil)
  "With a noiseless sensor the estimate is the observation, with variance 0."
  ((kalman-filter (make-kalman-model :transition '((1)) :sensor '((1))
                                     :transition-noise '((1)) :sensor-noise '((0)))
                  '(0) '((1)) '(3))
   (approximately-equal * '(((3) . ((0)))) 1e-6))
  ((bn-variables (dbn-unroll *umbrella-dbn* 0)) '(rain_0))

  "Edge cases: decisions.  A single action is always chosen; an observation"
  "that does not depend on the state has no value."
  ((decision-network-best-action
    (make-decision-network :bn (bayes-net '((rain () 3/10))) :decision 'umbrella
                           :actions '(take) :utility-variables '(rain)
                           :utility #'(lambda (action event)
                                        (declare (ignore action))
                                        (if (event-value 'rain event) 1 0)))
    nil)
   'take)
  ((value-of-perfect-information
    (make-evidence-variable :name 'coin :values '(heads tails)
                            :likelihood #'(lambda (v s) (declare (ignore v s)) 1/2))
    '((1 . 1/4) (2 . 1/4) (3 . 1/4) (4 . 1/4)) '(1 2 3 4 none) oil-utility)
   0)
  ((funcall (make-information-gathering-agent
             :belief '((1 . 0) (2 . 1) (3 . 0) (4 . 0))
             :actions '(1 2 3 4 none) :utility oil-utility :evidence nil)
            nil)
   2)
  ((mapcar (make-dt-agent-program
            :prior '((rain . 1/2) (dry . 1/2)) :actions '(wait)
            :transition #'(lambda (s a s2) (declare (ignore a)) (if (eq s s2) 1 0))
            :sensor #'(lambda (e s) (declare (ignore e s)) 1)
            :utility #'(lambda (a s) (declare (ignore a s)) 0))
           '(t nil t))
   '(wait wait wait))

  "Edge cases: MDPs.  With only a terminal state the utility is its reward;"
  "a single action is the policy."
  ((gethash 'w (value-iteration (alists->mdp nil '((w 1)) :terminal-states '(w)))) 1)
  ((setq chain-mdp (alists->mdp '((a (go ((w 1))))) '((a -1) (w 5))
                                :initial-state 'a :terminal-states '(w))))
  ((gethash 'a (value-iteration chain-mdp)) 4)
  ((caar (gethash 'a (policy-iteration chain-mdp))) 'go)
  ((belief-grid 1 5) '((1)))
  "With gamma = 0 the utility of a belief state is its expected reward."
  ((setf (pomdp-gamma two-state-pomdp) 0))
  ((utility-of-belief (pomdp-value-iteration two-state-pomdp 0.1) '(1/2 1/2))
   (approximately-equal * 1/2 1e-6))
  ((nth-value 2 (generate-citation-world 0 3)) nil)
  "Edge cases of sampling: one variable keeps its prior, evidence on the"
  "query is a point mass, and no sample gives no estimate."
  ((loop repeat 2000 count (event-value 'a (prior-sample one-node-net)))
   (< 500 * 700))
  ((rejection-sampling 'a nil one-node-net 2000)
   (approximately-equal * '((t . 3/10) (nil . 7/10)) 0.05))
  ((likelihood-weighting 'a nil one-node-net 2000)
   (approximately-equal * '((t . 3/10) (nil . 7/10)) 0.05))
  ((gibbs-ask 'a nil one-node-net 2000)
   (approximately-equal * '((t . 3/10) (nil . 7/10)) 0.05))
  ((rejection-sampling 'a '((a . t)) copy-net 100) '((t . 1) (nil . 0)))
  ((likelihood-weighting 'a '((a . nil)) copy-net 100) '((t . 0) (nil . 1)))
  ((gibbs-ask 'a '((a . t)) copy-net 100) '((t . 1) (nil . 0)))
  ((list (rejection-sampling 'a nil copy-net 0)
	 (likelihood-weighting 'a nil copy-net 0))
   '(((t . 0) (nil . 0)) ((t . 0) (nil . 0))))
  "A full joint with one variable, and evidence of probability 0."
  ((prob-dist-table
    (enumerate-joint-ask 'a nil (make-joint-prob-dist :variables '(a)
						      :table '(((t) . 0.3)
							       ((nil) . 0.7)))))
   (approximately-equal * '((t . 0.3) (nil . 0.7)) 1e-6))
  ((prob-dist-table
    (enumerate-joint-ask 'cavity '((toothache . t)) 
			 (make-joint-prob-dist :variables '(toothache cavity)
					       :table '(((nil t) . 0.5)
							((nil nil) . 0.5)))))
   '((t . 0) (nil . 0)))
  "A query that is not in the net has no distribution; an empty net, and a"
  "BIF text with nothing, have no variable; BIF with one variable."
  ((enumeration-ask 'zork nil one-node-net) nil)
  ((bn-variables (bayes-net nil)) nil)
  ((bn-variables (read-bif "")) nil)
  ((enumeration-ask 'a nil (read-bif "network n { }
variable a { type discrete [ 2 ] { yes, no }; }
probability ( a ) { table 0.3, 0.7; }"))
   (approximately-equal * '((yes . 0.3) (no . 0.7)) 1e-6))
  ((handler-case (read-bif "probability ( b ) { table 0.3, 0.7; }")
     (error () :error))
   :error)
  ((hybrid-likelihood-weighting 'c nil (hybrid-bayes-net
					'((c :boolean () () ((() . 1)))))
				10)
   '((t . 1) (nil . 0)))
  ((handler-case (hybrid-likelihood-weighting 'zork nil *crop-net* 10)
     (error () :error))
   :error)
  "HMMs: impossible evidence gives zeros; one state; ties of Viterbi go to"
  "the smallest index; a fixed lag of 0 is filtering; particles resampled"
  "under impossible evidence keep their number."
  ((setq stuck-hmm (make-hmm :transition '((1 0) (0 1))
			     :sensor '((x 1 0) (y 0 1)) :prior '(1/2 1/2))))
  ((list (hmm-filter stuck-hmm '(x y)) (forward-backward stuck-hmm '(x y)))
   '((0 0) ((0 0) (0 0))))
  ((setq one-state-hmm (make-hmm :transition '((1)) :sensor '((z 1)) :prior '(1))))
  ((list (hmm-filter one-state-hmm '(z z)) (forward-backward one-state-hmm '(z z))
	 (hmm-viterbi one-state-hmm '(z z)))
   '((1) ((1) (1)) (0 0)))
  ((hmm-viterbi (make-hmm :transition '((1/2 1/2) (1/2 1/2))
			  :sensor '((x 1/2 1/2)) :prior '(1/2 1/2))
		'(x x))
   '(0 0))
  ((mapcar (make-fixed-lag-smoother *umbrella-hmm* 0) '(t t))
   (approximately-equal * (list (hmm-filter *umbrella-hmm* '(t))
				(hmm-filter *umbrella-hmm* '(t t)))
			1e-5))
  ((particle-filtering 'x 5 (make-hmm :transition '((1 0) (0 1))
				      :sensor '((x 0 0) (y 1 1)) :prior '(1/2 1/2)))
   (and (= (length *) 5) (subsetp * '(0 1))))
  ((particle-filtering 'z 3 one-state-hmm) '(0 0 0))
  "Distributions: weights that sum to 0 stay 0, one value gets all."
  ((prob-dist-table (make-prob-dist 'x '((a . 0) (b . 0)))) '((a . 0) (b . 0)))
  ((prob-dist-table (make-prob-dist 'x '((a . 1/2)))) '((a . 1)))
  "A DBN unrolled for one slice."
  ((bn-variables (dbn-unroll *umbrella-dbn* 1)) '(rain_0 rain_1 umbrella_1))
  "Open-universe models with nothing, or one thing, to generate: no letter,"
  "a single letter, one citation, no station, aircraft never detected."
  ((generate-markov-letters 0 '((#\a . 1)) nil) nil)
  ((generate-markov-letters 5 '((#\a . 1)) nil) (every #'(lambda (c) (eql c #\a)) *))
  ((let ((image (render nil 32 128)))
     (loop for i below (array-total-size image) sum (row-major-aref image i)))
   0)
  ((multiple-value-list (generate-citation-world 1 1))
   (destructuring-bind (researchers papers citations) *
     (and (= (length researchers) 1) (= (length citations) 1)
	  (member (citation-cited-paper (first citations)) papers))))
  ((multiple-value-list (generate-seismic-world nil :duration 100))
   (null (second *)))
  ((multiple-value-list (generate-seismic-world '((0 0)) :event-rate 0
						:noise-rate 0))
   '(nil nil))
  ((multiple-value-list (generate-radar-world 0)) '(nil nil))
  ((nth-value 1 (generate-radar-world
		 5 :aircraft-rate 1 :false-alarm-rate 0
		 :detection-probability #'(lambda (x) (declare (ignore x)) 0)))
   nil)
  "Decisions: tied actions give the first one, an outcome of probability 0"
  "does not count, and a DT agent with one possible state acts on it."
  ((decision-network-best-action
    (make-decision-network :bn (bayes-net '((rain () 3/10))) :decision 'umbrella
                           :actions '(take leave) :utility-variables '(rain)
                           :utility #'(lambda (action event)
                                        (declare (ignore action event))
                                        1))
    nil)
   'take)
  ((multiple-value-list
    (decision-network-best-action
     (make-decision-network :bn (bayes-net '((rain () 0))) :decision 'umbrella
			    :actions '(take leave) :utility-variables '(rain)
			    :utility #'(lambda (action event)
					 (if (eq (event-value 'rain event)
						 (eq action 'take))
					     1 0)))
     nil))
   '(leave 1))
  ((funcall (make-information-gathering-agent
             :belief '((1 . 1/2) (2 . 1/2)) :actions '(1 2)
	     :utility #'(lambda (a s) (if (eql a s) 1 0)) :evidence nil)
            nil)
   1)
  ((mapcar (make-dt-agent-program
            :prior '((rain . 1)) :actions '(take leave)
            :transition #'(lambda (s a s2) (declare (ignore a)) (if (eq s s2) 1 0))
            :sensor #'(lambda (e s) (declare (ignore e s)) 1)
            :utility #'(lambda (a s) (declare (ignore s)) (if (eq a 'take) 1 0)))
           '(t nil))
   '(take take))
  ((mapcar (make-dt-agent-program
            :prior '((rain . 1/2) (dry . 1/2)) :actions '(take leave)
            :transition #'(lambda (s a s2) (declare (ignore a)) (if (eq s s2) 1 0))
            :sensor #'(lambda (e s) (declare (ignore e s)) 1)
            :utility #'(lambda (a s) (declare (ignore a s)) 0))
           '(t nil))
   '(take take))
  "MDPs: zero rewards give zero utilities; policy iteration breaks ties at"
  "random; a terminal state has no policy and keeps its reward."
  ((setq zero-mdp (alists->mdp '((a (go ((w 1))))) '((a 0) (w 0))
			       :initial-state 'a :terminal-states '(w))))
  ((let ((u (value-iteration zero-mdp))) (list (gethash 'a u) (gethash 'w u)))
   '(0 0))
  ((setq tie-mdp (alists->mdp '((a (left ((w 1))) (right ((w 1))))) '((a -1) (w 5))
			      :initial-state 'a :terminal-states '(w))))
  ((let ((p (policy-iteration tie-mdp)))
     (list (caar (gethash 'a p)) (gethash 'w p)))
   (and (member (first *) '(left right)) (null (second *))))
  ((gethash '(4 3) (value-iteration *4x3-mdp*)) 1)
  "With every nonterminal reward 0 the 4x3 world costs nothing to cross:"
  "a policy that never risks (4 2) reaches (4 3) with probability 1, so"
  "the utility of (1 1) tends to 1 while (4 2) keeps its reward -1."
  ((let ((mdp (copy-mdp *4x3-mdp*)))
     (setf (mdp-rewards mdp) (copy-hash-table (mdp-rewards *4x3-mdp*) #'identity))
     (maphash #'(lambda (s r)
		  (declare (ignore r))
		  (unless (member s (mdp-terminal-states mdp) :test #'equal)
		    (setf (gethash s (mdp-rewards mdp)) 0)))
	      (mdp-rewards *4x3-mdp*))
     (let ((u (value-iteration mdp)))
       (list (gethash '(1 1) u) (gethash '(4 2) u))))
   (and (< 0.99 (first *) 1.000001) (= (second *) -1)))
  "A discount factor outside [0, 1] is rejected.  With gamma = 0.9 the"
  "utilities of the 4x3 world (Fig. 17.3 has gamma = 1) are those of"
  "aima-python's test within 0.002, the error of its looser stopping rule."
  ((mapcar #'(lambda (gamma)
	       (handler-case
		   (progn (value-iteration *4x3-mdp*
					   (copy-hash-table (mdp-rewards *4x3-mdp*)
							    #'identity)
					   :gamma gamma)
			  :ok)
		 (error () :error)))
	   '(-0.1 1.5 1))
   '(:error :error :ok))
  ((handler-case (value-determination (make-hash-table) (make-hash-table)
				      (make-hash-table) (make-hash-table)
				      :gamma 2)
     (error () :error))
   :error)
  ((let ((u (value-iteration *4x3-mdp*
			     (copy-hash-table (mdp-rewards *4x3-mdp*) #'identity)
			     :gamma 0.9)))
     (mapcar #'(lambda (s) (gethash s u))
	     '((1 1) (1 2) (1 3) (2 1) (2 3) (3 1) (3 2) (3 3) (4 1))))
   (approximately-equal * '(0.2965 0.3985 0.5094 0.2540 0.6496
			    0.3448 0.4864 0.7954 0.1299)
			0.001))
  "Policy evaluation with k = 0 simplified Bellman updates leaves U as it"
  "is, and with k = 1 does one update [Section 17.2.2]."
  ((let ((u (copy-hash-table (mdp-rewards chain-mdp) #'identity))
	 (p (policy-iteration chain-mdp)))
     (list (gethash 'a (value-determination p u (mdp-model chain-mdp)
					    (mdp-rewards chain-mdp) :k 0))
	   (gethash 'a (value-determination p u (mdp-model chain-mdp)
					    (mdp-rewards chain-mdp) :k 1))))
   '(-1 4))
  ((mapcar #'cadr (gethash '(4 3) (mdp-model *4x3-mdp*))) '(nil nil nil nil))
  ((let ((p (policy-iteration tie-mdp)))
     (gethash 'w (value-determination p (copy-hash-table (mdp-rewards tie-mdp)
							 #'identity)
				      (mdp-model tie-mdp) (mdp-rewards tie-mdp))))
   5)
  ((hash-table-count (value-determination (make-hash-table :test #'equal)
					  (make-hash-table :test #'equal)
					  (make-hash-table) (make-hash-table)))
   0)
  "POMDPs: a lookahead of depth 0 values every action at 0; with one state,"
  "rewards 1 and gamma 1/2 the utility is 2."
  ((multiple-value-list (ddn-lookahead ddn-pomdp '(1 0) 0)) '(stay 0.0))
  ((setq one-pomdp
	 (make-pomdp :states '(0) :actions '(stay) :percepts '(0)
		     :transition #'(lambda (s a s2) (declare (ignore s a s2)) 1)
		     :sensor #'(lambda (e s) (declare (ignore e s)) 1)
		     :reward #'(lambda (s) (declare (ignore s)) 1)
		     :gamma 0.5)))
  ((multiple-value-list (ddn-lookahead one-pomdp '(1) 2)) '(stay 1.5))
  ((utility-of-belief (pomdp-value-iteration one-pomdp 0.01) '(1))
   (approximately-equal * 2 0.02))
  "HMMs with more states and symbols: Viterbi agrees with the enumeration"
  "of all the paths, in exact arithmetic."
  ((setq hmm3 (make-hmm :transition '((3/5 3/10 1/10) (1/5 1/2 3/10)
                                      (1/10 1/5 7/10))
                        :sensor '((a 7/10 1/5 1/10) (b 1/5 1/2 3/10)
                                  (c 1/10 3/10 3/5))
                        :prior '(1/3 1/3 1/3))))
  ((let* ((ev '(a c b c))
          (tt (hmm-transition hmm3))
          (predicted (loop for j below 3
                           collect (loop for i below 3
                                         sum (* (nth i (hmm-prior hmm3))
                                                (nth j (nth i tt))))))
          (joint #'(lambda (path)
                     (let ((p (* (nth (first path) predicted)
                                 (nth (first path) (hmm-sensor-vector hmm3 'a)))))
                       (loop for (previous s) on path
                             for e in (rest ev)
                             while s
                             do (setf p (* p (nth s (nth previous tt))
                                           (nth s (hmm-sensor-vector hmm3 e)))))
                       p)))
          (paths '(nil)))
     (dotimes (k 4)
       (setf paths (loop for path in paths
                         nconc (loop for s below 3 collect (cons s path)))))
     (multiple-value-bind (path probabilities) (hmm-viterbi hmm3 ev)
       (and (equal path (the-biggest joint paths))
            (= (* (car (last probabilities))
                  (loop for j below 3
                        sum (* (nth j predicted)
                               (nth j (hmm-sensor-vector hmm3 'a)))))
               (funcall joint path)))))
   t)
  ((forward-backward hmm3 '(a c b c))
   (and (= (length *) 4) (every #'(lambda (s) (= (reduce #'+ s) 1)) *)))
  "Sampling a deterministic HMM, and a mixture of two HMMs:"
  ((setq hmm-ab (make-hmm :transition '((0 1) (1 0))
                          :sensor '((x 1 0) (y 0 1))
                          :prior '(1 0))))
  ((multiple-value-list (hmm-sample hmm-ab 4)) '((1 0 1 0) (y x y x)))
  ((setq hmm-c (make-hmm :transition '((1)) :sensor '((z 1)) :prior '(1))))
  ((multiple-value-list (hmm-mixture (list hmm-ab hmm-c) '(1/4 3/4)))
   (destructuring-bind (mix blocks) *
     (and (equal blocks '((0 . 0) (0 . 1) (1 . 0)))
          (equal (hmm-prior mix) '(1/4 0 3/4))
          (equal (hmm-transition mix) '((0 1 0) (1 0 0) (0 0 1)))
          (equal (hmm-sensor-vector mix 'z) '(0 0 1))
          (equal (hmm-sensor-vector mix 'x) '(1 0 0))
          "the filtered mass of each block is the posterior of its model"
          (equal (hmm-forward mix (hmm-prior mix) 'y) '(0 1 0)))))
  "The vacuum robot in a maze (Section 14.3.2), with its three policies:"
  ((setq small-maze '("#####" "#...#" "#.#.#" "#####")))
  ((multiple-value-list (maze-hmm small-maze 0.1d0))
   (destructuring-bind (walk states) *
     (and (equal states '((1 1) (1 2) (1 3) (2 1) (2 3)))
          (every #'(lambda (row) (approximately-equal (reduce #'+ row) 1 1e-9))
                 (hmm-transition walk))
          "(1 2) has two free neighbours"
          (= (nth 0 (nth 1 (hmm-transition walk))) 0.5d0)
          "(2 1) has walls south, west and east"
          (approximately-equal (nth 3 (hmm-sensor-vector walk '(nil t t t)))
                               (expt 0.9d0 4) 1e-12)
          (loop for i below 5
                always (approximately-equal
                        (loop for entry in (hmm-sensor walk)
                              sum (nth i (cdr entry)))
                        1 1e-9)))))
  ((hmm-transition (maze-hmm small-maze 0.1d0 :policy :southeast :bias 1d0))
   (and (approximately-equal (+ (nth 1 (first *)) (nth 3 (first *))) 1 1e-9)
        "only the east neighbour of (1 2) is south or east of it"
        (approximately-equal (nth 2 (second *)) 1 1e-9)))
  ((multiple-value-list (maze-hmm small-maze 0.1d0 :policy :bump))
   (destructuring-bind (bump states) *
     (flet ((index (s) (position s states :test #'equal)))
       (and (= (length states) 20)
            (= (nth (index '((1 3) :e)) (nth (index '((1 2) :e)) (hmm-transition bump)))
               1)
            "blocked going east: west or south at random"
            (= (nth (index '((2 3) :s)) (nth (index '((1 3) :e)) (hmm-transition bump)))
               0.5d0)))))
  )
