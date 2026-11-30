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
  ((multiple-value-list (generate-citation-world 20))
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
  )
