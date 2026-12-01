;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: search/agents/td-self-play.lisp

;;;; TD Learning of an Evaluation Function by Self-Play [Ex. 21.9]

;;; Two agents share a linear evaluation function U(s) = theta . f(s), from
;;; the point of view of the first player of the game, and play each
;;; other; after every move the weights take the generalized TD step of
;;; Equation 21.13 (with gamma = 1) towards the evaluation of the next
;;; state.  The game gives a reward only when it ends: the utility of the
;;; final state for the first player, which is then the value of s'.

(defun ttt-linear-features (state)
  "Features of a 3x3 tic-tac-toe state between X and O, for an evaluation
  from the point of view of X: the number of lines holding one X and no O,
  and one O and no X; who holds the centre; and the number of lines
  holding two X and no O, and two O and no X, counted separately when X
  and when O is to move (a pair of the player to move wins at once)."
  (let ((board (game-state-board state))
        (f (make-list 8 :initial-element 0))
        (turn (if (eq (current-player state) 'X) 0 2)))
    (dolist (line (ttt-lines 3) f)
      (let* ((marks (mapcar #'(lambda (xy) (aref board (first xy) (second xy)))
                            line))
             (x (count 'X marks))
             (o (count 'O marks)))
        (cond ((and (= x 1) (= o 0)) (incf (nth 0 f)))
              ((and (= x 0) (= o 1)) (incf (nth 1 f)))
              ((and (= x 2) (= o 0)) (incf (nth (+ 4 turn) f)))
              ((and (= x 0) (= o 2)) (incf (nth (+ 5 turn) f))))))
    (setf (nth 2 f) (if (eq (aref board 1 1) 'X) 1 0)
          (nth 3 f) (if (eq (aref board 1 1) 'O) 1 0))
    f))

(defun ttt-lines (n)
  "The rows, columns and two diagonals of an NxN board, as lists of (x y)."
  (append (loop for y below n collect (loop for x below n collect (list x y)))
          (loop for x below n collect (loop for y below n collect (list x y)))
          (list (loop for i below n collect (list i i))
                (loop for i below n collect (list i (- n 1 i))))))

(defun linear-evaluation (game weights features state)
  "The utility of STATE for the first player of GAME: the true one in a
  terminal state, the linear function WEIGHTS . FEATURES(STATE) otherwise."
  (if (game-over? game state)
      (getf (game-state-scores state) (first (game-players game)) 0)
      (reduce #'+ (mapcar #'* weights (funcall features state)))))

(defun linear-evaluation-player (weights features &optional (depth 0))
  "A function of a game and a state that returns a move, chosen by
  alpha-beta search cut off after DEPTH replies (with DEPTH 0, it just
  looks one move ahead), evaluating the states with the linear function
  from the point of view of the player to move."
  #'(lambda (game state)
      (let ((first-player (first (game-players game))))
        (flet ((evaluate (s)
                 (let ((u (linear-evaluation game weights features s)))
                   (mapcar #'(lambda (player)
                               (if (eq player first-player) u (- u)))
                           (game-state-players s)))))
          (if (= depth 0)
              (let ((me (current-player state)))
                (the-biggest
                 #'(lambda (move)
                     (let ((s (make-move game state move)))
                       (elt (evaluate s)
                            (position me (game-state-players s)))))
                 (legal-moves game state)))
              (alpha-beta-cutoff-decision state game #'evaluate
                                          (+ depth 1)))))))

(defun td-self-play (game features &key (episodes 2000) (alpha 0.01)
                                        (epsilon 0.1) weights)
  "Play EPISODES games of GAME between two agents that share a linear
  evaluation function over FEATURES and move greedily on it (or at random
  with probability EPSILON), and after every move update the weights:
  theta_i <- theta_i + alpha (U(s') - U(s)) f_i(s), where U(s') is the true
  utility when s' ends the game.  Return the list of the weights."
  (let ((weights (or (copy-list weights)
                     (make-list (length (funcall features
                                                 (game-initial-state game)))
                                :initial-element 0d0))))
    (dotimes (episode episodes weights)
      (let ((state (game-initial-state game)))
        (loop until (game-over? game state) do
          (let* ((moves (legal-moves game state))
                 (move (if (< (random 1.0) epsilon)
                           (random-element moves)
                           (funcall (linear-evaluation-player weights features)
                                    game state)))
                 (successor (make-move game state move))
                 (f (funcall features state))
                 (delta (- (linear-evaluation game weights features successor)
                           (linear-evaluation game weights features state))))
            (setf weights (mapcar #'(lambda (w x) (+ w (* alpha delta x)))
                                  weights f)
                  state successor)))))))
