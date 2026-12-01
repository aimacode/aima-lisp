;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/domains/vacuum-maze.lisp

;;;; Localization of the Vacuum Robot in a Maze (Section 14.3.2)

;;; A maze is a list of strings, where #\# is a wall and any other character
;;; a free square; a square is the list (row column), and north is up.  The
;;; robot has a sensor that reports, for each of the headings N, S, W and E,
;;; whether there is a wall next to it, each bit wrong with probability
;;; epsilon: an evidence value is the list of the four bits (T for a wall).

(defparameter *maze-headings* '((:n -1 0) (:s 1 0) (:w 0 -1) (:e 0 1))
  "Each heading with the change of row and column of a move that way.")

(defun maze-cells (maze)
  "The free squares of the maze, row by row."
  (loop for row in maze
        for r from 0
        nconc (loop for c below (length row)
                    unless (char= (char row c) #\#)
                      collect (list r c))))

(defun maze-move (cell heading)
  "The square next to CELL in the direction of HEADING."
  (let ((delta (rest (assoc heading *maze-headings*))))
    (list (+ (first cell) (first delta)) (+ (second cell) (second delta)))))

(defun maze-free-p (maze cell heading)
  "Is the square next to CELL in the direction of HEADING free?"
  (destructuring-bind (r c) (maze-move cell heading)
    (and (< -1 r (length maze))
         (< -1 c (length (nth r maze)))
         (char/= (char (nth r maze) c) #\#))))

(defun maze-readings ()
  "The 16 possible readings of the wall sensor."
  (let ((readings '(nil)))
    (dotimes (k 4 readings)
      (setf readings (loop for tail in readings
                           nconc (list (cons t tail) (cons nil tail)))))))

(defun maze-moves (maze state policy bias)
  "The alist of the successors of STATE with their probabilities, for the
  robot that follows POLICY (see MAZE-HMM)."
  (let* ((cell (if (eq policy :bump) (first state) state))
         (free (remove-if-not #'(lambda (h) (maze-free-p maze cell h))
                              (mapcar #'first *maze-headings*)))
         (southeast (intersection free '(:s :e))))
    (cond ((eq policy :bump)
           (if (member (second state) free)
               (let ((h (second state)))
                 (list (cons (list (maze-move cell h) h) 1d0)))
               (mapcar #'(lambda (h)
                           (cons (list (maze-move cell h) h)
                                 (/ 1d0 (length free))))
                       free)))
          ((and (eq policy :southeast) southeast)
           (mapcar #'(lambda (h)
                       (cons (maze-move cell h)
                             (+ (/ (- 1d0 bias) (length free))
                                (if (member h southeast)
                                    (/ bias (length southeast))
                                    0))))
                   free))
          (t (mapcar #'(lambda (h)
                         (cons (maze-move cell h) (/ 1d0 (length free))))
                     free)))))

(defun maze-sensor-model (maze cells epsilon)
  "The sensor alist: for each reading, the vector of its probabilities in
  the squares CELLS of the states."
  (let ((walls (mapcar #'(lambda (cell)
                           (mapcar #'(lambda (h)
                                       (not (maze-free-p maze cell h)))
                                   (mapcar #'first *maze-headings*)))
                       cells)))
    (mapcar #'(lambda (reading)
                (cons reading
                      (mapcar #'(lambda (w)
                                  (let ((wrong
                                          (count nil (mapcar #'eq reading w))))
                                    (* (expt epsilon wrong)
                                       (expt (- 1 epsilon) (- 4 wrong)))))
                              walls)))
            (maze-readings))))

(defun maze-hmm (maze epsilon &key (policy :random) (bias 0))
  "The localization HMM of the vacuum robot in MAZE, with a sensor whose
  bits are each wrong with probability EPSILON, and a transition model that
  follows the POLICY of the robot:
  :RANDOM, a move to a free neighbour chosen uniformly, as in the book;
  :SOUTHEAST, with probability BIAS a move to one of the free neighbours to
  the south or east, if there are any, and otherwise a random move
  [Exercise 14.7 (15.7 in the 3rd edition)];
  :BUMP, going straight on as long as it can, and taking a new heading at
  random among the free ones when it meets a wall [Exercise 14.8]; its
  states are then the lists (cell heading).
  The prior is uniform.  Return the HMM and, as a second value, the list of
  its states (cells, or (cell heading) lists)."
  (let* ((cells (maze-cells maze))
         (states (if (eq policy :bump)
                     (loop for cell in cells
                           nconc (mapcar #'(lambda (h) (list cell (first h)))
                                         *maze-headings*))
                     cells))
         (n (length states))
         (index (make-hash-table :test #'equal)))
    (loop for s in states for i from 0 do (setf (gethash s index) i))
    (values
     (make-hmm
      :transition (mapcar #'(lambda (s)
                              (let ((row (make-list n :initial-element 0d0)))
                                (dolist (move (maze-moves maze s policy bias)
                                              row)
                                  (incf (nth (gethash (car move) index) row)
                                        (cdr move)))))
                          states)
      :sensor (maze-sensor-model
               maze
               (if (eq policy :bump) (mapcar #'first states) states)
               epsilon)
      :prior (make-list n :initial-element (/ 1d0 n)))
     states)))
