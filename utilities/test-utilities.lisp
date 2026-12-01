;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: utilities/test.lisp

;;;; Test cases for the basic utilities

(deftest utilities
  "Test all the utility functions."

  "Test the CLOS implementation"
  ((defstructure shape))
  ((defstructure (triangle (:include shape))
     base height))
  ((defstructure (rectangle (:include shape))
     height width))
  ((defmethod area ((x triangle))
     (* 1/2 (triangle-base x) (triangle-height x))))
  ((defmethod area ((x rectangle))
     (* (rectangle-height x) (rectangle-width x))))
  ((area (make-triangle :base 10 :height 10)) (equal * 50))
  ((area (make-rectangle :width 10 :height 10)) (equal * 100))
  ((defmethod features ((x shape)) 
     '(shapely)))
  ((defmethod features ((x triangle))
     (cons (if (eql 0 (triangle-base x)) 'line 'triangle)
	   (call-next-method))))
  ((features (make-triangle :base 0 :height 10)) (equal * '(line shapely)))
  ((features (make-triangle :base 1 :height 10)) (equal * '(triangle shapely)))

  "Now, some operations on lists."
  ((length>1 '(a b c)) *)
  ((random-element '(a b c)) (member * '(a b c)))
  ((mappend #'reverse '((a b c) (1 2 3))) (equal * '(c b a 3 2 1)))
  ((starts-with '(hi there) 'hi) *)
  ((last1 '(a b c)) (eq * 'c))
  ((transpose '((a b c) (d e f))) (equal * '((a d) (b e) (c f))))
  ((setq l '(a b c)))
  ((deletef 'a l) (equal l '(b c)))

  "Now for 2-dimensional points."
  ((xy-add (@ 1 2) (@ 10 20)) (equal * (@ 11 22)))
  ((xy-distance (@ 0 0) (@ 3 4)) (= * 5))

  "Numeric utilities"
  ((average '(10 20 30)) (= * 20))
  ((sum '(10 20 30)) (= * 60))
  ((sum '(1 2 3) #'square) (= * 14))
  ((random-integer 8 10) (member * '(8 9 10)))
  ((fuzz 10) (<= 9 * 11))
  ((round-off 3.14159 .01) (< 3.139 * 3.141))

  "Other"
  ((stringify '(a b c)) (equalp * "(A B C)"))
  ((concat-symbol 'a 1) (eq * 'a1))
  ((funcall (compose #'- #'sqrt) 16) (= * -4))
  ((setq nums '(1 2 3 4 -5 -2 -1)))
  ((the-biggest #'identity nums) (eql * 4))
  ((the-biggest #'abs nums) (eql * -5))
  ((the-biggest-that #'identity #'oddp nums) (eql * 3))
  ((the-smallest-random-tie #'abs nums) (member * '(1 -1)))

  "Now test the priority queue code."
  ((heap-sort '(1 4 3 5 2 0)) (equal * '(0 1 2 3 4 5)))
  ((heap-sort '(1 4 3 5 2 6) :key #'-) (equal * '(6 5 4 3 2 1)))
  "The queues of the search algorithms: FIFO, LIFO and by priority."
  ((let ((q (make-empty-queue)))
     (enqueue-at-end q (list 1 2))
     (enqueue-at-end q (list 3))
     (list (remove-front q) (remove-front q) (remove-front q)
	   (empty-queue? q)))
   '(1 2 3 t))
  ((let ((q (make-empty-queue)))
     (enqueue-at-front q (list 1 2))
     (enqueue-at-front q (list 3))
     (list (remove-front q) (remove-front q) (remove-front q)))
   '(3 1 2))
  ((let ((q (make-empty-queue)))
     (enqueue-by-priority q (list 5 1 3) #'identity)
     (enqueue-by-priority q (list 2) #'identity)
     (list (remove-front q) (remove-front q) (remove-front q) (remove-front q)
	   (empty-queue? q)))
   '(1 2 3 5 t))

  "Now destructuring-bind"
  ((destructuring-bind ((a . b) c &rest d &key e (f 5)) '((1 . 2) 3 :e 4)
     (list a b c d e f)) (equal * '(1 2 3 (:e 4) 4 5)))

  "POWERS-OF-2: a generator, consumed one element at a time."
  ((generator-take (make-powers-of-2) 5) '(1 2 4 8 16))

  "Binary search trees, ordered by a key."
  ((setq tree (create-sorted-tree '(5 3 8 1) #'identity)) *)
  ((least-key tree) (equal * 1))
  ((largest-key tree) (equal * 8))
  ((pop-least-element tree) (equal * 1))
  ((least-key tree) (equal * 3))

  "Edge cases of the queues: empty input, a single element, ties, and a"
  "FIFO queue refilled after it was emptied."
  ((heap-sort nil) nil)
  ((heap-sort '(7)) '(7))
  ((heap-sort '(2 1 2 1)) '(1 1 2 2))
  ((let ((q (make-empty-queue)))
     (enqueue-by-priority q nil #'identity)
     (empty-queue? q))
   t)
  ((let ((q (make-empty-queue)))
     (enqueue-at-end q nil)
     (empty-queue? q))
   t)
  ((let ((q (make-empty-queue)))
     (enqueue-at-end q (list 1))
     (remove-front q)
     (enqueue-at-end q (list 2 3))
     (enqueue-at-end q (list 4))
     (list (remove-front q) (remove-front q) (remove-front q)
	   (empty-queue? q)))
   '(2 3 4 t))
  ((let ((q (make-empty-queue)))
     (enqueue-by-priority q (list '(a . 1) '(b . 1) '(c . 0)) #'cdr)
     (list (car (remove-front q))
	   (sort (list (car (remove-front q)) (car (remove-front q)))
		 #'string<)))
   '(c (a b)))
  "POWERS-OF-2: taking nothing, and two independent generators."
  ((generator-take (make-powers-of-2) 0) nil)
  ((generator-take (make-powers-of-2) 1) '(1))
  "The powers of 2 do not overflow: 2^100 is a bignum."
  ((nth 100 (generator-take (make-powers-of-2) 101)) (expt 2 100))
  ((let ((g1 (make-powers-of-2)) (g2 (make-powers-of-2)))
     (generator-take g1 3)
     (list (funcall g1) (funcall g2)))
   '(8 1))
  )
