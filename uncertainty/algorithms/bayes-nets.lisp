;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: uncertainty/algorithms/bayes-nets.lisp

;;;; Bayesian Networks: Exact and Approximate Inference (Chapter 13)

;;; A Bayesian network is a list of nodes in topological order (parents
;;; before children).  A variable is Boolean, with values T and NIL, unless
;;; its node lists other VALUES.  The conditional probability table (CPT)
;;; of a node is an alist that maps the list of the values of its parents
;;; to P(variable = T | parents) for a Boolean variable, or to the
;;; distribution of the variable, an alist ((value . p) ...), otherwise.
;;; Enumeration and variable elimination work on every network, the
;;; sampling algorithms on Boolean networks only.
;;; An event (an assignment of values to some variables) is an alist of
;;; (variable . value) pairs.  A distribution is returned as the alist
;;; ((T . p) (NIL . 1-p)).

(defstruct (bn-node (:type list))
  variable parents cpt (values '(t nil)))

(defstruct bayes-net
  (nodes nil))            ; in topological order

(defun bayes-net (specs)
  "Build a Bayes net from a list of (variable parents cpt [values])
  specifications, given in topological order.  The CPT of a node without
  parents may be just the number P(variable = T), or its distribution."
  (make-bayes-net
   :nodes (mapcar #'(lambda (spec)
                      (destructuring-bind (variable parents cpt
                                           &optional (values '(t nil)))
                          spec
                        (make-bn-node :variable variable :parents parents
                                      :values values
                                      :cpt (if (and (null parents)
                                                    (or (numberp cpt)
                                                        (not (consp (caar cpt)))))
                                               (list (cons nil cpt))
                                             cpt))))
                  specs)))

(defun bn-variables (bn)
  "The variables of the network, in topological order."
  (mapcar #'bn-node-variable (bayes-net-nodes bn)))

(defun bn-variable-node (variable bn)
  (find variable (bayes-net-nodes bn) :key #'bn-node-variable))

(defun bn-children (variable bn)
  "The nodes that have VARIABLE among their parents."
  (remove-if-not #'(lambda (node) (member variable (bn-node-parents node)))
                 (bayes-net-nodes bn)))

(defun event-value (variable event)
  "The value of VARIABLE in EVENT (an alist)."
  (cdr (assoc variable event)))

(defun event-assigns? (variable event)
  "Does EVENT give a value to VARIABLE?"
  (assoc variable event))

(defun extend-event (event variable value)
  "A copy of EVENT with VARIABLE set to VALUE."
  (cons (cons variable value) (remove variable event :key #'car)))

(defun bn-probability (node value event)
  "P(variable = VALUE | parents), with the parents' values taken from EVENT."
  (let ((p (cdr (assoc (mapcar #'(lambda (parent) (event-value parent event))
                               (bn-node-parents node))
                       (bn-node-cpt node) :test #'equal))))
    (cond ((consp p) (probability-of value p))
          (value p)
          (t (- 1 p)))))

(defun bn-relevant-nodes (variables bn)
  "The nodes of VARIABLES and of their ancestors, in topological order;
  the other variables are irrelevant to a query on VARIABLES."
  (let ((relevant (copy-list variables)))
    (dolist (node (reverse (bayes-net-nodes bn)))
      (when (member (bn-node-variable node) relevant)
        (setf relevant (union (bn-node-parents node) relevant))))
    (remove-if-not #'(lambda (node) (member (bn-node-variable node) relevant))
                   (bayes-net-nodes bn))))

(defun boolean-distribution (p-true p-false)
  "Normalize the two numbers into the distribution ((T . p) (NIL . 1-p))."
  (normalize-distribution (list (cons t p-true) (cons nil p-false))))

;;;; Conditional Independence in Bayesian Networks [Section 13.2.1]

(defun bn-variable-list (variables)
  "A single variable, or a list of variables, as a list."
  (if (listp variables) variables (list variables)))

(defun markov-blanket (variable bn)
  "The Markov blanket of VARIABLE in BN, in topological order: its parents,
  its children and the other parents of its children.  Given its Markov
  blanket, a variable is conditionally independent of every other variable
  of the network."
  (let* ((children (bn-children variable bn))
         (blanket (append (bn-node-parents (bn-variable-node variable bn))
                          (mapcar #'bn-node-variable children)
                          (mapcan #'(lambda (child) (copy-list (bn-node-parents child)))
                                  children))))
    (remove-if-not #'(lambda (v) (and (not (eq v variable)) (member v blanket)))
                   (bn-variables bn))))

(defun d-separated? (x y z bn)
  "Are the variables X and Y of BN d-separated by the variables Z (each a
  variable or a list of variables)?  If so, X and Y are conditionally
  independent given Z in every distribution that the network can carry.
  The search is the reachability one of Koller and Friedman (2009,
  Algorithm 3.1), a form of the Bayes ball of Shachter (1998): a trail
  from X is followed node by node, remembering whether it entered the node
  from a child (going up) or from a parent (going down).  A node not in Z
  lets the trail through, except that a trail going down cannot turn up
  again; a node in Z blocks it, except that a trail going down into a node
  that is in Z or has a descendant in Z (the common effect of a
  v-structure) turns up to the parents.  X and Y are d-separated when no
  node of Y is reached."
  (let ((x (bn-variable-list x)) (y (bn-variable-list y)) (z (bn-variable-list z))
        (ancestors nil) (reached nil) (visited nil))
    (flet ((parents (v) (bn-node-parents (bn-variable-node v bn)))
           (children (v) (mapcar #'bn-node-variable (bn-children v bn))))
      ;; the nodes of Z and their ancestors, through which a v-structure is active
      (let ((frontier (copy-list z)))
        (loop while frontier
              do (let ((v (pop frontier)))
                   (unless (member v ancestors)
                     (push v ancestors)
                     (setf frontier (append (parents v) frontier))))))
      (let ((frontier (mapcar #'(lambda (v) (cons v :up)) x)))
        (loop while frontier
              do (let* ((entry (pop frontier))
                        (v (car entry))
                        (direction (cdr entry)))
                   (unless (member entry visited :test #'equal)
                     (push entry visited)
                     (unless (member v z) (pushnew v reached))
                     (cond ((and (eq direction :up) (not (member v z)))
                            (dolist (p (parents v)) (push (cons p :up) frontier))
                            (dolist (c (children v)) (push (cons c :down) frontier)))
                           ((eq direction :down)
                            (unless (member v z)
                              (dolist (c (children v)) (push (cons c :down) frontier)))
                            (when (member v ancestors)
                              (dolist (p (parents v)) (push (cons p :up) frontier))))))))))
    (notany #'(lambda (v) (member v reached)) y)))

;;;; Exact Inference by Enumeration [Figure 13.11]

(defun observed-distribution (query e bn)
  "The distribution of a QUERY variable that the evidence E observes: all
  the probability on its observed value."
  (mapcar #'(lambda (value)
              (cons value (if (equal value (event-value query e)) 1 0)))
          (bn-node-values (bn-variable-node query bn))))

(defun enumeration-ask (query e bn)
  "The distribution of the QUERY variable given the evidence event E.
  Only the ancestors of the query and evidence variables are enumerated."
  (when (event-assigns? query e)
    (return-from enumeration-ask (observed-distribution query e bn)))
  (let ((nodes (bn-relevant-nodes (cons query (mapcar #'car e)) bn)))
    (normalize-distribution
     (mapcar #'(lambda (value)
                 (cons value (enumerate-all nodes (extend-event e query value))))
             (bn-node-values (bn-variable-node query bn))))))

(defun enumerate-all (nodes e)
  "Sum the product of the CPT entries of NODES over their unassigned
  variables, with the other variables fixed by the event E."
  (if (null nodes)
      1
    (let* ((node (first nodes))
           (Y (bn-node-variable node)))
      (if (event-assigns? Y e)
          (* (bn-probability node (event-value Y e) e)
             (enumerate-all (rest nodes) e))
        (reduce #'+ (mapcar #'(lambda (value)
                                (* (bn-probability node value e)
                                   (enumerate-all (rest nodes)
                                                  (extend-event e Y value))))
                            (bn-node-values node)))))))

;;;; Exact Inference by Variable Elimination [Figure 13.13]

;;; A factor has a list of variables and a table, an alist that maps each
;;; list of values of those variables to a number.  A variable is Boolean
;;; unless the alist DOMAINS of the factor, ((variable . values) ...),
;;; gives its values.  The entries are looked up through a hash table that
;;; is built on the first lookup, so the table must not change after it.

(defstruct factor variables table (domains nil) (index nil))

(defun variable-domain (variable domains)
  "The values of VARIABLE in the alist DOMAINS, T and NIL if it is not there."
  (let ((entry (assoc variable domains)))
    (if entry (cdr entry) '(t nil))))

(defun all-assignments (variables &optional domains)
  "All the lists of values for VARIABLES, each Boolean unless the alist
  DOMAINS gives its values."
  (if (null variables)
      (list nil)
    (let ((rest (all-assignments (rest variables) domains)))
      (mapcan #'(lambda (value)
                  (mapcar #'(lambda (values) (cons value values)) rest))
              (variable-domain (first variables) domains)))))

(defun factor-value (factor event)
  "The entry of FACTOR for the values that EVENT gives to its variables."
  (let ((index (factor-index factor)))
    (unless index
      (setf index (make-hash-table :test #'equal))
      ;; in reverse, so that the first of two equal keys wins, as with ASSOC
      (dolist (entry (reverse (factor-table factor)))
        (setf (gethash (car entry) index) (cdr entry)))
      (setf (factor-index factor) index))
    (values (gethash (mapcar #'(lambda (v) (event-value v event))
                             (factor-variables factor))
                     index))))

(defun make-factor-from-table (variables fn &optional domains)
  "The factor on VARIABLES whose entry for an event is (FN event); the
  alist DOMAINS gives the values of the variables that are not Boolean."
  (let ((domains (remove-if-not #'(lambda (entry) (member (car entry) variables))
                                domains)))
    (make-factor
     :variables variables
     :domains domains
     :table (mapcar #'(lambda (values)
                        (cons values (funcall fn (mapcar #'cons variables values))))
                    (all-assignments variables domains)))))

(defun bn-domains (variables bn)
  "The alist ((variable . values) ...) of the VARIABLES of BN that are not
  Boolean."
  (loop for v in variables
        for values = (bn-node-values (bn-variable-node v bn))
        unless (equal values '(t nil))
          collect (cons v values)))

(defun make-bn-factor (node e &optional bn)
  "The factor for the CPT of NODE, restricted by the evidence E: its
  variables are those of the node and its parents that E leaves free.  The
  values of the parents are taken from the network BN, Boolean without it."
  (let ((variables (remove-if #'(lambda (v) (event-assigns? v e))
                              (cons (bn-node-variable node)
                                    (bn-node-parents node)))))
    (make-factor-from-table
     variables
     #'(lambda (event)
         (let ((full (append event e)))
           (bn-probability node (event-value (bn-node-variable node) full)
                           full)))
     (if bn
         (bn-domains variables bn)
       (unless (equal (bn-node-values node) '(t nil))
         (list (cons (bn-node-variable node) (bn-node-values node))))))))

(defun pointwise-product (factors)
  "The product of a list of factors."
  (reduce #'(lambda (f g)
              (make-factor-from-table
               (union (factor-variables f) (factor-variables g))
               #'(lambda (event)
                   (* (factor-value f event) (factor-value g event)))
               (append (factor-domains f) (factor-domains g))))
          factors))

(defun sum-out-factor (variable factor)
  "Sum VARIABLE out of FACTOR."
  (make-factor-from-table
   (remove variable (factor-variables factor))
   #'(lambda (event)
       (loop for value in (variable-domain variable (factor-domains factor))
             sum (factor-value factor (extend-event event variable value))))
   (factor-domains factor)))

(defun sum-out (variable factors)
  "Multiply the factors that mention VARIABLE and sum it out of the product."
  (let ((with (remove-if-not #'(lambda (f) (member variable (factor-variables f)))
                             factors))
        (without (remove-if #'(lambda (f) (member variable (factor-variables f)))
                            factors)))
    (if with
        (cons (sum-out-factor variable (pointwise-product with)) without)
      without)))

(defun elimination-ask (query e bn &key order)
  "The distribution of the QUERY variable given the evidence E, by variable elimination.
  The variables are taken in reverse topological order, or, if ORDER is a
  list of the hidden variables (those neither queried nor observed), in
  that order, after the factors of all the variables are made (the product,
  then the sum, of Section 13.3.2).  The second value lists the elimination
  steps (variable . scope), where scope is the list of the variables, in
  topological order, of the factor that summing out the variable creates.
  The variables may have more than two values, as in enumeration."
  (when (event-assigns? query e)
    (return-from elimination-ask (values (observed-distribution query e bn) nil)))
  (let ((factors nil) (steps nil))
    (flet ((eliminate (V)
             (setf factors (sum-out V factors))
             (push (cons V (remove-if-not
                            #'(lambda (w) (member w (factor-variables (first factors))))
                            (bn-variables bn)))
                   steps)))
      (if order
          (let ((hidden (remove-if #'(lambda (V) (or (eq V query) (event-assigns? V e)))
                                   (bn-variables bn))))
            (unless (and (= (length order) (length hidden))
                         (null (set-exclusive-or order hidden)))
              (error "The order must list each hidden variable once: ~A" hidden))
            (setf factors (mapcar #'(lambda (node) (make-bn-factor node e bn))
                                  (bayes-net-nodes bn)))
            (mapc #'eliminate order))
        (dolist (node (reverse (bayes-net-nodes bn)))
          (let ((V (bn-node-variable node)))
            (push (make-bn-factor node e bn) factors)
            (unless (or (eq V query) (event-assigns? V e))
              (eliminate V))))))
    (let ((product (pointwise-product factors)))
      (values (normalize-distribution
               (mapcar #'(lambda (value)
                           (cons value (factor-value product (list (cons query value)))))
                       (bn-node-values (bn-variable-node query bn))))
              (reverse steps)))))

;;;; Approximate Inference by Sampling

(defun prior-sample (bn)
  "Sample an event from the prior distribution of BN [Figure 13.16]."
  (let ((event nil))
    (dolist (node (bayes-net-nodes bn) (reverse event))
      (push (cons (bn-node-variable node)
                  (sample-boolean (bn-probability node t event)))
            event))))

(defun consistent-event? (sample e)
  "Does SAMPLE agree with every value of the evidence E?"
  (every #'(lambda (pair) (eq (event-value (car pair) sample) (cdr pair))) e))

(defun rejection-sampling (query e bn N)
  "Estimate P(QUERY | E) from N samples of the prior, rejecting those that
  disagree with E [Figure 13.17]."
  (let ((count-t 0) (count-nil 0))
    (dotimes (j N)
      (let ((sample (prior-sample bn)))
        (when (consistent-event? sample e)
          (if (event-value query sample) (incf count-t) (incf count-nil)))))
    (boolean-distribution count-t count-nil)))

(defun weighted-sample (bn e)
  "Sample the nonevidence variables of BN, with the evidence E fixed;
  return the event and its weight, the likelihood of E."
  (let ((w 1) (event nil))
    (dolist (node (bayes-net-nodes bn))
      (let ((Xi (bn-node-variable node)))
        (if (event-assigns? Xi e)
            (progn
              (setf w (* w (bn-probability node (event-value Xi e) event)))
              (push (cons Xi (event-value Xi e)) event))
          (push (cons Xi (sample-boolean (bn-probability node t event)))
                event))))
    (values (reverse event) w)))

(defun likelihood-weighting (query e bn N)
  "Estimate P(QUERY | E) from N samples weighted by the likelihood of the
  evidence [Figure 13.18]."
  (let ((weight-t 0) (weight-nil 0))
    (dotimes (j N)
      (multiple-value-bind (sample w) (weighted-sample bn e)
        (if (event-value query sample) (incf weight-t w) (incf weight-nil w))))
    (boolean-distribution weight-t weight-nil)))

(defun markov-blanket-probability (node event bn)
  "P(variable = T | Markov blanket), from the values in EVENT."
  (let ((variable (bn-node-variable node))
        (children (bn-children (bn-node-variable node) bn)))
    (flet ((score (value)
             (let ((full (extend-event event variable value)))
               (* (bn-probability node value full)
                  (reduce #'* (mapcar #'(lambda (child)
                                          (bn-probability
                                           child
                                           (event-value (bn-node-variable child) full)
                                           full))
                                      children))))))
      (let ((p-t (score t)) (p-nil (score nil)))
        (/ p-t (+ p-t p-nil))))))

(defun gibbs-ask (query e bn N)
  "Estimate P(QUERY | E) by Gibbs sampling [Figure 13.20].  Each step
  samples one nonevidence variable from its distribution given its Markov
  blanket, cycling through the variables, and counts the value of QUERY."
  (let* ((nonevidence (remove-if #'(lambda (node)
                                     (event-assigns? (bn-node-variable node) e))
                                 (bayes-net-nodes bn)))
         (state (append e (mapcar #'(lambda (node)
                                      (cons (bn-node-variable node)
                                            (sample-boolean 0.5)))
                                  nonevidence)))
         (count-t 0) (count-nil 0))
    (dotimes (k N)
      (let ((node (nth (mod k (length nonevidence)) nonevidence)))
        (setf state (extend-event state (bn-node-variable node)
                                  (sample-boolean
                                   (markov-blanket-probability node state bn))))
        (if (event-value query state) (incf count-t) (incf count-nil))))
    (boolean-distribution count-t count-nil)))
