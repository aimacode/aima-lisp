;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/algorithms/cnf.lisp

;;;; Conversion of a Context-Free Grammar to Chomsky Normal Form [Ex. 23.10]

;;; CNF-CONVERT works on rules (lhs rhs p), with RHS a list of symbols, and
;;; lexical rules (category word p), and follows the five steps of the
;;; exercise: (a) a new start symbol S' takes the place of S everywhere and
;;; S -> S' is added; (b) rules with an empty right-hand side are not
;;; supported (the grammars of the book have none); (c) a word inside a
;;; longer right-hand side is replaced by a new symbol W_word, with
;;; W_word -> word; (d) each unit rule X -> Y is replaced by X -> rhs for
;;; every rule Y -> rhs, multiplying the probabilities (a cycle of unit
;;; rules only adds derivations that already exist in a plain grammar, and
;;; is an error in a probabilistic one); (e) each X -> Y Z ... is split
;;; into X -> Y Z' and Z' -> Z ..., where the new symbol is named after the
;;; symbols it stands for.  Symbols that the start symbol can no longer
;;; reach are dropped.  CNF-GRAMMAR converts a grammar for CHART-PARSE
;;; (without augmentations), PCFG->CNF a PCFG for CYK-PARSE.

(defun cnf-fresh-symbol (name names)
  "A symbol named NAME, with primes added until it is not a key of the hash
  table NAMES, to which it is then added."
  (let ((symbol (intern (string-upcase name))))
    (loop while (gethash symbol names)
          do (setf symbol (intern (format nil "~A'" symbol))))
    (setf (gethash symbol names) t)
    symbol))

(defun cnf-accumulate (alist key amount)
  "Add AMOUNT to the value of KEY in ALIST (adding the key at the front if
  it is new), and return the alist."
  (let ((entry (assoc key alist :test #'equal)))
    (if entry
        (progn (incf (cdr entry) amount) alist)
        (cons (cons key amount) alist))))

(defun cnf-convert (rules lexicon &key (start 'S) probabilistic)
  "Return, as two values, the grammar rules (X Y Z p) and the lexical rules
  (X word p) of a grammar in Chomsky Normal Form that generates the same
  sentences (with the same probabilities, if PROBABILISTIC) as the rules
  (lhs rhs p) and the lexical rules (category word p)."
  (let ((names (make-hash-table :test #'eql)))
    (dolist (r rules) (setf (gethash (first r) names) t))
    (dolist (l lexicon) (setf (gethash (first l) names) t))
    ;; (a) a new start symbol, which then occurs only in S -> S'
    (let ((new-start (cnf-fresh-symbol (format nil "~A'" start) names)))
      (flet ((rename (s) (if (eql s start) new-start s)))
        (setf rules (cons (list start (list new-start) 1)
                          (mapcar #'(lambda (r)
                                      (list (rename (first r))
                                            (mapcar #'rename (second r))
                                            (third r)))
                                  rules))
              lexicon (mapcar #'(lambda (l)
                                  (list (rename (first l)) (second l)
                                        (third l)))
                              lexicon))))
    ;; (b) no empty right-hand sides
    (when (some #'(lambda (r) (null (second r))) rules)
      (error "Rules with an empty right-hand side are not supported."))
    ;; (c) words only in lexical rules
    (let ((categories (make-hash-table :test #'eql))
          (word-symbols (make-hash-table :test #'eql))
          (step-c nil))
      (dolist (r rules) (setf (gethash (first r) categories) t))
      (dolist (l lexicon) (setf (gethash (first l) categories) t))
      (dolist (r rules)
        (destructuring-bind (lhs rhs p) r
          (if (and (null (rest rhs)) (not (gethash (first rhs) categories)))
              (setf lexicon (append lexicon (list (list lhs (first rhs) p))))
              (progn
                (dolist (s rhs)
                  (unless (or (gethash s categories) (gethash s word-symbols))
                    (let ((w (cnf-fresh-symbol (format nil "W_~A" s) names)))
                      (setf (gethash s word-symbols) w)
                      (setf lexicon (append lexicon (list (list w s 1)))))))
                (push (list lhs
                            (mapcar #'(lambda (s) (gethash s word-symbols s))
                                    rhs)
                            p)
                      step-c)))))
      (setf rules (nreverse step-c)))
    ;; (d) no unit rules: X takes the rules and the words of every Y it reaches
    (let ((units (make-hash-table :test #'eql))
          (merged nil)
          (words nil))
      (dolist (r (reverse rules))
        (when (null (rest (second r)))
          (push (cons (first (second r)) (third r))
                (gethash (first r) units))))
      (labels ((reach (x p chain)
                 (let ((out nil))
                   (dolist (yq (gethash x units) (nreverse out))
                     (let ((y (car yq)) (pq (* p (cdr yq))))
                       (cond ((member y chain)
                              (when probabilistic
                                (error "A cycle of unit rules through ~A." y)))
                             (t (push (cons y pq) out)
                                (dolist (z (reach y pq (cons y chain)))
                                  (push z out)))))))))
        (dolist (x (remove-duplicates (append (mapcar #'first rules)
                                              (mapcar #'first lexicon))
                                      :from-end t))
          (dolist (yq (cons (cons x 1) (reach x 1 (list x))))
            (let ((y (car yq)) (q (cdr yq)))
              (dolist (r rules)
                (when (and (eql (first r) y) (rest (second r)))
                  (setf merged (cnf-accumulate merged (cons x (second r))
                                               (* q (third r))))))
              (dolist (l lexicon)
                (when (eql (first l) y)
                  (setf words (cnf-accumulate words (list x (second l))
                                              (* q (third l))))))))))
      ;; (e) binary right-hand sides, sharing the new symbol of a common tail
      (let ((tails nil) (binary nil))
        (labels ((tail-symbol (tail)
                   (or (cdr (assoc tail tails :test #'equal))
                       (let ((s (cnf-fresh-symbol
                                 (format nil "~{~A~^_~}" tail) names)))
                         (push (cons tail s) tails)
                         (setf binary
                               (cnf-accumulate
                                binary
                                (list s (first tail)
                                      (if (null (cddr tail))
                                          (second tail)
                                          (tail-symbol (rest tail))))
                                1))
                         s))))
          (dolist (entry (reverse merged))
            (destructuring-bind ((lhs . rhs) . p) entry
              (setf binary
                    (cnf-accumulate binary
                                    (if (null (cddr rhs))
                                        (cons lhs rhs)
                                        (list lhs (first rhs)
                                              (tail-symbol (rest rhs))))
                                    p)))))
        ;; keep only what the start symbol reaches
        (let ((reachable (list start)) (frontier (list start)))
          (loop while frontier do
            (let ((x (pop frontier)))
              (dolist (entry binary)
                (when (eql (first (car entry)) x)
                  (dolist (s (rest (car entry)))
                    (unless (member s reachable)
                      (push s reachable)
                      (push s frontier)))))))
          (values
           (loop for ((x y z) . p) in (reverse binary)
                 when (member x reachable) collect (list x y z p))
           (loop for ((x w) . p) in (reverse words)
                 when (member x reachable) collect (list x w p))))))))

(defun cnf-grammar (grammar)
  "A grammar for CHART-PARSE in Chomsky Normal Form that generates the same
  sentences as GRAMMAR, a grammar for CHART-PARSE without augmentations.
  The global *GRAMMAR* is left as it is."
  (multiple-value-bind (rules lexicon)
      (cnf-convert (mapcar #'(lambda (r) (list (rule-lhs r) (rule-rhs r) 1))
                           (grammar-rules grammar))
                   (loop for l in (grammar-lexicon grammar)
                         nconc (loop for w in (rule-rhs l)
                                     collect (list (rule-lhs l) w 1)))
                   :start (grammar-start-symbol grammar))
    (let ((categories nil))
      (dolist (l lexicon)
        (pushnew (first l) categories))
      (let ((*grammar* *grammar*))
        (grammar
         :rules (mapcar #'(lambda (r)
                            (list (first r) '-> (second r) (third r)))
                        rules)
         :lexicon (mapcar #'(lambda (cat)
                              (list* cat '->
                                     (loop for l in lexicon
                                           when (eql (first l) cat)
                                           collect (second l))))
                          (reverse categories))
         :start-symbol (grammar-start-symbol grammar)
         :unknown-word-cats nil)))))

(defun pcfg->cnf (pcfg)
  "A PCFG in Chomsky Normal Form, for CYK-PARSE, that gives every sentence
  the same probability as PCFG, whose rules (X Y ... p) may have any
  number of symbols on the right-hand side."
  (multiple-value-bind (rules lexicon)
      (cnf-convert (mapcar #'(lambda (r)
                               (list (first r) (butlast (rest r))
                                     (car (last r))))
                           (pcfg-rules pcfg))
                   (pcfg-lexicon pcfg)
                   :start (pcfg-start-symbol pcfg) :probabilistic t)
    (make-pcfg :rules rules :lexicon lexicon
               :start-symbol (pcfg-start-symbol pcfg))))
