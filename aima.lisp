;;;  -*- Mode: Lisp; Syntax: Common-Lisp -*- File: aima.lisp

;;;; Vendor-Specific Customizations

#+Lucid (setq *warn-if-no-in-package* nil)

;;;; A minimal facility for defining systems of files

(defparameter *aima-root*
  (make-pathname :name nil :type nil :version nil
                 :defaults (or *load-truename* *default-pathname-defaults*))
  "The root directory where the code is stored: by default, the directory of this file.")

(defparameter *aima-binary-type*
  (first (list   ; <<<<<<<<<<<<<<<<<<<< Edit this <<<<<<<<<
	   #+Lispworks system::*binary-file-type*
	   #+Lucid (first lucid::*load-binary-pathname-types*)
	   #+Allegro excl:*fasl-default-type*
	   #+(or AKCL KCL) "o"
	   #+CMU "sparcf"
	   #+CLISP "fas"))
  "If calling aima-load loads your source files and not your compiled
  binary files, insert the file type for your binaries before the <<<<
  and load systems with (aima-load-binary NAME).")

(defconstant *aima-version*
  "0.99 AIMA Code, Appomattox Version, 09-Apr-2002")

(defparameter *aima-system-names* nil
  "A list of names of the systems that have been defined.")

(defstruct aima-system
  name (requires nil) (doc "") (parts nil) (examples nil) (loaded? nil))

;;;; The Top-Level Functions:

(defmacro def-aima-system (name requires doc &body parts)
  "Define a system as a list of parts.  A part can be a string, which denotes
  a file name; or a symbol, which denotes a (sub)system name; or a list of the
  form (subdirectory / part...), which means the parts are in a subdirectory.
  The REQUIRES argument is a list of systems that must be loaded before this 
  one.  Note that a documentation string is mandatory."
  `(add-aima-system :name ',name
		    :requires ',requires :doc ',doc :parts ',parts))

(defun aima-load (&optional (name 'all))
  "Load file(s), trying the system-dependent method first."
  (operate-on-aima-system name 'load-something))

(defun aima-load-binary (&optional (name 'all))
  "Load file(s), prefering binaries to source."
  (operate-on-aima-system name 'load-binary))			  

(defun aima-compile (&optional (name 'everything))
  "Compile (and load) the file or files that make up an AIMA system."
  (operate-on-aima-system name 'compile-load))

(defun aima-load-if-unloaded (name)
  (let ((system (get-aima-system name)))
    (unless (and system (aima-system-loaded? system))
      (aima-load system))
    system))

;;;; Support Functions

(defun add-aima-system (&key name requires doc parts examples)
  (pushnew name *aima-system-names*)
  (setf (get 'aima-system name)
	(make-aima-system :name name :examples examples
			  :requires requires :doc doc :parts parts)))

(defun get-aima-system (name)
  "Return the system with this name.  (If argument is a system, return it.)"
  (cond ((aima-system-p name) name)
	((symbolp name) (get 'aima-system name))
	(t nil)))

(defun operate-on-aima-system (part operation &key (path nil) (load t)
				    (directory-operation #'identity))
  "Perform the operation on the part (or system) and its subparts (if any).
  Reasonable operations are load, load-binary, compile-load, and echo.
  If LOAD is true, then load any required systems that are unloaded."
  (let (system)
    (cond
     ((stringp part) (funcall operation (aima-file part :path path)))
     ((and (consp part) (eq (second part) '/))
      (let* ((subdirectory (mklist (first part)))
	     (new-path (append path subdirectory)))
	(funcall directory-operation new-path)
	(dolist (subpart (nthcdr 2 part))
	  (operate-on-aima-system subpart operation :load load 
				  :path new-path
				  :directory-operation directory-operation))))
     ((consp part)
      (dolist (subpart part)
	(operate-on-aima-system subpart operation :load load :path path
				:directory-operation directory-operation)))
     ((setf system (get-aima-system part))
      ;; Load the required systems, then operate on the parts
      (when load (mapc #'aima-load-if-unloaded (aima-system-requires system)))
      (operate-on-aima-system (aima-system-parts system) operation
			      :load load :path path
			      :directory-operation directory-operation)
      (setf (aima-system-loaded? system) t))
     (t (warn "Unrecognized part: ~S in path ~A" part path)))))

(defun aima-file (name &key (type nil) (path nil))
  "Given a file name and maybe a file type and a relative path from the 
  AIMA directory, return the right complete pathname."
  (make-pathname :name name :type type :defaults *aima-root*
		 :directory (append (pathname-directory *aima-root*)
				    (mklist path))))

#-MCL ;; Macintosh Common Lisp already defines this function
(defun compile-load (file)
  "Compile file and then load it."
  ;; This could be made more sophisticated, to compile only when out of date.
  (compile-file (file-with-type file "lisp"))
  (load-binary file))

(defun load-binary (file)
  "Load file, trying the binary first, but loading the source if necessary."
  (load-something file '(binary nil "lisp")))

(defun load-something (file &optional (types '(nil binary "lisp")))
  "Try each of the types in turn until we get a file that loads.
  Complain if we can't find anything.  By default, try the system-dependent
  method first, then the binary, and finally the source (lisp) file."
  (dolist (type types (warn "Can't find file: ~A" file))
    (when (load (file-with-type file type) :if-does-not-exist nil)
      (return t))))

(defun file-with-type (file type)
  "Return a pathname with the given type."
  (if (null type)
      file
    (merge-pathnames
     (make-pathname :type (if (eq type 'binary) *aima-binary-type* type))
     file)))

(defun mklist (x)
  "If x is a list, return it; otherwise return a singleton list, (x)."
  (if (listp x) x (list x)))

;;; ----------------------------------------------------------------------
;;;; Definitions of Systems
;;; ----------------------------------------------------------------------

(def-aima-system utilities ()
  "Basic functions that are loaded every time, and used by many other systems."
  ("utilities" / "utilities" "binary-tree" "queue" "cltl2"
    "generators" "aima-data" "test-utilities"))

(def-aima-system agents (utilities)
  "Code from Part I: Agents and Environments"
  ("agents" / "test-agents"
   ("environments" / "basic-env" "grid-env" "vacuum" "wumpus"
    "two-square-vacuum")
   ("agents" / "agent" "vacuum" "wumpus"
    "reflex-agents")
   ("algorithms" / "grid")))

(def-aima-system search (agents)
  "Code from Part II: Problem Solving and Search"
  ("search" / "test-search" 
   ("algorithms" / "problems" "simple" "repeated" 
    "csp" "ida" "iterative" "sma" "minimax"
    "csp-4e" "csp-arc" "csp-nary"
    "rbfs" "bidirectional" "sma-star" "local-beam" "genetic" "and-or"
    "mcts" "id-alpha-beta" "expectiminimax")
   ("environments" / "games" "prob-solve")
   ("domains" / "cannibals" "ttt" "cognac" "nqueens" "path-planning" 
    "puzzle8" "route-finding" "tsp" "vacuum"
    "map-coloring" "crossword" "kakuro" "cryptarithmetic"
    "erratic-vacuum" "pour" "grid-problem" "peak-finding" "sudoku" "zebra"
    "polygon-world" "sliding-manipulators")
   ("agents" / "ps-agents" "ttt-agent" "td-self-play"
    "online-agents" "mcts-agent")))

(def-aima-system logic (agents search)
  "Code from Part III: Logic, Inference, and Knowledge Representation"
   ("logic" / "test-logic"
    ("algorithms" / "tell-ask" "unify" "normal" "prop" "horn" "fol" "infix"
     "pl-inference" "dpll" "walksat" "cdcl" "satplan" "unify-mm" "fol-fc"
     "fol-resolution" "diff")
    ("environments" / "shopping")
    ("domains" / "map-coloring-sat")
    ("agents" / "hybrid-wumpus-agent" "kb-agent" "one-cnf-wumpus-agent"
     "probabilistic-wumpus-agent")))

(def-aima-system planning (search logic)
  "Code from Part IV: Planning and Acting"
   ("planning" / "test-planning"
    ("algorithms" / "pddl" "state-space" "graphplan" "encodings"
     "hierarchical" "scheduling" "partial-order")
    ("domains" / "air-cargo" "spare-tire" "blocks-world" "have-cake"
     "go-to-sfo" "job-shop")))

(def-aima-system uncertainty (agents)
  "Code from Part V: Uncertain Knowledge and Reasoning"
  ("uncertainty" / "test-uncertainty"
   ("agents" / "mdp-agent")
   ("domains" / "mdp" "4x3-mdp")
   ("environments" / "mdp")
   ("algorithms" / "dp" "stats")
   ("algorithms" / "random-variables" "matrices" "bayes-nets" "hmm" "oupm"
    "pomdp" "probability" "read-bif" "hybrid-bayes-nets" "dbn"
    "decision-networks")
   ("agents" / "decision-agents")
   ("domains" / "bayes-nets" "umbrella" "vacuum-maze")))

(def-aima-system learning (uncertainty)
  "Code from Part VI: Learning"
   ("learning" / "test-learning"
    ("algorithms" / "inductive-learning" "learning-curves" "dtl" "dll"
     "nn" "perceptron" "multilayer" "q-iteration")
    ("domains" / "restaurant-multivalued" "restaurant-real"
     "restaurant-boolean" "majority-boolean" "ex-19-4-boolean"
     "and-boolean" "xor-boolean" "4x3-passive-mdp")
    ("agents" / "passive-lms-learner" "passive-adp-learner"
     "passive-td-learner" "active-adp-learner" "active-qi-learner"
     "exploring-adp-learner" "exploring-tdq-learner")
    ("algorithms" / "nonparametric" "naive-bayes" "linear-regression"
     "ensembles" "clustering" "model-selection" "knowledge-learning" "foil"
     "svm" "em" "deep-learning")
    ("domains" / "iris" "knowledge-examples")
    ("agents" / "exploring-sarsa-learner")))

(def-aima-system language (logic)
  "Code from Part VII, Chapters 22-23: Natural Language and Communication"
   ("language" / "test-language"
    ("algorithms" / "chart-parse")
    ("domains" / "grammars" )
    ("algorithms" / "cyk-parse" "cnf" "ngrams" "information-retrieval"
     "decoders" "parsing-search")
    ("domains" / "prob-grammars" "corpus")))

(def-aima-system multiagent ()
  "Code from Part V, Chapter 18: Multiagent Decision Making"
  ("multiagent" / "test-multiagent"
   ("algorithms" / "joint-plans" "game-theory")
   ("domains" / "doubles-tennis")))

(def-aima-system robotics (uncertainty)
  "Code from Part VII, Chapter 26: Robotics"
  ("robotics" / "test-robotics"
   ("algorithms" / "mcl")))

(def-aima-system perception (uncertainty)
  "Code from Part VII, Chapter 25: Computer Vision"
  ("perception" / "test-perception"
   ("algorithms" / "vision")))

(def-aima-system exercises-ch02 (agents)
  "Tests of the exercises of chapter 2"
  ("agents" / "test-exercises-ch02"))

(def-aima-system exercises-ch03 (search)
  "Tests of the exercises of chapter 3"
  ("search" / "test-exercises-ch03"))

(def-aima-system exercises-ch04 (search)
  "Tests of the exercises of chapter 4"
  ("search" / "test-exercises-ch04"))

(def-aima-system exercises-ch05 (search)
  "Tests of the exercises of chapter 5"
  ("search" / "test-exercises-ch05"))

(def-aima-system exercises-ch06 (search)
  "Tests of the exercises of chapter 6"
  ("search" / "test-exercises-ch06"))

(def-aima-system exercises-ch07 (logic)
  "Tests of the exercises of chapter 7"
  ("logic" / "test-exercises-ch07"))

(def-aima-system exercises-ch08 (logic)
  "Tests of the exercises of chapter 8"
  ("logic" / "test-exercises-ch08"))

(def-aima-system exercises-ch09 (logic)
  "Tests of the exercises of chapter 9"
  ("logic" / "test-exercises-ch09"))

(def-aima-system exercises-ch10 (planning)
  "Tests of the exercises of chapter 10"
  ("planning" / "test-exercises-ch10"))

(def-aima-system exercises-ch11 (planning)
  "Tests of the exercises of chapter 11"
  ("planning" / "test-exercises-ch11"))

(def-aima-system exercises-ch12 (logic)
  "Tests of the exercises of chapter 12"
  ("logic" / "test-exercises-ch12"))

(def-aima-system exercises-ch13 (uncertainty learning logic)
  "Tests of the exercises of chapter 13"
  ("uncertainty" / "test-exercises-ch13"))

(def-aima-system exercises-ch14 (uncertainty logic)
  "Tests of the exercises of chapter 14"
  ("uncertainty" / "test-exercises-ch14"))

(def-aima-system exercises-ch15 (uncertainty)
  "Tests of the exercises of chapter 15"
  ("uncertainty" / "test-exercises-ch15"))

(def-aima-system exercises-ch16 (uncertainty)
  "Tests of the exercises of chapter 16"
  ("uncertainty" / "test-exercises-ch16"))

(def-aima-system exercises-ch17 (uncertainty multiagent)
  "Tests of the exercises of chapter 17"
  ("uncertainty" / "test-exercises-ch17"))

(def-aima-system exercises-ch18 (learning)
  "Tests of the exercises of chapter 18"
  ("learning" / "test-exercises-ch18"))

(def-aima-system exercises-ch19 (learning logic)
  "Tests of the exercises of chapter 19"
  ("learning" / "test-exercises-ch19"))

(def-aima-system exercises-ch20 (learning)
  "Tests of the exercises of chapter 20"
  ("learning" / "test-exercises-ch20"))

(def-aima-system exercises-ch21 (learning search)
  "Tests of the exercises of chapter 21"
  ("learning" / "test-exercises-ch21"))

(def-aima-system exercises-ch22 (language learning)
  "Tests of the exercises of chapter 22"
  ("language" / "test-exercises-ch22"))

(def-aima-system exercises-ch23 (language uncertainty)
  "Tests of the exercises of chapter 23"
  ("language" / "test-exercises-ch23"))

(def-aima-system exercises-ch24 (perception)
  "Tests of the exercises of chapter 24"
  ("perception" / "test-exercises-ch24"))

(def-aima-system exercises-ch25 (robotics search)
  "Tests of the exercises of chapter 25"
  ("robotics" / "test-exercises-ch25"))

(def-aima-system exercises-ch4e5 (search)
  "Tests of the exercises new in the 4th edition, chapter 5"
  ("search" / "test-exercises-ch4e5"))

(def-aima-system exercises-ch4e6 (search)
  "Tests of the exercises new in the 4th edition, chapter 6"
  ("search" / "test-exercises-ch4e6"))

(def-aima-system exercises-ch4e7 (logic)
  "Tests of the exercises new in the 4th edition, chapter 7"
  ("logic" / "test-exercises-ch4e7"))

(def-aima-system exercises-ch4e12 (uncertainty)
  "Tests of the exercises new in the 4th edition, chapter 12"
  ("uncertainty" / "test-exercises-ch4e12"))

(def-aima-system exercises-ch4e13 (uncertainty search logic)
  "Tests of the exercises new in the 4th edition, chapter 13"
  ("uncertainty" / "test-exercises-ch4e13"))

(def-aima-system exercises-ch4e14 (uncertainty)
  "Tests of the exercises new in the 4th edition, chapter 14"
  ("uncertainty" / "test-exercises-ch4e14"))

(def-aima-system exercises-ch4e16 (uncertainty)
  "Tests of the exercises new in the 4th edition, chapter 16"
  ("uncertainty" / "test-exercises-ch4e16"))

(def-aima-system exercises-ch4e17 (uncertainty)
  "Tests of the exercises new in the 4th edition, chapter 17"
  ("uncertainty" / "test-exercises-ch4e17"))

(def-aima-system exercises-ch4e18 (uncertainty multiagent)
  "Tests of the exercises new in the 4th edition, chapter 18"
  ("uncertainty" / "test-exercises-ch4e18"))

(def-aima-system exercises-ch4e20 (learning)
  "Tests of the exercises new in the 4th edition, chapter 20"
  ("learning" / "test-exercises-ch4e20"))

(def-aima-system exercises-ch4e23 (language learning)
  "Tests of the exercises new in the 4th edition, chapter 23"
  ("language" / "test-exercises-ch4e23"))

(def-aima-system exercises ()
  "Tests of the exercises of the book, one system per chapter"
  exercises-ch02 exercises-ch03 exercises-ch04 exercises-ch05
  exercises-ch06 exercises-ch07 exercises-ch08 exercises-ch09
  exercises-ch10 exercises-ch11 exercises-ch12 exercises-ch13 exercises-ch14
  exercises-ch15 exercises-ch16 exercises-ch17 exercises-ch18
  exercises-ch19 exercises-ch20 exercises-ch21 exercises-ch22
  exercises-ch23 exercises-ch24 exercises-ch25
  exercises-ch4e5 exercises-ch4e6 exercises-ch4e7 exercises-ch4e12
  exercises-ch4e13 exercises-ch4e14
  exercises-ch4e16 exercises-ch4e17 exercises-ch4e18
  exercises-ch4e20 exercises-ch4e23)

(def-aima-system all ()
  "All systems except the utilities system, which is always already loaded"
  agents search logic planning uncertainty learning language
  multiagent robotics perception exercises)

(def-aima-system everything ()
  "All the code, including the utilities"
  utilities all)

(setf *aima-system-names* (nreverse *aima-system-names*))

;;;; Always load the utilities

(aima-load 'utilities)
