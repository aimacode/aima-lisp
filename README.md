# aima-lisp [![tests](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml/badge.svg)](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml) [![license](https://img.shields.io/github/license/aimacode/aima-lisp)](LICENSE)

Common Lisp code for the book *[Artificial Intelligence: A Modern Approach](https://aima.cs.berkeley.edu)*.

## Installation

Clone the repository where ASDF looks for systems (e.g., `~/common-lisp/`), or register `aima.asd` by hand, then load the system `aima` and run its tests; with SBCL:

```sh
git clone https://github.com/aimacode/aima-lisp.git
cd aima-lisp
sbcl --non-interactive \
  --eval '(require "asdf")' \
  --eval '(asdf:load-asd (truename "aima.asd"))' \
  --eval '(asdf:test-system "aima")'
```

`(asdf:load-system "aima")` loads every subsystem into `CL-USER`. Without ASDF, `(load "aima.lisp")` followed by `(aima-load 'all)` does the same, `(aima-load 'search)` loads a single subsystem, and `(test 'all)` runs the test examples. The [user guide](doc/user.html) and the [overview](doc/overview.html) document the code.

## Index of algorithms

This was the original code base of the book (1995), written for its earlier editions (the last version is from 2002); the algorithms of the 4th edition have since been added next to the original code. The table lists what it implements; the Figure column gives the figure of the 4th edition when the algorithm has one, and `—` otherwise. The tests are the examples of each subsystem.

| Figure | Name (in 4th edition) | Code | Tests |
|:-------|:----------------------|:-----|:------|
| — | Environment simulator | [`run-environment`](agents/environments/basic-env.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Grid environment | [`grid-environment`](agents/environments/grid-env.lisp) | [`test-agents`](agents/test-agents.lisp) |
| 2.7 | TABLE-DRIVEN-AGENT | [`make-table-driven-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents`](agents/test-agents.lisp) |
| 2.8 | REFLEX-VACUUM-AGENT | [`reactive-vacuum-agent`](agents/agents/vacuum.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Vacuum world | [`vacuum-world`](agents/environments/vacuum.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Two-square vacuum world | [`two-square-vacuum-world`](agents/environments/two-square-vacuum.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Wumpus world | [`wumpus-world`](agents/environments/wumpus.lisp) | [`test-agents`](agents/test-agents.lisp) |
| 2.10 | SIMPLE-REFLEX-AGENT | [`make-simple-reflex-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents`](agents/test-agents.lisp) |
| 2.12 | MODEL-BASED-REFLEX-AGENT | [`make-model-based-reflex-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Problem-solving agent | [`problem-solving-agent`](search/agents/ps-agents.lisp) | [`test-search`](search/test-search.lisp) |
| 3.7 | BEST-FIRST-SEARCH | [`best-first-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| 3.9 | BREADTH-FIRST-SEARCH | [`breadth-first-search`](search/algorithms/simple.lisp), [`no-duplicates-breadth-first-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| 3.9 | UNIFORM-COST-SEARCH | [`uniform-cost-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| — | Depth-first search | [`depth-first-search`](search/algorithms/simple.lisp), [`no-cycles-depth-first-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| 3.12 | DEPTH-LIMITED-SEARCH | [`depth-limited-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| 3.12 | ITERATIVE-DEEPENING-SEARCH | [`iterative-deepening-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| 3.14 | BIBF-SEARCH | [`bibf-search`](search/algorithms/bidirectional.lisp) | [`test-search`](search/test-search.lisp) |
| — | Bidirectional search | [`bidirectional-search`, `bidirectional-a*-search`](search/algorithms/bidirectional.lisp) | [`test-search`](search/test-search.lisp) |
| — | Greedy best-first search | [`greedy-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| — | A\* search | [`tree-a*-search`](search/algorithms/simple.lisp), [`A*-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| — | Iterative-deepening A\* search | [`tree-ida*-search`](search/algorithms/ida.lisp) | [`test-search`](search/test-search.lisp) |
| 3.22 | RECURSIVE-BEST-FIRST-SEARCH | [`recursive-best-first-search`](search/algorithms/rbfs.lisp) | [`test-search`](search/test-search.lisp) |
| — | SMA\* | [`tree-sma`](search/algorithms/sma.lisp) | [`test-search`](search/test-search.lisp) |
| — | SMA\* (4th edition, with forgotten f-costs) | [`sma*-search`](search/algorithms/sma-star.lisp) | [`test-search`](search/test-search.lisp) |
| 4.2 | HILL-CLIMBING | [`hill-climbing-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| — | Random-restart hill climbing | [`random-restart-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| 4.4 | SIMULATED-ANNEALING | [`simulated-annealing-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| — | Local beam search | [`local-beam-search`](search/algorithms/local-beam.lisp) | [`test-search`](search/test-search.lisp) |
| 4.7 | GENETIC-ALGORITHM | [`genetic-algorithm`](search/algorithms/genetic.lisp) | [`test-search`](search/test-search.lisp) |
| 4.10 | AND-OR-GRAPH-SEARCH | [`and-or-graph-search`](search/algorithms/and-or.lisp) | [`test-search`](search/test-search.lisp) |
| — | Erratic vacuum world | [`erratic-vacuum-problem`](search/domains/erratic-vacuum.lisp) | [`test-search`](search/test-search.lisp) |
| 4.20 | ONLINE-DFS-AGENT | [`make-online-dfs-agent-program`](search/agents/online-agents.lisp) | [`test-search`](search/test-search.lisp) |
| 4.23 | LRTA\*-AGENT | [`make-lrta*-agent-program`](search/agents/online-agents.lisp) | [`test-search`](search/test-search.lisp) |
| 5.3 | MINIMAX-SEARCH | [`minimax-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| — | Minimax with a cutoff test | [`minimax-cutoff-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| 5.7 | ALPHA-BETA-SEARCH | [`alpha-beta-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| — | Iterative-deepening alpha-beta search | [`iterative-deepening-alpha-beta-decision`](search/algorithms/id-alpha-beta.lisp) | [`test-search`](search/test-search.lisp) |
| 5.11 | MONTE-CARLO-TREE-SEARCH | [`monte-carlo-tree-search`](search/algorithms/mcts.lisp) | [`test-search`](search/test-search.lisp) |
| — | Expectiminimax | [`expectiminimax-decision`](search/algorithms/expectiminimax.lisp) | [`test-search`](search/test-search.lisp) |
| 6.3 | AC-3 | [`ac-3`](search/algorithms/csp-arc.lisp) | [`test-search`](search/test-search.lisp) |
| — | AC-3b and AC-4 arc consistency | [`ac-3b`, `ac-4`](search/algorithms/csp-arc.lisp) | [`test-search`](search/test-search.lisp) |
| 6.5 | BACKTRACKING-SEARCH | [`csp-backtracking-search`](search/algorithms/csp.lisp), [`backtracking-search`](search/algorithms/csp-4e.lisp) (with MRV, LCV, forward checking and MAC) | [`test-search`](search/test-search.lisp) |
| — | Forward checking | [`csp-forward-checking-search`](search/algorithms/csp.lisp) | [`test-search`](search/test-search.lisp) |
| 6.9 | MIN-CONFLICTS | [`min-conflicts-value`](search/algorithms/csp.lisp), [`min-conflicts`](search/algorithms/csp-4e.lisp) | [`test-search`](search/test-search.lisp) |
| 6.11 | TREE-CSP-SOLVER | [`tree-csp-solver`](search/algorithms/csp-4e.lisp) | [`test-search`](search/test-search.lisp) |
| — | N-ary CSPs, generalized arc consistency, AC solver and AC search solver | [`make-nary-csp`, `gac`, `ac-solver`, `ac-search-solver`](search/algorithms/csp-nary.lisp) | [`test-search`](search/test-search.lisp) |
| — | CSPs: map coloring, n-queens, crossword, Kakuro, cryptarithmetic | [`make-map-coloring-csp`](search/domains/map-coloring.lisp), [`make-crossword-csp`](search/domains/crossword.lisp), [`make-kakuro-csp`](search/domains/kakuro.lisp), [`make-two-two-four-csp`](search/domains/cryptarithmetic.lisp) | [`test-search`](search/test-search.lisp) |
| — | Games: tic-tac-toe and Cognac | [`ttt-game`](search/domains/ttt.lisp), [`cognac-game`](search/domains/cognac.lisp) | [`test-search`](search/test-search.lisp) |
| — | Problems: route finding in Romania, 8-puzzle, n-queens, missionaries and cannibals, TSP, path planning, vacuum | [`search/domains`](search/domains) | [`test-search`](search/test-search.lisp) |
| 7.1 | KB-AGENT | [`action-value-agent`](logic/agents/kb-agent.lisp) (not loaded by `aima-load`) | — |
| — | TELL, ASK and RETRACT | [`tell`, `ask`](logic/algorithms/tell-ask.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.10 | TT-ENTAILS | [`validity`, `truth-table`](logic/algorithms/prop.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Conversion to CNF and to implicative normal form | [`->cnf`, `->inf`](logic/algorithms/normal.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.13 | PL-RESOLUTION | [`pl-resolution`](logic/algorithms/pl-inference.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.15 | PL-FC-ENTAILS? | [`pl-fc-entails`](logic/algorithms/pl-inference.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.17 | DPLL-SATISFIABLE? | [`dpll-satisfiable`](logic/algorithms/dpll.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Branching heuristics for DPLL | [`moms`, `momsf`, `posit`, `zm`, `dlis`, `dlcs`, `jw`, `jw2`](logic/algorithms/dpll.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | CDCL with two watched literals, 1UIP learning, VSIDS and restarts (Luby, Glucose) | [`cdcl-satisfiable`](logic/algorithms/cdcl.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.18 | WALKSAT | [`walksat`](logic/algorithms/walksat.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.20 | HYBRID-WUMPUS-AGENT | [`hybrid-wumpus-agent`](logic/agents/hybrid-wumpus-agent.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.22 | SATPLAN | [`satplan`](logic/algorithms/satplan.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.1 | UNIFY | [`unify`](logic/algorithms/unify.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Martelli-Montanari unification | [`unify-mm`](logic/algorithms/unify-mm.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.3 | FOL-FC-ASK | [`fol-fc-ask`](logic/algorithms/fol-fc.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.6 | FOL-BC-ASK | [`back-chain-each`](logic/algorithms/horn.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.8 | APPEND | [`prolog-append`](logic/algorithms/fol-fc.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Queries to a first-order KB by resolution | [`ask-each` on a `fol-kb`](logic/algorithms/fol.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | First-order resolution with set of support, unit preference and factoring | [`fol-resolution`](logic/algorithms/fol-resolution.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Demodulation and paramodulation | [`demodulate`, `paramodulate`](logic/algorithms/fol-resolution.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Infix syntax for logic sentences | [`->prefix`](logic/algorithms/infix.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Shopping world | [`shopping-world`](logic/environments/shopping.lisp) | — |
| — | Planning problems with action schemas (PDDL) | [`planning-problem`, `action-schema`](planning/algorithms/pddl.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.1 | AIR-CARGO-TRANSPORT-PROBLEM | [`make-air-cargo-problem`](planning/domains/air-cargo.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.2 | SPARE-TIRE-PROBLEM | [`make-spare-tire-problem`](planning/domains/spare-tire.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.4 | BLOCKS-WORLD | [`make-blocks-world-problem`](planning/domains/blocks-world.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | HAVE-CAKE-AND-EAT-CAKE-TOO-PROBLEM | [`make-have-cake-problem`](planning/domains/have-cake.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | Forward (progression) state-space planning | [`forward-planning`](planning/algorithms/state-space.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | Backward (regression) state-space planning | [`backward-planning`](planning/algorithms/state-space.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | GRAPHPLAN | [`graphplan`](planning/algorithms/graphplan.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | Planning as satisfiability (SATPlan encoding) | [`sat-planning`](planning/algorithms/encodings.lisp) | [`test-planning`](planning/test-planning.lisp) |
| — | Planning as constraint satisfaction (CSPlan) | [`csp-planning`](planning/algorithms/encodings.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.7 | REFINEMENT-HIGH-LEVEL-ACTIONS | [`*go-to-sfo-hierarchy*`](planning/domains/go-to-sfo.lisp), [`refinement`](planning/algorithms/hierarchical.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.8 | HIERARCHICAL-SEARCH | [`hierarchical-search`](planning/algorithms/hierarchical.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.11 | ANGELIC-SEARCH | [`angelic-search`](planning/algorithms/hierarchical.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 11.13 | JOB-SHOP-SCHEDULING-PROBLEM | [`make-car-assembly-problem`](planning/domains/job-shop.lisp), [`critical-path`, `minimum-slack-schedule`](planning/algorithms/scheduling.lisp) | [`test-planning`](planning/test-planning.lisp) |
| 12.1 | DT-AGENT | [`make-dt-agent-program`](uncertainty/agents/decision-agents.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.11 | ENUMERATION-ASK | [`enumeration-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.13 | ELIMINATION-ASK | [`elimination-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| — | Bayesian networks: burglary and sprinkler | [`*burglary-net*`, `*sprinkler-net*`](uncertainty/domains/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.16 | PRIOR-SAMPLE | [`prior-sample`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.17 | REJECTION-SAMPLING | [`rejection-sampling`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.18 | LIKELIHOOD-WEIGHTING | [`likelihood-weighting`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 13.20 | GIBBS-ASK | [`gibbs-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 14.4 | FORWARD-BACKWARD | [`forward-backward`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 14.6 | FIXED-LAG-SMOOTHING | [`make-fixed-lag-smoother`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| — | Viterbi algorithm for HMMs | [`hmm-viterbi`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| — | Kalman filter | [`kalman-filter`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 14.17 | PARTICLE-FILTERING | [`particle-filtering`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 15.5 | OUPM for citation information extraction | [`generate-citation-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 15.6 | NET-VISA | [`generate-seismic-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 15.9 | OUPM for radar tracking | [`generate-radar-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 15.11 | GENERATE-IMAGE | [`generate-image`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 15.15 | GENERATE-MARKOV-LETTERS | [`generate-markov-letters`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 16.9 | INFORMATION-GATHERING-AGENT | [`make-information-gathering-agent`, `value-of-perfect-information`](uncertainty/agents/decision-agents.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| — | Markov decision processes: the 4x3 world and an MDP agent | [`*4x3-mdp*`](uncertainty/domains/4x3-mdp.lisp), [`mdp-agent`](uncertainty/agents/mdp-agent.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 17.6 | VALUE-ITERATION | [`value-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 17.9 | POLICY-ITERATION | [`policy-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 17.16 | POMDP-VALUE-ITERATION | [`pomdp-value-iteration`](uncertainty/algorithms/pomdp.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 18.1 | DOUBLES-TENNIS-PROBLEM | [`make-doubles-tennis-problem`](multiagent/domains/doubles-tennis.lisp), [`find-joint-plan`](multiagent/algorithms/joint-plans.lisp) | [`test-multiagent`](multiagent/test-multiagent.lisp) |
| 19.5 | LEARN-DECISION-TREE | [`decision-tree-learning`](learning/algorithms/dtl.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 19.8 | MODEL-SELECTION, CROSS-VALIDATION | [`model-selection`, `cross-validation`](learning/algorithms/model-selection.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 19.11 | DECISION-LIST-LEARNING | [`decision-list-learning`](learning/algorithms/dll.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | k-nearest neighbors | [`nearest-neighbors-learning`](learning/algorithms/nonparametric.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Linear regression | [`univariate-linear-regression`, `linear-regression-learning`](learning/algorithms/linear-regression.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Random forest | [`random-forest-learning`](learning/algorithms/ensembles.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 19.25 | ADABOOST | [`adaboost`, `stump-learning`](learning/algorithms/ensembles.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Weighted majority | [`weighted-majority`](learning/algorithms/ensembles.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Naive Bayes | [`naive-bayes-learning`](learning/algorithms/naive-bayes.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | k-means and EM for mixtures of Gaussians | [`k-means`, `em-gaussian-mixture`](learning/algorithms/clustering.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | CURRENT-BEST-LEARNING (3rd edition) | [`current-best-learning`](learning/algorithms/knowledge-learning.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | VERSION-SPACE-LEARNING (3rd edition) | [`version-space-learning`](learning/algorithms/knowledge-learning.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | MINIMAL-CONSISTENT-DET (3rd edition) | [`minimal-consistent-det`](learning/algorithms/knowledge-learning.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | FOIL (3rd edition) | [`foil`](learning/algorithms/foil.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Learning curves | [`learning-curve`](learning/algorithms/learning-curves.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Perceptron learning | [`perceptron-learning`](learning/algorithms/perceptron.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Back-propagation learning | [`backprop-learning`](learning/algorithms/multilayer.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Direct utility estimation | [`make-passive-lms-learner`](learning/agents/passive-lms-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.2 | PASSIVE-ADP-AGENT | [`make-passive-adp-learner`](learning/agents/passive-adp-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.4 | PASSIVE-TD-AGENT | [`make-passive-td-learner`](learning/agents/passive-td-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Active ADP agent with an exploration function | [`make-active-adp-learner`](learning/agents/active-adp-learner.lisp), [`make-exploring-adp-learner`](learning/agents/exploring-adp-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.8 | Q-LEARNING-AGENT | [`make-exploring-tdq-learner`](learning/agents/exploring-tdq-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Q-iteration | [`q-iteration`](learning/algorithms/q-iteration.lisp), [`make-active-qi-learner`](learning/agents/active-qi-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | SARSA | [`make-exploring-sarsa-learner`](learning/agents/exploring-sarsa-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Chart parser | [`chart-parse`](language/algorithms/chart-parse.lisp) | [`test-language`](language/test-language.lisp) |
| — | N-gram models | [`make-ngram-model`](language/algorithms/ngrams.lisp) | [`test-language`](language/test-language.lisp) |
| — | Viterbi word segmentation | [`viterbi-segment`](language/algorithms/ngrams.lisp) | [`test-language`](language/test-language.lisp) |
| — | Information retrieval system | [`make-ir-system`, `ir-query`](language/algorithms/information-retrieval.lisp) | [`test-language`](language/test-language.lisp) |
| — | HITS (3rd edition) | [`hits`](language/algorithms/information-retrieval.lisp) | [`test-language`](language/test-language.lisp) |
| 23.5 | CYK-PARSE | [`cyk-parse`](language/algorithms/cyk-parse.lisp) | [`test-language`](language/test-language.lisp) |
| 23.8 | SENTENCE-TREE | [`*sentence-tree*`](language/domains/prob-grammars.lisp), [`tree-words`, `tree-traces`](language/algorithms/cyk-parse.lisp) | [`test-language`](language/test-language.lisp) |
| 26.6 | MONTE-CARLO-LOCALIZATION | [`monte-carlo-localization`](robotics/algorithms/mcl.lisp) | [`test-robotics`](robotics/test-robotics.lisp) |
| — | POWERS-OF-2 (generator) | [`make-powers-of-2`](utilities/generators.lisp) | [`test-utilities`](utilities/test-utilities.lisp) |
| — | Utilities: queues, binary trees, test examples | [`utilities`](utilities/utilities.lisp), [`queue`](utilities/queue.lisp), [`binary-tree`](utilities/binary-tree.lisp) | [`test-utilities`](utilities/test-utilities.lisp) |

## Contributing

Every change must keep the test examples passing (`(asdf:test-system "aima")`, run by CI on every push and pull request); please open one pull request per change.

## Other aimacode projects

[`aima-python`](https://github.com/aimacode/aima-python) · [`aima-java`](https://github.com/aimacode/aima-java) · [`aima-csharp`](https://github.com/aimacode/aima-csharp) · [`aima-scala`](https://github.com/aimacode/aima-scala) · [`aima-julia`](https://github.com/aimacode/aima-julia) · [`aima-javascript`](https://github.com/aimacode/aima-javascript) · [`aima-pseudocode`](https://github.com/aimacode/aima-pseudocode) · [`aima-exercises`](https://github.com/aimacode/aima-exercises) · [`aima-data`](https://github.com/aimacode/aima-data) · [`aima-glossary`](https://github.com/aimacode/aima-glossary)
