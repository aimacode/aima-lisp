# `aima-lisp` [![tests](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml/badge.svg)](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml) [![license](https://img.shields.io/github/license/aimacode/aima-lisp)](LICENSE)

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

This was the original code base of the book (1995), written for its earlier editions (the last version is from 2002), and it is no longer kept up to date. The table lists what it implements; the Figure column gives the figure of the 4th edition when the algorithm has one, and `—` otherwise. The tests are the examples of each subsystem.

| Figure | Name (in 4th edition) | Code | Tests |
|:-------|:----------------------|:-----|:------|
| — | Environment simulator | [`run-environment`](agents/environments/basic-env.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Grid environment | [`grid-environment`](agents/environments/grid-env.lisp) | [`test-agents`](agents/test-agents.lisp) |
| 2.8 | REFLEX-VACUUM-AGENT | [`reactive-vacuum-agent`](agents/agents/vacuum.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Vacuum world | [`vacuum-world`](agents/environments/vacuum.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Wumpus world | [`wumpus-world`](agents/environments/wumpus.lisp) | [`test-agents`](agents/test-agents.lisp) |
| — | Problem-solving agent | [`problem-solving-agent`](search/agents/ps-agents.lisp) | [`test-search`](search/test-search.lisp) |
| 3.7 | BEST-FIRST-SEARCH | [`best-first-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| 3.9 | BREADTH-FIRST-SEARCH | [`breadth-first-search`](search/algorithms/simple.lisp), [`no-duplicates-breadth-first-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| 3.9 | UNIFORM-COST-SEARCH | [`uniform-cost-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| — | Depth-first search | [`depth-first-search`](search/algorithms/simple.lisp), [`no-cycles-depth-first-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| 3.12 | DEPTH-LIMITED-SEARCH | [`depth-limited-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| 3.12 | ITERATIVE-DEEPENING-SEARCH | [`iterative-deepening-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| — | Greedy best-first search | [`greedy-search`](search/algorithms/simple.lisp) | [`test-search`](search/test-search.lisp) |
| — | A\* search | [`tree-a*-search`](search/algorithms/simple.lisp), [`A*-search`](search/algorithms/repeated.lisp) | [`test-search`](search/test-search.lisp) |
| — | Iterative-deepening A\* search | [`tree-ida*-search`](search/algorithms/ida.lisp) | [`test-search`](search/test-search.lisp) |
| — | SMA\* | [`tree-sma`](search/algorithms/sma.lisp) | [`test-search`](search/test-search.lisp) |
| 4.2 | HILL-CLIMBING | [`hill-climbing-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| — | Random-restart hill climbing | [`random-restart-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| 4.4 | SIMULATED-ANNEALING | [`simulated-annealing-search`](search/algorithms/iterative.lisp) | [`test-search`](search/test-search.lisp) |
| 5.3 | MINIMAX-SEARCH | [`minimax-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| — | Minimax with a cutoff test | [`minimax-cutoff-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| 5.7 | ALPHA-BETA-SEARCH | [`alpha-beta-decision`](search/algorithms/minimax.lisp) | [`test-search`](search/test-search.lisp) |
| 6.5 | BACKTRACKING-SEARCH | [`csp-backtracking-search`](search/algorithms/csp.lisp) | [`test-search`](search/test-search.lisp) |
| — | Forward checking | [`csp-forward-checking-search`](search/algorithms/csp.lisp) | [`test-search`](search/test-search.lisp) |
| 6.9 | MIN-CONFLICTS | [`min-conflicts-value`](search/algorithms/csp.lisp) | [`test-search`](search/test-search.lisp) |
| — | Games: tic-tac-toe and Cognac | [`ttt-game`](search/domains/ttt.lisp), [`cognac-game`](search/domains/cognac.lisp) | [`test-search`](search/test-search.lisp) |
| — | Problems: route finding in Romania, 8-puzzle, n-queens, missionaries and cannibals, TSP, path planning, vacuum | [`search/domains`](search/domains) | [`test-search`](search/test-search.lisp) |
| 7.1 | KB-AGENT | [`action-value-agent`](logic/agents/kb-agent.lisp) (not loaded by `aima-load`) | — |
| — | TELL, ASK and RETRACT | [`tell`, `ask`](logic/algorithms/tell-ask.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 7.10 | TT-ENTAILS | [`validity`, `truth-table`](logic/algorithms/prop.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Conversion to CNF and to implicative normal form | [`->cnf`, `->inf`](logic/algorithms/normal.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.1 | UNIFY | [`unify`](logic/algorithms/unify.lisp) | [`test-logic`](logic/test-logic.lisp) |
| 9.6 | FOL-BC-ASK | [`back-chain-each`](logic/algorithms/horn.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | First-order resolution | [`prove-by-refutation`](logic/algorithms/fol.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Infix syntax for logic sentences | [`->prefix`](logic/algorithms/infix.lisp) | [`test-logic`](logic/test-logic.lisp) |
| — | Shopping world | [`shopping-world`](logic/environments/shopping.lisp) | — |
| — | Markov decision processes: the 4x3 world and an MDP agent | [`*4x3-mdp*`](uncertainty/domains/4x3-mdp.lisp), [`mdp-agent`](uncertainty/agents/mdp-agent.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 17.6 | VALUE-ITERATION | [`value-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 17.9 | POLICY-ITERATION | [`policy-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty`](uncertainty/test-uncertainty.lisp) |
| 19.5 | LEARN-DECISION-TREE | [`decision-tree-learning`](learning/algorithms/dtl.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 19.11 | DECISION-LIST-LEARNING | [`decision-list-learning`](learning/algorithms/dll.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Learning curves | [`learning-curve`](learning/algorithms/learning-curves.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Perceptron learning | [`perceptron-learning`](learning/algorithms/perceptron.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Back-propagation learning | [`backprop-learning`](learning/algorithms/multilayer.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Direct utility estimation | [`make-passive-lms-learner`](learning/agents/passive-lms-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.2 | PASSIVE-ADP-AGENT | [`make-passive-adp-learner`](learning/agents/passive-adp-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.4 | PASSIVE-TD-AGENT | [`make-passive-td-learner`](learning/agents/passive-td-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Active ADP agent with an exploration function | [`make-active-adp-learner`](learning/agents/active-adp-learner.lisp), [`make-exploring-adp-learner`](learning/agents/exploring-adp-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| 22.8 | Q-LEARNING-AGENT | [`make-exploring-tdq-learner`](learning/agents/exploring-tdq-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Q-iteration | [`q-iteration`](learning/algorithms/q-iteration.lisp), [`make-active-qi-learner`](learning/agents/active-qi-learner.lisp) | [`test-learning`](learning/test-learning.lisp) |
| — | Chart parser | [`chart-parse`](language/algorithms/chart-parse.lisp) | [`test-language`](language/test-language.lisp) |
| — | Utilities: queues, binary trees, test examples | [`utilities`](utilities/utilities.lisp), [`queue`](utilities/queue.lisp), [`binary-tree`](utilities/binary-tree.lisp) | [`test-utilities`](utilities/test-utilities.lisp) |

## Contributing

Every change must keep the test examples passing (`(asdf:test-system "aima")`, run by CI on every push and pull request); please open one pull request per change.

## Other aimacode projects

[`aima-python`](https://github.com/aimacode/aima-python) · [`aima-java`](https://github.com/aimacode/aima-java) · [`aima-csharp`](https://github.com/aimacode/aima-csharp) · [`aima-scala`](https://github.com/aimacode/aima-scala) · [`aima-julia`](https://github.com/aimacode/aima-julia) · [`aima-javascript`](https://github.com/aimacode/aima-javascript) · [`aima-pseudocode`](https://github.com/aimacode/aima-pseudocode) · [`aima-exercises`](https://github.com/aimacode/aima-exercises) · [`aima-data`](https://github.com/aimacode/aima-data) · [`aima-glossary`](https://github.com/aimacode/aima-glossary)
